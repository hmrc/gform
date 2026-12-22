/*
 * Copyright 2026 HM Revenue & Customs
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package uk.gov.hmrc.gform.sdes

import cats.syntax.traverse._
import org.apache.pekko.util.ByteString
import org.slf4j.LoggerFactory
import play.api.libs.json.{ Json, OFormat }
import uk.gov.hmrc.gform.envelope.EnvelopeAlgebra
import uk.gov.hmrc.gform.objectstore.ObjectStoreAlgebra
import uk.gov.hmrc.gform.sdes.workitem.DestinationWorkItemAlgebra
import uk.gov.hmrc.gform.sharedmodel.envelope.{ EnvelopeData, EnvelopeFile }
import uk.gov.hmrc.gform.sharedmodel.form.{ EnvelopeId, FileId }
import uk.gov.hmrc.gform.sharedmodel.sdes.NotificationStatus.Replaced
import uk.gov.hmrc.gform.sharedmodel.sdes.{ SdesDestination, SdesSubmission }
import uk.gov.hmrc.http.HeaderCarrier
import uk.gov.hmrc.mongo.lock.{ LockRepository, LockService }

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.regex.Pattern
import scala.concurrent.duration._
import scala.concurrent.{ ExecutionContext, Future }
import scala.util.matching.Regex

final case class DmsMetadataFileSelection(
  envelopeId: String,
  fileName: String,
  subDirectory: Option[String]
)

object DmsMetadataFileSelection {
  implicit val format: OFormat[DmsMetadataFileSelection] = Json.format[DmsMetadataFileSelection]
}

/** The values a metadata file had when it was reviewed. A file is only updated if it still has these values, so it
  * is not changed again if it was updated since (e.g. by another bulk update)
  */
final case class DmsMetadataFileExpectation(
  envelopeId: String,
  fileName: String,
  subDirectory: Option[String],
  formId: Option[String],
  classificationType: Option[String]
)

object DmsMetadataFileExpectation {
  implicit val format: OFormat[DmsMetadataFileExpectation] = Json.format[DmsMetadataFileExpectation]
}

/** `envelopeIds` drives the preview. `selectedFiles` lists the metadata files to amend on update, and
  * `expectedValues` the values they must still have to be amended.
  */
final case class DmsMetadataBulkUpdateRequest(
  envelopeIds: List[String],
  incorrectFormIds: List[String],
  incorrectClassificationTypes: List[String],
  correctFormId: Option[String],
  correctClassificationType: Option[String],
  selectedFiles: List[DmsMetadataFileSelection] = Nil,
  expectedValues: List[DmsMetadataFileExpectation] = Nil
)

object DmsMetadataBulkUpdateRequest {
  implicit val format: OFormat[DmsMetadataBulkUpdateRequest] =
    Json.using[Json.WithDefaultValues].format[DmsMetadataBulkUpdateRequest]
}

/** `formId` and `classificationType` are the file's values when it was read. For a file in an update result they are
  * the values before the update, and `newFormId` and `newClassificationType` the values it was updated to
  */
final case class DmsMetadataFileMatch(
  fileName: String,
  subDirectory: Option[String],
  formId: Option[String],
  classificationType: Option[String],
  matched: Boolean,
  newFormId: Option[String] = None,
  newClassificationType: Option[String] = None
)

object DmsMetadataFileMatch {
  implicit val format: OFormat[DmsMetadataFileMatch] = Json.format[DmsMetadataFileMatch]
}

final case class DmsMetadataEnvelopeMatch(
  envelopeId: String,
  files: List[DmsMetadataFileMatch],
  matched: Boolean,
  error: Option[String]
)

object DmsMetadataEnvelopeMatch {
  implicit val format: OFormat[DmsMetadataEnvelopeMatch] = Json.format[DmsMetadataEnvelopeMatch]
}

final case class DmsMetadataEnvelopeUpdateResult(
  envelopeId: String,
  updatedFiles: List[DmsMetadataFileMatch],
  workItemIds: List[String],
  error: Option[String]
)

object DmsMetadataEnvelopeUpdateResult {
  implicit val format: OFormat[DmsMetadataEnvelopeUpdateResult] = Json.format[DmsMetadataEnvelopeUpdateResult]
}

trait DmsMetadataBulkUpdateAlgebra {
  def preview(request: DmsMetadataBulkUpdateRequest)(implicit hc: HeaderCarrier): Future[List[DmsMetadataEnvelopeMatch]]
  def update(request: DmsMetadataBulkUpdateRequest)(implicit
    hc: HeaderCarrier
  ): Future[List[DmsMetadataEnvelopeUpdateResult]]
}

class DmsMetadataBulkUpdateService(
  envelopeAlgebra: EnvelopeAlgebra[Future],
  objectStoreAlgebra: ObjectStoreAlgebra[Future],
  sdesAlgebra: SdesAlgebra[Future],
  destinationWorkItemAlgebra: DestinationWorkItemAlgebra[Future],
  lockRepository: LockRepository
)(implicit ec: ExecutionContext)
    extends DmsMetadataBulkUpdateAlgebra {
  import DmsMetadataBulkUpdateService._

  private val logger = LoggerFactory.getLogger(getClass)

  private val dmsDestinations: Set[SdesDestination] =
    Set(SdesDestination.Dms, SdesDestination.Caseflow, SdesDestination.Pega)

  private case class LoadedMetadataFile(file: EnvelopeFile, xml: String, fileMatch: DmsMetadataFileMatch)

  def preview(
    request: DmsMetadataBulkUpdateRequest
  )(implicit hc: HeaderCarrier): Future[List[DmsMetadataEnvelopeMatch]] =
    inBatches(distinctIds(request.envelopeIds)) { envelopeId =>
      loadMetadataFiles(EnvelopeId(envelopeId), request)
        .map {
          case Left(error) => DmsMetadataEnvelopeMatch(envelopeId, Nil, matched = false, Some(error))
          case Right(files) =>
            val fileMatches = files.map(_.fileMatch)
            DmsMetadataEnvelopeMatch(envelopeId, fileMatches, fileMatches.exists(_.matched), None)
        }
        .recover { case ex =>
          logger.error(s"Failed to preview DMS metadata for envelopeId '$envelopeId'", ex)
          DmsMetadataEnvelopeMatch(envelopeId, Nil, matched = false, Some(ex.getMessage))
        }
    }

  def update(
    request: DmsMetadataBulkUpdateRequest
  )(implicit hc: HeaderCarrier): Future[List[DmsMetadataEnvelopeUpdateResult]] =
    if (request.correctFormId.forall(_.trim.isEmpty) && request.correctClassificationType.forall(_.trim.isEmpty))
      Future.failed(new IllegalArgumentException("A correct form_id and/or classification_type must be provided"))
    else if (request.selectedFiles.isEmpty)
      Future.failed(new IllegalArgumentException("At least one metadata file must be selected"))
    else
      inBatches(distinctIds(request.selectedFiles.map(_.envelopeId))) { envelopeId =>
        val selected =
          request.selectedFiles.filter(_.envelopeId.trim == envelopeId).map(f => (f.fileName, f.subDirectory)).toSet
        updateEnvelope(EnvelopeId(envelopeId), selected, request).recover { case ex =>
          logger.error(s"Failed to update DMS metadata for envelopeId '$envelopeId'", ex)
          DmsMetadataEnvelopeUpdateResult(envelopeId, Nil, Nil, Some(ex.getMessage))
        }
      }

  /** Gform runs on several instances, so the envelope is locked while it is checked, updated and resent. With the
    * checks of the reviewed values and outstanding work items, this stops an envelope in two bulk updates being
    * updated and resent twice
    */
  private def updateEnvelope(
    envelopeId: EnvelopeId,
    selected: Set[(String, Option[String])],
    request: DmsMetadataBulkUpdateRequest
  )(implicit
    hc: HeaderCarrier
  ): Future[DmsMetadataEnvelopeUpdateResult] =
    LockService(lockRepository, s"$envelopeLockPrefix${envelopeId.value}", envelopeLockTtl)
      .withLock(updateLockedEnvelope(envelopeId, selected, request))
      .map(
        _.getOrElse(
          DmsMetadataEnvelopeUpdateResult(
            envelopeId.value,
            Nil,
            Nil,
            Some(
              "The envelope is being updated by another bulk update - not updated, check the envelope before retrying"
            )
          )
        )
      )

  private def updateLockedEnvelope(
    envelopeId: EnvelopeId,
    selected: Set[(String, Option[String])],
    request: DmsMetadataBulkUpdateRequest
  )(implicit
    hc: HeaderCarrier
  ): Future[DmsMetadataEnvelopeUpdateResult] = {
    def failed(error: String) = DmsMetadataEnvelopeUpdateResult(envelopeId.value, Nil, Nil, Some(error))

    val expected: Map[(String, Option[String]), (Option[String], Option[String])] =
      request.expectedValues
        .filter(_.envelopeId.trim == envelopeId.value)
        .map(e => (e.fileName, e.subDirectory) -> (e.formId -> e.classificationType))
        .toMap

    loadMetadataFiles(envelopeId, request).flatMap {
      case Left(error) => Future.successful(failed(error))
      case Right(files) =>
        val toUpdate = files.filter(f => selected((f.file.fileName, f.file.subDirectory)))
        val missing = selected -- toUpdate.map(f => (f.file.fileName, f.file.subDirectory))
        val changed = toUpdate.filter { f =>
          expected
            .get((f.file.fileName, f.file.subDirectory))
            .exists(_ != (f.fileMatch.formId -> f.fileMatch.classificationType))
        }

        if (missing.nonEmpty)
          Future.successful(
            failed(s"Selected metadata file(s) not found in envelope: ${missing.map(_._1).mkString(", ")}")
          )
        else if (changed.nonEmpty)
          Future.successful(
            failed(
              "Metadata changed since it was reviewed - not updated: " + changed
                .map(f =>
                  s"${f.file.fileName} now has form_id ${f.fileMatch.formId.getOrElse("(none)")}, classification_type ${f.fileMatch.classificationType
                    .getOrElse("(none)")}"
                )
                .mkString("; ")
            )
          )
        else
          sdesAlgebra.findSdesSubmissionByEnvelopeId(envelopeId).flatMap { submissions =>
            val dmsSubmissions = submissions.filter(s => dmsDestinations(s.sdesDestination))

            val planned: List[Either[String, (LoadedMetadataFile, String, SdesSubmission)]] = toUpdate.map { loaded =>
              val updatedXml = replaceAttributes(loaded.xml, request.correctFormId, request.correctClassificationType)
              val maybeSubmission = dmsSubmissions
                .filter(_.submissionPrefix == loaded.file.subDirectory)
                .sortBy(_.createdAt)
                .lastOption
              (updatedXml, maybeSubmission) match {
                case (None, _) =>
                  Left(s"No form_id or classification_type attribute found in '${loaded.file.fileName}'")
                case (_, None) =>
                  Left(
                    s"No previous DMS sdesSubmission found for '${loaded.file.fileName}' (submissionPrefix: ${loaded.file.subDirectory
                      .getOrElse("none")})"
                  )
                case (Some(xml), Some(submission)) => Right((loaded, xml, submission))
              }
            }

            planned.collect { case Left(error) => error } match {
              case errors if errors.nonEmpty => Future.successful(failed(errors.mkString("; ")))
              case _ =>
                val actions = planned.collect { case Right(action) => action }
                // Several metadata files may belong to the same submission, which only needs resending once
                val submissions = actions.map(_._3).distinctBy(_._id)
                outstandingWorkItems(envelopeId, submissions).flatMap {
                  case outstanding if outstanding.nonEmpty =>
                    Future.successful(
                      failed(
                        s"The envelope has outstanding work item(s) that may still send it: ${outstanding.mkString(", ")} - not updated, resolve them before retrying"
                      )
                    )
                  case _ =>
                    for {
                      _           <- sequentially(actions) { case (loaded, xml, _) => uploadFile(envelopeId, loaded.file, xml) }
                      workItemIds <- sequentially(submissions)(resend(envelopeId, _))
                    } yield DmsMetadataEnvelopeUpdateResult(
                      envelopeId.value,
                      actions.map { case (loaded, xml, _) =>
                        loaded.fileMatch.copy(
                          newFormId = readAttribute(xml, formIdAttribute),
                          newClassificationType = readAttribute(xml, classificationTypeAttribute)
                        )
                      },
                      workItemIds,
                      None
                    )
                }
            }
          }
    }
  }

  /** Successfully sent work items are deleted, so any that remain (to do, in progress, failed or permanently failed)
    * may still send the envelope, and resending it as well would send it twice
    */
  private def outstandingWorkItems(envelopeId: EnvelopeId, submissions: List[SdesSubmission]): Future[List[String]] =
    sequentially(submissions.map(_.sdesDestination).distinct) { destination =>
      destinationWorkItemAlgebra
        .findByEnvelopeId(envelopeId, destination)
        .map(_.map(workItem => s"${workItem.id.toHexString} (${destination.toString}, ${workItem.status.name})"))
    }.map(_.flatten)

  private def uploadFile(envelopeId: EnvelopeId, file: EnvelopeFile, updatedXml: String)(implicit
    hc: HeaderCarrier
  ): Future[Unit] =
    objectStoreAlgebra
      .uploadFile(
        envelopeId,
        FileId(file.fileId),
        file.fileName,
        ByteString(updatedXml.getBytes(StandardCharsets.UTF_8)),
        file.contentType,
        file.subDirectory
      )
      .map { _ =>
        logger.info(s"Updated DMS metadata '${file.fileName}' for envelopeId '${envelopeId.value}'")
      }

  private def resend(envelopeId: EnvelopeId, submission: SdesSubmission): Future[String] =
    for {
      workItemId <- destinationWorkItemAlgebra.pushWorkItem(
                      envelopeId,
                      submission.formTemplateId,
                      submission.submissionRef,
                      submission.sdesDestination,
                      submission.filePrefix,
                      submission.submissionPrefix,
                      readyImmediately = true
                    )
      _ <- sdesAlgebra.saveSdesSubmission(
             submission.copy(lastUpdated = Some(Instant.now), isProcessed = true, status = Replaced)
           )
    } yield {
      logger.info(
        s"Created work item '$workItemId' to resend envelopeId '${envelopeId.value}' (replacing correlationId '${submission._id.value}')"
      )
      workItemId.toString
    }

  private def loadMetadataFiles(envelopeId: EnvelopeId, request: DmsMetadataBulkUpdateRequest)(implicit
    hc: HeaderCarrier
  ): Future[Either[String, List[LoadedMetadataFile]]] = {
    val incorrectFormIds = request.incorrectFormIds.map(_.trim).filter(_.nonEmpty).toSet
    val incorrectClassificationTypes = request.incorrectClassificationTypes.map(_.trim).filter(_.nonEmpty).toSet

    envelopeAlgebra.find(envelopeId).flatMap {
      case None => Future.successful(Left("Envelope not found"))
      case Some(envelope: EnvelopeData) =>
        val metadataFiles = envelope.files.filter(_.fileName.endsWith(metadataSuffix))
        if (metadataFiles.isEmpty) Future.successful(Left(s"No files ending in '$metadataSuffix' found in envelope"))
        else
          metadataFiles
            .traverse { file =>
              objectStoreAlgebra.getFileBytes(envelopeId, file.fileName, file.subDirectory).map { bytes =>
                val xml = bytes.decodeString(StandardCharsets.UTF_8)
                val formId = readAttribute(xml, formIdAttribute)
                val classificationType = readAttribute(xml, classificationTypeAttribute)
                val matched =
                  formId.exists(incorrectFormIds) || classificationType.exists(incorrectClassificationTypes)
                LoadedMetadataFile(
                  file,
                  xml,
                  DmsMetadataFileMatch(file.fileName, file.subDirectory, formId, classificationType, matched)
                )
              }
            }
            .map(Right(_))
    }
  }

  private def distinctIds(ids: List[String]): List[String] = ids.map(_.trim).filter(_.nonEmpty).distinct

  // Envelopes are independent so are processed a few at a time in parallel
  private def inBatches[A, B](as: List[A])(f: A => Future[B]): Future[List[B]] =
    sequentially(as.grouped(parallelism).toList)(batch => Future.traverse(batch)(f)).map(_.flatten)

  private def sequentially[A, B](as: List[A])(f: A => Future[B]): Future[List[B]] =
    as.foldLeft(Future.successful(List.empty[B])) { (acc, a) =>
      acc.flatMap(bs => f(a).map(_ :: bs))
    }.map(_.reverse)
}

object DmsMetadataBulkUpdateService {
  val parallelism = 5
  val metadataSuffix = "-metadata.xml"
  val formIdAttribute = "form_id"
  val classificationTypeAttribute = "classification_type"

  val envelopeLockPrefix = "dms-metadata-bulk-update-"

  /** Long enough to update and resend one envelope. The lock is released when done, so this only matters if the
    * instance holding it stops
    */
  val envelopeLockTtl: FiniteDuration = 5.minutes

  private def attributePattern(name: String): Regex =
    ("(?s)(<attribute>\\s*<attribute_name>\\s*" + Pattern.quote(name) +
      "\\s*</attribute_name>\\s*<attribute_type>[^<]*</attribute_type>\\s*<attribute_values>\\s*<attribute_value>)([^<]*)(</attribute_value>)").r

  private def escapeXml(s: String): String =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;").replace("'", "&apos;")

  private def unescapeXml(s: String): String =
    s.replace("&lt;", "<").replace("&gt;", ">").replace("&quot;", "\"").replace("&apos;", "'").replace("&amp;", "&")

  def readAttribute(xml: String, name: String): Option[String] =
    attributePattern(name).findFirstMatchIn(xml).map(m => unescapeXml(m.group(2).trim))

  private def replaceAttribute(xml: String, name: String, value: String): String =
    attributePattern(name).replaceAllIn(xml, m => Regex.quoteReplacement(m.group(1) + escapeXml(value) + m.group(3)))

  /** Returns None if none of the attributes to be replaced exist in the xml */
  def replaceAttributes(
    xml: String,
    correctFormId: Option[String],
    correctClassificationType: Option[String]
  ): Option[String] = {
    val replacements = List(
      formIdAttribute             -> correctFormId.map(_.trim).filter(_.nonEmpty),
      classificationTypeAttribute -> correctClassificationType.map(_.trim).filter(_.nonEmpty)
    ).collect { case (name, Some(value)) => name -> value }
      .filter { case (name, _) => readAttribute(xml, name).isDefined }

    if (replacements.isEmpty) None
    else Some(replacements.foldLeft(xml) { case (acc, (name, value)) => replaceAttribute(acc, name, value) })
  }
}
