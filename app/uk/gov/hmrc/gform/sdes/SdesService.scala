/*
 * Copyright 2023 HM Revenue & Customs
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

import cats.data.EitherT
import cats.syntax.eq._
import cats.syntax.functor._
import cats.syntax.show._
import cats.syntax.traverse._
import com.mongodb.client.result.UpdateResult
import org.apache.pekko.NotUsed
import org.apache.pekko.actor.Scheduler
import org.apache.pekko.stream.Materializer
import org.apache.pekko.stream.scaladsl.Source
import org.apache.pekko.util.ByteString
import org.bson.types.ObjectId
import org.mongodb.scala.bson.{ BsonArray, BsonDocument }
import org.mongodb.scala.model.Filters.{ equal, lt }
import org.mongodb.scala.model._
import org.slf4j.LoggerFactory
import play.api.libs.json.{ Json, OFormat }
import uk.gov.hmrc.gform.core._
import uk.gov.hmrc.gform.envelope.EnvelopeAlgebra
import uk.gov.hmrc.gform.exceptions.UnexpectedState
import uk.gov.hmrc.gform.fileupload.Retrying
import uk.gov.hmrc.gform.history.DateFilter
import uk.gov.hmrc.gform.objectstore.{ ObjectStoreAlgebra, ObjectStorePaths, ObjectStoreService }
import uk.gov.hmrc.gform.repo.Repo
import uk.gov.hmrc.gform.sdes.FileVerificationSource.{ Envelope, ObjectStore, WorkItem }
import uk.gov.hmrc.gform.sdes.workitem.DestinationWorkItemAlgebra
import uk.gov.hmrc.gform.sharedmodel.SubmissionRef
import uk.gov.hmrc.gform.sharedmodel.config.ContentType
import uk.gov.hmrc.gform.sharedmodel.form.EnvelopeId
import uk.gov.hmrc.gform.sharedmodel.formtemplate.FormTemplateId
import uk.gov.hmrc.gform.sharedmodel.sdes.NotificationStatus.{ FileProcessed, FileReady, Replaced, fromName, priority }
import uk.gov.hmrc.gform.sharedmodel.sdes._
import uk.gov.hmrc.http.{ HeaderCarrier, HttpResponse }
import uk.gov.hmrc.mongo.lock.{ LockService, MongoLockRepository }
import uk.gov.hmrc.mongo.play.json.Codecs
import uk.gov.hmrc.objectstore.client
import uk.gov.hmrc.objectstore.client.{ ObjectSummaryWithMd5, Path }

import java.time.{ Instant, LocalDateTime }
import java.util.Base64
import scala.concurrent.duration.{ Duration, DurationInt }
import scala.concurrent.{ ExecutionContext, Future }

trait SdesAlgebra[F[_]] {

  def notifySDES(
    correlationId: CorrelationId,
    envelopeId: EnvelopeId,
    formTemplateId: FormTemplateId,
    submissionRef: SubmissionRef,
    destination: SdesDestination,
    filePrefix: Option[String],
    submissionPrefix: Option[String]
  )(implicit
    hc: HeaderCarrier
  ): F[HttpResponse]

  def renotifySDES(sdesSubmission: SdesSubmission, objWithSummary: ObjectSummaryWithMd5)(implicit
    hc: HeaderCarrier
  ): F[HttpResponse]

  def saveSdesSubmission(sdesSubmission: SdesSubmission): F[Unit]

  def findSdesSubmission(correlationId: CorrelationId): F[Option[SdesSubmission]]

  def findSdesSubmissionByEnvelopeId(envelopeId: EnvelopeId): F[List[SdesSubmission]]

  def search(sdesFilter: SdesFilter): F[SdesSubmissionPageData]

  def searchAll(
    processed: Option[Boolean],
    searchKey: Option[String],
    status: Option[NotificationStatus],
    destination: Option[SdesDestination],
    beforeSubmittedAt: Option[Int]
  ): F[SdesSubmissionPageData]

  def updateAsManualConfirmed(correlation: CorrelationId): F[Unit]

  def getSdesSubmissionsDestination(): F[Seq[SdesSubmissionsStats]]

  def sdesMigration(from: String, to: String): F[UpdateResult]

  def update(
    notification: CallBackNotification
  )(implicit hc: HeaderCarrier, s: Scheduler): F[Either[UnexpectedState, Unit]]

  def resend(correlationId: CorrelationId)(implicit hc: HeaderCarrier): F[Unit]

  def replaceWithWorkItem(sdesSubmission: SdesSubmission): F[ObjectId]

  def verifyEnvelopeAndSubmissionFiles(envelopeId: EnvelopeId)(implicit hc: HeaderCarrier): F[EnvelopeVerification]
}

class SdesService(
  sdesConnector: SdesConnector,
  repoSdesSubmission: Repo[SdesSubmission],
  destinationWorkItemAlgebra: DestinationWorkItemAlgebra[Future],
  envelopeAlgebra: EnvelopeAlgebra[Future],
  sdesConfig: SdesConfig,
  sdesHistoryAlgebra: SdesHistoryAlgebra[Future],
  objectStoreAlgebra: ObjectStoreAlgebra[Future],
  fileLocationUrl: String,
  lockRepositoryProvider: MongoLockRepository
)(implicit
  ec: ExecutionContext,
  m: Materializer
) extends SdesAlgebra[Future] with Retrying {
  private val logger = LoggerFactory.getLogger(getClass)

  override def notifySDES(
    correlationId: CorrelationId,
    envelopeId: EnvelopeId,
    formTemplateId: FormTemplateId,
    submissionRef: SubmissionRef,
    destination: SdesDestination,
    filePrefix: Option[String],
    submissionPrefix: Option[String]
  )(implicit
    hc: HeaderCarrier
  ): Future[HttpResponse] = {
    val sdesSubmission =
      SdesSubmission.createSdesSubmission(
        correlationId,
        envelopeId,
        formTemplateId,
        submissionRef,
        destination,
        filePrefix,
        submissionPrefix
      )
    val sdesRouting = sdesSubmission.sdesDestination.sdesRouting(sdesConfig)

    for {
      objSummary <- prepareFileForNotification(envelopeId, destination, filePrefix, submissionPrefix)
      notifyRequest = createNotifyRequest(objSummary, correlationId, sdesRouting)
      sdesHistory =
        SdesHistory.create(
          envelopeId,
          correlationId,
          NotificationStatus.FileReady,
          notifyRequest.file.name,
          None,
          Some(notifyRequest)
        )
      res <- sdesConnector.notifySDES(notifyRequest, sdesRouting)
      _   <- saveSdesSubmission(sdesSubmission.copy(submittedAt = Some(Instant.now), status = FileReady))
      _   <- sdesHistoryAlgebra.save(sdesHistory)
    } yield res
  }

  private def createNotifyRequest(
    objSummary: ObjectSummaryWithMd5,
    correlationId: CorrelationId,
    dataStoreRouting: SdesRouting
  ): SdesNotifyRequest =
    SdesNotifyRequest(
      dataStoreRouting.informationType,
      FileMetaData(
        dataStoreRouting.recipientOrSender,
        objSummary.location.fileName,
        s"$fileLocationUrl${objSummary.location.asUri}",
        FileChecksum(value = Base64.getDecoder.decode(objSummary.contentMd5.value).map("%02x".format(_)).mkString),
        objSummary.contentLength,
        List()
      ),
      FileAudit(correlationId.value)
    )

  override def saveSdesSubmission(sdesSubmission: SdesSubmission): Future[Unit] =
    repoSdesSubmission.upsert(sdesSubmission).toFuture

  override def findSdesSubmission(correlationId: CorrelationId): Future[Option[SdesSubmission]] =
    repoSdesSubmission.find(correlationId.value)

  override def findSdesSubmissionByEnvelopeId(envelopeId: EnvelopeId): Future[List[SdesSubmission]] = {
    val query = Filters.equal("envelopeId", envelopeId.value)
    repoSdesSubmission.search(query)
  }

  override def search(filter: SdesFilter): Future[SdesSubmissionPageData] = {
    val pageSize = filter.pageSize
    val skip = filter.page * pageSize
    doSearch(
      Some((skip, pageSize)),
      filter.isProcessed,
      filter.searchKey,
      filter.status,
      filter.destination,
      None,
      filter.from,
      filter.to
    )
  }

  override def searchAll(
    processed: Option[Boolean],
    searchKey: Option[String],
    status: Option[NotificationStatus],
    destination: Option[SdesDestination],
    beforeSubmittedAt: Option[Int]
  ): Future[SdesSubmissionPageData] =
    doSearch(None, processed, searchKey, status, destination, beforeSubmittedAt, None, None)

  private def doSearch(
    maybeSkipAndPageSize: Option[(Int, Int)],
    isProcessed: Option[Boolean],
    searchKey: Option[String],
    status: Option[NotificationStatus],
    destination: Option[SdesDestination],
    beforeSubmittedAt: Option[Int],
    from: Option[DateFilter],
    to: Option[DateFilter]
  ): Future[SdesSubmissionPageData] = {

    val UUID_REGEX = "^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$".r

    val queryBySearchKey = searchKey.map(key =>
      if (UUID_REGEX.findFirstIn(key).isDefined) {
        equal("envelopeId", key)
      } else if (key.length === 14) {
        equal("submissionRef", key)
      } else {
        equal("formTemplateId", key)
      }
    )

    val queryByProcessed = isProcessed.map(p => equal("isProcessed", p))
    val queryByStatus = status.map(s => equal("status", fromName(s)))
    val queryByDestination = destination.map(d => equal("destination", SdesDestination.fromName(d)))
    val queryByBeforeAt = beforeSubmittedAt.map(b =>
      Filters.and(lt("createdAt", LocalDateTime.now().minusHours(b.toLong)), equal("isProcessed", false))
    )

    val queryByDateFilter = (from, to) match {
      case (Some(from), Some(to)) => Filters.and(from.gte, to.lte)
      case (Some(from), None)     => from.gte
      case (None, Some(to))       => to.lte
      case (None, None)           => Filters.empty()
    }

    val conditions = List(
      queryBySearchKey,
      queryByProcessed,
      queryByStatus,
      queryByDestination,
      queryByBeforeAt,
      Some(queryByDateFilter)
    ).flatten

    val query = Filters.and(conditions: _*)

    val sort = equal("createdAt", -1)

    for {
      sdesSubmissions <- maybeSkipAndPageSize match {
                           case Some((skip, pageSize)) =>
                             repoSdesSubmission.page(query, sort, skip, pageSize)
                           case None => repoSdesSubmission.search(query, sort)
                         }
      sdesSubmissionData <-
        sdesSubmissions.traverse(sdesSubmission =>
          for {
            (numberOfFiles, uploadCount, size) <-
              sdesSubmission.sdesDestination match {
                case SdesDestination.Dms | SdesDestination.Caseflow | SdesDestination.Pega =>
                  val envelope = envelopeAlgebra.get(sdesSubmission.envelopeId)
                  envelope.map(e =>
                    (
                      e.files.count(f =>
                        f.fileId =!= ObjectStoreService.FileIds.dataStore.value && f.subDirectory === sdesSubmission.submissionPrefix
                      ),
                      e.files.count(f =>
                        !ObjectStoreService.FileIds.generatedFileIds
                          .map(_.value)
                          .contains(f.fileId) && f.subDirectory.isEmpty
                      ),
                      e.files.filter(_.subDirectory === sdesSubmission.submissionPrefix).map(_.length).sum
                    )
                  )
                case _ => Future.successful((1, 0, 0L))
              }
          } yield SdesSubmissionData.fromSdesSubmission(sdesSubmission, numberOfFiles, uploadCount, size)
        )
      count <- repoSdesSubmission.count(query)
    } yield SdesSubmissionPageData(sdesSubmissionData, count)

  }

  override def renotifySDES(sdesSubmission: SdesSubmission, objWithSummary: ObjectSummaryWithMd5)(implicit
    hc: HeaderCarrier
  ): Future[HttpResponse] = {
    val sdesDestination = sdesSubmission.sdesDestination
    val sdesRouting = sdesDestination.sdesRouting(sdesConfig)
    val notifyRequest =
      createNotifyRequest(
        objWithSummary,
        sdesSubmission._id,
        sdesRouting
      )
    val sdesHistory = SdesHistory.create(
      sdesSubmission.envelopeId,
      sdesSubmission._id,
      FileReady,
      notifyRequest.file.name,
      None,
      Some(notifyRequest)
    )
    for {
      res <- sdesConnector.notifySDES(notifyRequest, sdesRouting)
      _ <-
        saveSdesSubmission(
          sdesSubmission.copy(
            submittedAt = Some(sdesSubmission.submittedAt.getOrElse(Instant.now)),
            lastUpdated = Some(Instant.now),
            isProcessed = false,
            status = FileReady,
            failureReason = None,
            confirmedAt = None
          )
        )
      _ <- sdesHistoryAlgebra.save(sdesHistory)
    } yield res
  }

  override def updateAsManualConfirmed(
    correlationId: CorrelationId
  ): Future[Unit] =
    for {
      sdesSubmission <- repoSdesSubmission.get(correlationId.value)
      _ <- saveSdesSubmission(
             sdesSubmission.copy(
               status = NotificationStatus.FileProcessedManualConfirmed,
               lastUpdated = Some(Instant.now),
               isProcessed = true,
               confirmedAt = Some(Instant.now)
             )
           ).as(logger.info(show"SdesService.updateAsManualConfirmed(${correlationId.value}) - updated manually)"))
    } yield ()

  override def getSdesSubmissionsDestination(): Future[Seq[SdesSubmissionsStats]] = {
    val group = Aggregates.group(
      "$destination",
      Accumulators.sum("count", 1)
    )
    val set = Aggregates.set(
      Field("destination", "$_id")
    )
    val unset = BsonDocument("$unset" -> BsonArray("_id"))
    val sort = Aggregates.sort(Sorts.descending("count"))
    val pipeline = List(group, set, unset, sort)
    repoSdesSubmission
      .aggregate(pipeline)
      .map(_.map(Codecs.fromBson[SdesSubmissionsStats]))
  }

  override def sdesMigration(from: String, to: String): Future[UpdateResult] =
    repoSdesSubmission.sdesMigration(from, to)

  override def update(
    notification: CallBackNotification
  )(implicit hc: HeaderCarrier, s: Scheduler): Future[Either[UnexpectedState, Unit]] = {
    val sdesCallbackTask = s"SdesCallbackTask-${notification.correlationID}"

    val lockKeeper = LockService(
      lockRepository = lockRepositoryProvider,
      lockId = sdesCallbackTask,
      ttl = Duration(sdesConfig.lockTTL, "millis")
    )

    retryEitherT[Unit](
      EitherT.fromOptionF(
        lockKeeper.withLock(processCallback(notification)),
        UnexpectedState(s"$sdesCallbackTask locked because it might be running in another thread or instance")
      ),
      List(100.milliseconds, 200.milliseconds, 500.milliseconds, 1.seconds, 2.seconds, 3.seconds),
      s"SDES ${notification.notification} callback for correlation id: ${notification.correlationID}"
    ).value
  }

  private def processCallback(notification: CallBackNotification)(implicit hc: HeaderCarrier): Future[Unit] = {
    val CallBackNotification(responseStatus, fileName, correlationID, responseFailureReason) = notification

    repoSdesSubmission
      .find(correlationID)
      .flatMap(
        _.map { submission =>
          val envelopeId = submission.envelopeId
          val withSubmissionPrefix = submission.submissionPrefix.fold("")(p => s", with submission prefix: $p")
          logger.info(
            s"Received callback for envelopeId: ${envelopeId.value}$withSubmissionPrefix, destination: ${submission.destination
              .getOrElse("dms")}"
          )
          if (submission.status === Replaced) {
            logger.error(
              s"Received callback for a replaced submission: correlation id: $correlationID, envelope id ${envelopeId.value}$withSubmissionPrefix, destination: ${submission.destination
                .getOrElse("dms")}"
            )
            Future.failed(new IllegalStateException(s"Correlation ID [$correlationID] has already been replaced"))
          } else {
            val (updateStatus, updateFailureReason) =
              if (priority(responseStatus) > priority(submission.status))
                (responseStatus, responseFailureReason)
              else {
                logger.warn(
                  s"Received callback for correlation id: $correlationID, envelope id ${envelopeId.value}$withSubmissionPrefix, destination: ${submission.destination
                    .getOrElse("dms")}, with status: $responseStatus which is lower priority than the current status: ${submission.status}. Keeping the current status."
                )
                (submission.status, submission.failureReason)
              }

            val updatedSdesSubmission = submission.copy(
              isProcessed = updateStatus === FileProcessed,
              status = updateStatus,
              confirmedAt =
                if (updateStatus === FileProcessed && submission.confirmedAt.isEmpty) Some(Instant.now)
                else submission.confirmedAt,
              failureReason = updateFailureReason
            )

            for {
              _ <- saveSdesSubmission(updatedSdesSubmission)
              _ <- if (!submission.isProcessed && updatedSdesSubmission.isProcessed) {
                     deleteFiles(submission, fileName)
                   } else Future.unit
              sdesHistory = SdesHistory.create(
                              envelopeId,
                              CorrelationId(correlationID),
                              responseStatus,
                              fileName,
                              responseFailureReason,
                              None
                            )
              _ <- sdesHistoryAlgebra.save(sdesHistory)
            } yield ()
          }
        }
          .getOrElse(
            Future.failed(new RuntimeException(s"Correlation id [$correlationID] not found in mongo collection"))
          )
      )
  }
  private def deleteFiles(submission: SdesSubmission, fileName: String)(implicit hc: HeaderCarrier): Future[Unit] = {
    val sdesDestination = submission.sdesDestination
    val envelopeId = submission.envelopeId
    val paths = sdesDestination.objectStorePaths(envelopeId, submission.submissionPrefix)
    sdesDestination match {
      case SdesDestination.DataStore | SdesDestination.DataStoreScr | SdesDestination.DataStoreLegacy |
          SdesDestination.HmrcIlluminate | SdesDestination.DataLakehouse =>
        objectStoreAlgebra.deleteFile(paths.ephemeral, fileName)
      case SdesDestination.Dms | SdesDestination.Caseflow | SdesDestination.Pega | SdesDestination.InfoArchive =>
        objectStoreAlgebra.deleteZipFile(envelopeId, paths)
      case _ =>
        logger.warn(s"File deletion not supported for destination: ${SdesDestination.fromName(sdesDestination)}")
        Future.unit
    }
  }

  private def prepareFileForNotification(
    envelopeId: EnvelopeId,
    destination: SdesDestination,
    filePrefix: Option[String],
    submissionPrefix: Option[String]
  )(implicit
    hc: HeaderCarrier
  ): Future[ObjectSummaryWithMd5] = {
    val paths = destination.objectStorePaths(envelopeId, submissionPrefix)
    destination match {
      case SdesDestination.DataStore | SdesDestination.DataStoreScr | SdesDestination.DataStoreLegacy |
          SdesDestination.HmrcIlluminate | SdesDestination.DataLakehouse =>
        val fileName = s"${envelopeId.value}.json"
        for {
          maybeObject <- objectStoreAlgebra.getFile(paths.permanent, fileName)
          objSummary <- maybeObject match {
                          case Some(obj) =>
                            val byteStringFuture: Future[ByteString] =
                              obj.content.runFold(ByteString.empty)(_ ++ _)

                            val fileNameWithPrefix = s"${filePrefix.getOrElse("")}$fileName"

                            byteStringFuture.flatMap { concatenatedByteString =>
                              objectStoreAlgebra.uploadFileWithDir(
                                paths.ephemeral,
                                fileNameWithPrefix,
                                concatenatedByteString,
                                ContentType.`application/json`,
                                None
                              )
                            }
                          case None =>
                            Future.failed(
                              new Exception(
                                s"File $fileName not found in the object store."
                              )
                            )
                        }
        } yield objSummary
      case SdesDestination.Dms | SdesDestination.Caseflow | SdesDestination.Pega =>
        objectStoreAlgebra.zipFiles(envelopeId, paths, None)
      case SdesDestination.InfoArchive =>
        objectStoreAlgebra.zipAndEncrypt(envelopeId, paths)
      case SdesDestination.AsyncHandlebars =>
        Future.failed(new RuntimeException(s"Unsupported SDES destination: ${SdesDestination.fromName(destination)}"))
      case SdesDestination.NRSOrchestrator =>
        Future.failed(new RuntimeException(s"Unsupported SDES destination: ${SdesDestination.fromName(destination)}"))
    }
  }

  override def resend(correlationId: CorrelationId)(implicit hc: HeaderCarrier): Future[Unit] =
    for {
      sdesSubmission <- findSdesSubmission(correlationId)
      result <- sdesSubmission match {
                  case Some(submission) =>
                    for {
                      _ <- prepareFileForNotification(
                             submission.envelopeId,
                             submission.sdesDestination,
                             submission.filePrefix,
                             submission.submissionPrefix
                           )
                      _ <- replaceWithWorkItem(submission)
                    } yield ()
                  case None =>
                    Future.failed(
                      new RuntimeException(s"Correlation id [$correlationId] not found in mongo collection")
                    )
                }
    } yield result

  override def replaceWithWorkItem(sdesSubmission: SdesSubmission): Future[ObjectId] = {
    val sdesDestination = sdesSubmission.sdesDestination
    for {
      workItemId <- destinationWorkItemAlgebra.pushWorkItem(
                      sdesSubmission.envelopeId,
                      sdesSubmission.formTemplateId,
                      sdesSubmission.submissionRef,
                      sdesDestination,
                      sdesSubmission.filePrefix,
                      sdesSubmission.submissionPrefix,
                      readyImmediately = true
                    )
      _ <-
        saveSdesSubmission(
          sdesSubmission.copy(
            lastUpdated = Some(Instant.now),
            isProcessed = true,
            status = Replaced
          )
        )
    } yield workItemId
  }

  override def verifyEnvelopeAndSubmissionFiles(
    envelopeId: EnvelopeId
  )(implicit hc: HeaderCarrier): Future[EnvelopeVerification] = {
    def matchFile(
      source: FileVerificationSource,
      filename: String,
      directory: String,
      fileOption: Option[client.Object[Source[ByteString, NotUsed]]],
      maybeFileId: Option[String],
      maybeDestination: Option[String],
      maybeFileSize: Option[Long]
    ): FileVerification = {
      val (contentLength, lastModified, contentType) = fileOption match {
        case Some(objectSource) =>
          (
            Some(objectSource.metadata.contentLength),
            Some(objectSource.metadata.lastModified),
            Some(objectSource.metadata.contentType)
          )
        case None => (maybeFileSize, None, None)
      }
      FileVerification(
        fileId = maybeFileId,
        destination = maybeDestination,
        fileName = filename,
        directory = directory,
        exists = fileOption.isDefined,
        contentLength = contentLength,
        lastModified = lastModified,
        contentType = contentType,
        source = source
      )
    }

    val notDmsBased = List(
      SdesDestination.DataStore,
      SdesDestination.DataStoreScr,
      SdesDestination.DataStoreLegacy,
      SdesDestination.HmrcIlluminate,
      SdesDestination.DataLakehouse
    )

    for {
      envelope <- objectStoreAlgebra.getEnvelope(envelopeId)
      fileVerifications <- envelope.files.traverse { envelopeFile =>
                             val directory = ObjectStorePaths.envelopeDirectory(envelopeId, envelopeFile.subDirectory)
                             objectStoreAlgebra.getFile(directory, envelopeFile.fileName).map { fileOption =>
                               matchFile(
                                 Envelope,
                                 envelopeFile.fileName,
                                 directory.value,
                                 fileOption,
                                 Some(envelopeFile.fileId),
                                 None,
                                 Some(envelopeFile.length)
                               )
                             }
                           }
      sdesSubmissions <- findSdesSubmissionByEnvelopeId(envelopeId)
      sdesFileVerifications <- sdesSubmissions
                                 .filter(s => notDmsBased.contains(s.sdesDestination))
                                 .traverse { submission =>
                                   val destination = submission.sdesDestination
                                   val paths = destination.objectStorePaths(envelopeId, submission.submissionPrefix)
                                   val filename = s"${envelopeId.value}.json"
                                   objectStoreAlgebra.getFile(paths.permanent, filename).map { fileOption =>
                                     matchFile(
                                       FileVerificationSource.SdesSubmission,
                                       filename,
                                       paths.permanent.value,
                                       fileOption,
                                       None,
                                       Some(destination.toString),
                                       None
                                     )
                                   }
                                 }
      workItems <- notDmsBased.traverse { destination =>
                     destinationWorkItemAlgebra.findByEnvelopeId(envelopeId, destination)
                   }
      workItemFileVerifications <- workItems.flatten
                                     .traverse { workItem =>
                                       val destination = workItem.item.destination
                                       val paths =
                                         destination.objectStorePaths(envelopeId, workItem.item.submissionPrefix)
                                       val filename = s"${envelopeId.value}.json"
                                       objectStoreAlgebra.getFile(paths.permanent, filename).map { fileOption =>
                                         matchFile(
                                           WorkItem,
                                           filename,
                                           paths.permanent.value,
                                           fileOption,
                                           None,
                                           Some(destination.toString),
                                           None
                                         )
                                       }
                                     }
      allEnvelopeFiles <- objectStoreAlgebra.listFiles(s"envelopes/${envelopeId.value}")
      unindexedEnvelopeFiles <-
        allEnvelopeFiles.objectSummaries
          .filter(o => !envelope.files.exists(_.fileName === o.location.fileName))
          .traverse { objSummary =>
            val directory = Path.Directory(objSummary.location.directory.value.replaceAll("^gform/", ""))
            objectStoreAlgebra.getFile(directory, objSummary.location.fileName).map { fileOption =>
              matchFile(
                ObjectStore,
                objSummary.location.fileName,
                directory.value,
                fileOption,
                None,
                None,
                None
              )
            }

          }
      allEphemeralFiles <- objectStoreAlgebra.listFiles("sdes")
      ephemeralFiles <-
        allEphemeralFiles.objectSummaries.filter(_.location.fileName.contains(envelopeId.value)).traverse {
          objSummary =>
            val directory = Path.Directory(objSummary.location.directory.value.replaceAll("^gform/", ""))
            objectStoreAlgebra.getFile(directory, objSummary.location.fileName).map { fileOption =>
              matchFile(
                ObjectStore,
                objSummary.location.fileName,
                directory.value,
                fileOption,
                None,
                None,
                None
              )
            }
        }
    } yield EnvelopeVerification(
      envelopeId.value,
      fileVerifications ++ sdesFileVerifications ++ workItemFileVerifications ++ ephemeralFiles ++ unindexedEnvelopeFiles
    )
  }
}

final case class SdesSubmissionsStats(destination: String, count: Long)

object SdesSubmissionsStats {
  implicit val format: OFormat[SdesSubmissionsStats] = Json.format
}
