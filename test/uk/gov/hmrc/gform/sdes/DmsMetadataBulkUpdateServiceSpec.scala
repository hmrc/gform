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

import org.apache.pekko.util.ByteString
import org.bson.types.ObjectId
import org.scalamock.scalatest.MockFactory
import org.scalatest.LoneElement
import org.scalatest.concurrent.ScalaFutures
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import uk.gov.hmrc.gform.envelope.EnvelopeAlgebra
import uk.gov.hmrc.gform.objectstore.{ FileStatus, ObjectStoreAlgebra }
import uk.gov.hmrc.gform.sdes.workitem.DestinationWorkItemAlgebra
import uk.gov.hmrc.gform.sharedmodel.SubmissionRef
import uk.gov.hmrc.gform.sharedmodel.config.ContentType
import uk.gov.hmrc.gform.sharedmodel.envelope.{ EnvelopeData, EnvelopeFile }
import uk.gov.hmrc.gform.sharedmodel.form.{ EnvelopeId, FileId }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.FormTemplateId
import uk.gov.hmrc.gform.sharedmodel.sdes.{ CorrelationId, NotificationStatus, SdesDestination, SdesSubmission, SdesWorkItem }
import uk.gov.hmrc.http.HeaderCarrier
import uk.gov.hmrc.mongo.lock.{ Lock, LockRepository }
import uk.gov.hmrc.mongo.workitem.{ ProcessingStatus, WorkItem }
import uk.gov.hmrc.objectstore.client.Path.File
import uk.gov.hmrc.objectstore.client.{ Md5Hash, ObjectSummaryWithMd5 }

import java.time.Instant
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.concurrent.duration.Duration

class DmsMetadataBulkUpdateServiceSpec
    extends AnyWordSpec with Matchers with ScalaFutures with MockFactory with LoneElement {
  implicit val hc: HeaderCarrier = HeaderCarrier()

  private val envelopeId = EnvelopeId("env-1")
  private val fileName = "sub-metadata.xml"
  private val subDirectory = Some("sub")

  private val metadataFile =
    EnvelopeFile("file-1", fileName, FileStatus.Available, ContentType.`application/xml`, 1L, Map.empty, subDirectory)

  private def attribute(name: String, value: String) =
    s"<attribute><attribute_name>$name</attribute_name><attribute_type>string</attribute_type><attribute_values><attribute_value>$value</attribute_value></attribute_values></attribute>"

  private val xml = s"<metadata>${attribute("form_id", "BAD")}${attribute("classification_type", "Q")}</metadata>"

  private val submission = SdesSubmission(
    CorrelationId("corr-1"),
    envelopeId,
    FormTemplateId("tpl"),
    SubmissionRef("ref"),
    status = NotificationStatus.FileProcessed,
    destination = Some(SdesDestination.Dms),
    submissionPrefix = subDirectory
  )

  private val request = DmsMetadataBulkUpdateRequest(
    envelopeIds = List(envelopeId.value),
    incorrectFormIds = List("BAD"),
    incorrectClassificationTypes = Nil,
    correctFormId = Some("GOOD"),
    correctClassificationType = None,
    selectedFiles = List(DmsMetadataFileSelection(envelopeId.value, fileName, subDirectory)),
    expectedValues = List(DmsMetadataFileExpectation(envelopeId.value, fileName, subDirectory, Some("BAD"), Some("Q")))
  )

  private class Fixture(lockAvailable: Boolean = true) {
    val envelopeAlgebra = mock[EnvelopeAlgebra[Future]]
    val objectStoreAlgebra = mock[ObjectStoreAlgebra[Future]]
    val sdesAlgebra = mock[SdesAlgebra[Future]]
    val workItemAlgebra = mock[DestinationWorkItemAlgebra[Future]]

    val lockRepository = new LockRepository {
      def takeLock(lockId: String, owner: String, ttl: Duration) =
        Future.successful(
          if (lockAvailable) Some(Lock(lockId, owner, Instant.now, Instant.now.plusSeconds(ttl.toSeconds))) else None
        )
      def releaseLock(lockId: String, owner: String) = Future.unit
      def disownLock(lockId: String, owner: String, expiry: Option[Instant]) = Future.unit
      def refreshExpiry(lockId: String, owner: String, ttl: Duration) = Future.successful(true)
      def isLocked(lockId: String, owner: String) = Future.successful(lockAvailable)
    }

    val service =
      new DmsMetadataBulkUpdateService(
        envelopeAlgebra,
        objectStoreAlgebra,
        sdesAlgebra,
        workItemAlgebra,
        lockRepository
      )

    def expectLoad(currentXml: String = xml) = {
      (envelopeAlgebra.find _)
        .expects(envelopeId)
        .returning(Future.successful(Some(EnvelopeData(envelopeId, List(metadataFile)))))
      (objectStoreAlgebra
        .getFileBytes(_: EnvelopeId, _: String, _: Option[String])(_: HeaderCarrier))
        .expects(envelopeId, fileName, subDirectory, *)
        .returning(Future.successful(ByteString(currentXml)))
      this
    }

    def expectSubmissions() = {
      (sdesAlgebra.findSdesSubmissionByEnvelopeId _).expects(envelopeId).returning(Future.successful(List(submission)))
      this
    }

    def expectWorkItems(workItems: List[WorkItem[SdesWorkItem]]) = {
      (workItemAlgebra.findByEnvelopeId _)
        .expects(envelopeId, SdesDestination.Dms)
        .returning(Future.successful(workItems))
      this
    }

    def expectNoUpload() = {
      (objectStoreAlgebra
        .uploadFile(_: EnvelopeId, _: FileId, _: String, _: ByteString, _: ContentType, _: Option[String])(
          _: HeaderCarrier
        ))
        .expects(*, *, *, *, *, *, *)
        .never()
      (workItemAlgebra.pushWorkItem _).expects(*, *, *, *, *, *, *).never()
      this
    }

    def update() = service.update(request).futureValue
  }

  "DmsMetadataBulkUpdateService.update" should {
    "update the metadata and resend the envelope" in {
      val f = new Fixture().expectLoad().expectSubmissions().expectWorkItems(Nil)
      (f.objectStoreAlgebra
        .uploadFile(_: EnvelopeId, _: FileId, _: String, _: ByteString, _: ContentType, _: Option[String])(
          _: HeaderCarrier
        ))
        .expects(where {
          (
            _: EnvelopeId,
            _: FileId,
            _: String,
            content: ByteString,
            _: ContentType,
            _: Option[String],
            _: HeaderCarrier
          ) =>
            DmsMetadataBulkUpdateService.readAttribute(content.utf8String, "form_id").contains("GOOD")
        })
        .returning(Future.successful(ObjectSummaryWithMd5(File("/f"), 1L, Md5Hash("md5"), Instant.now)))
      val workItemId = new ObjectId()
      (f.workItemAlgebra.pushWorkItem _)
        .expects(
          envelopeId,
          submission.formTemplateId,
          submission.submissionRef,
          SdesDestination.Dms,
          None,
          subDirectory,
          true
        )
        .returning(Future.successful(workItemId))
      (f.sdesAlgebra.saveSdesSubmission _)
        .expects(where((s: SdesSubmission) => s._id == submission._id && s.status == NotificationStatus.Replaced))
        .returning(Future.unit)

      val result = f.update().loneElement
      result.error shouldBe None
      result.workItemIds shouldBe List(workItemId.toString)
      result.updatedFiles shouldBe List(
        DmsMetadataFileMatch(fileName, subDirectory, Some("BAD"), Some("Q"), matched = true, Some("GOOD"), Some("Q"))
      )
    }

    "not update a file whose metadata has changed since it was reviewed" in {
      val f = new Fixture().expectLoad(xml.replace("BAD", "OTHER")).expectNoUpload()
      val result = f.update().loneElement
      result.error.get should include("Metadata changed since it was reviewed")
    }

    "not update an envelope that has an outstanding work item" in {
      val workItem = WorkItem(
        new ObjectId(),
        Instant.now,
        Instant.now,
        Instant.now,
        ProcessingStatus.PermanentlyFailed,
        3,
        SdesWorkItem(
          submission._id,
          envelopeId,
          submission.formTemplateId,
          submission.submissionRef,
          SdesDestination.Dms,
          None,
          subDirectory
        )
      )
      val f = new Fixture().expectLoad().expectSubmissions().expectWorkItems(List(workItem)).expectNoUpload()
      val result = f.update().loneElement
      result.error.get should include("outstanding work item")
      result.error.get should include("permanently-failed")
    }

    "not update an envelope locked by another bulk update" in {
      val f = new Fixture(lockAvailable = false).expectNoUpload()
      (f.envelopeAlgebra.find _).expects(*).never()
      val result = f.update().loneElement
      result.error.get should include("being updated by another bulk update")
    }
  }
}
