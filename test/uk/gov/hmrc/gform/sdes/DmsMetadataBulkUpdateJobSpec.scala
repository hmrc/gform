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

import org.scalatest.concurrent.{ Eventually, ScalaFutures }
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.{ Millis, Seconds, Span }
import org.scalatest.wordspec.AnyWordSpec
import play.api.libs.json.Json
import uk.gov.hmrc.http.HeaderCarrier
import uk.gov.hmrc.mongo.test.DefaultPlayMongoRepositorySupport

import java.time.Instant
import java.time.temporal.ChronoUnit
import java.util.UUID
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{ Future, Promise }
import scala.jdk.CollectionConverters._

class DmsMetadataBulkUpdateJobSpec
    extends AnyWordSpec with Matchers with DefaultPlayMongoRepositorySupport[DmsMetadataBulkUpdateSession]
    with ScalaFutures with Eventually {

  implicit override val patienceConfig: PatienceConfig =
    PatienceConfig(timeout = Span(20, Seconds), interval = Span(50, Millis))

  override val repository: DmsMetadataBulkUpdateSessionRepo = new DmsMetadataBulkUpdateSessionRepo(mongoComponent)

  private val previewCalls = new AtomicInteger
  private val updateCalls = new AtomicInteger
  private val updateRequests = new ConcurrentLinkedQueue[DmsMetadataBulkUpdateRequest]
  // Holds the update of a chunk containing envelope "s1" until completed
  @volatile private var gate: Promise[Unit] = Promise.successful(())

  /** Even numbered envelopes match. The check of envelope e30's chunk and the update of e52's chunk fail */
  private val algebra = new DmsMetadataBulkUpdateAlgebra[Future] {
    def preview(request: DmsMetadataBulkUpdateRequest)(implicit hc: HeaderCarrier) = {
      previewCalls.incrementAndGet()
      if (request.envelopeIds.contains("e30")) Future.failed(new RuntimeException("boom"))
      else
        Future.successful(request.envelopeIds.map { id =>
          val matched = id.drop(1).toInt % 2 == 0
          val file = DmsMetadataFileMatch(
            s"$id-metadata.xml",
            None,
            Some(if (matched) "BAD" else "OK"),
            Some("Q"),
            matched
          )
          DmsMetadataEnvelopeMatch(id, List(file), matched, None)
        })
    }
    def update(request: DmsMetadataBulkUpdateRequest)(implicit hc: HeaderCarrier) = {
      updateCalls.incrementAndGet()
      updateRequests.add(request)
      request.selectedFiles.map(_.envelopeId).toSet shouldBe request.envelopeIds.toSet
      val results = request.envelopeIds.map(id => DmsMetadataEnvelopeUpdateResult(id, Nil, List("w"), None))
      if (request.envelopeIds.contains("e52")) Future.failed(new RuntimeException("timeout"))
      else if (request.envelopeIds.contains("s1")) gate.future.map(_ => results)
      else Future.successful(results)
    }
  }

  private val job = new DmsMetadataBulkUpdateJob(algebra, repository)

  private val criteria = DmsMetadataBulkUpdateCriteria(List("BAD"), Nil, Some("GOOD"), None)

  private def newSession(envelopeIds: List[String], status: DmsMetadataBulkUpdateStatus) = {
    val now = Instant.now.truncatedTo(ChronoUnit.MILLIS)
    DmsMetadataBulkUpdateSession(
      _id = UUID.randomUUID().toString,
      createdBy = "user",
      createdAt = now,
      lastUpdatedBy = "user",
      lastUpdated = now,
      uploadedFileName = Some("ids.csv"),
      ticketReference = "INC123",
      criteria = criteria,
      envelopeIds = envelopeIds,
      envelopeCount = envelopeIds.size,
      status = status,
      jobHeartbeat = Some(now),
      jobRunId = Some(UUID.randomUUID().toString)
    )
  }

  private def awaitStatus(id: String, status: DmsMetadataBulkUpdateStatus): DmsMetadataBulkUpdateSession =
    eventually {
      val session = repository.find(id).futureValue.get
      session.status shouldBe status
      session
    }

  "DmsMetadataBulkUpdateJob" should {
    "check and then submit envelopes in chunks, recording failed chunks" in {
      val ids = (1 to 100).map(i => s"e$i").toList
      val session = newSession(ids, DmsMetadataBulkUpdateStatus.Checking)
      repository.insert(session).futureValue
      job.start(session)

      val reviewed = awaitStatus(session._id, DmsMetadataBulkUpdateStatus.InReview)
      previewCalls.get shouldBe 4
      reviewed.matches.map(_.envelopeId) shouldBe ids
      reviewed.matches.count(_.error.isDefined) shouldBe 25
      reviewed.counts.checked shouldBe 100
      reviewed.selectedFiles.size shouldBe 37
      reviewed.counts.matchedFiles shouldBe 37
      repository.list(10).futureValue.map(_._id) should contain(session._id)

      val submitting = repository.startSubmission(session._id, reviewed.selectedFiles, "user").futureValue.get
      repository.startSubmission(session._id, reviewed.selectedFiles, "user").futureValue shouldBe None
      job.start(submitting)

      val submitted = awaitStatus(session._id, DmsMetadataBulkUpdateStatus.Submitted)
      updateCalls.get shouldBe 4
      submitted.counts.processed shouldBe 37
      submitted.counts.failed shouldBe 10
      submitted.inFlightEnvelopeIds shouldBe Nil
      submitted.results.map(_.envelopeId).distinct.size shouldBe 37

      val sent = updateRequests.asScala.toList.filter(_.envelopeIds.forall(reviewed.envelopeIds.contains))
      sent.flatMap(_.expectedValues).sortBy(_.envelopeId) shouldBe
        reviewed.matches
          .filter(_.matched)
          .flatMap(m =>
            m.files.map(f =>
              DmsMetadataFileExpectation(m.envelopeId, f.fileName, f.subDirectory, f.formId, f.classificationType)
            )
          )
          .sortBy(_.envelopeId)
    }

    "stop a superseded run so no envelope is updated twice" in {
      val ids = (1 to 12).map(i => s"s$i").toList
      val files = ids.map(id => DmsMetadataFileSelection(id, s"$id-metadata.xml", None))
      val session = newSession(ids, DmsMetadataBulkUpdateStatus.Submitting).copy(selectedFiles = files)
      repository.insert(session).futureValue
      gate = Promise[Unit]()
      updateRequests.clear()

      // The first run hangs updating the first chunk, s1 to s10
      job.start(session)
      eventually(repository.find(session._id).futureValue.get.inFlightEnvelopeIds should contain("s1"))

      // Another instance resumes it, then the first run's update completes
      repository.claimStalled(session._id, Instant.now.plusSeconds(1), "user").futureValue shouldBe defined
      job.start(repository.find(session._id).futureValue.get)
      val submitted = awaitStatus(session._id, DmsMetadataBulkUpdateStatus.Submitted)
      gate.success(())
      Thread.sleep(500)

      val updated = updateRequests.asScala.toList.flatMap(_.envelopeIds)
      updated.sorted shouldBe ids.sorted
      val finalSession = repository.find(session._id).futureValue.get
      finalSession shouldBe submitted
      finalSession.results.filter(_.error.exists(_.contains("Interrupted"))).map(_.envelopeId) shouldBe ids.take(10)
      finalSession.results.filter(_.error.isEmpty).map(_.envelopeId) shouldBe ids.drop(10)
    }

    "resume an interrupted submission without resending the envelopes that were in flight" in {
      val files = List("x1", "x2").map(id => DmsMetadataFileSelection(id, s"$id-metadata.xml", None))
      val session = newSession(List("x1", "x2"), DmsMetadataBulkUpdateStatus.Submitting).copy(
        selectedFiles = files,
        inFlightEnvelopeIds = List("x1"),
        jobHeartbeat = Some(Instant.now.minusSeconds(600))
      )
      repository.insert(session).futureValue
      repository.claimStalled(session._id, job.staleBefore, "user").futureValue shouldBe defined
      repository.claimStalled(session._id, job.staleBefore, "user").futureValue shouldBe None

      val before = updateCalls.get
      job.start(repository.find(session._id).futureValue.get)
      val submitted = awaitStatus(session._id, DmsMetadataBulkUpdateStatus.Submitted)
      updateCalls.get shouldBe before + 1
      submitted.results.find(_.envelopeId == "x1").flatMap(_.error).get should include("Interrupted")
      submitted.results.find(_.envelopeId == "x2").flatMap(_.error) shouldBe None
    }
  }

  "DmsMetadataBulkUpdateSessionRepo job writes" should {
    "only be made by the session's current job run" in {
      val session = newSession(List("a"), DmsMetadataBulkUpdateStatus.Submitting)
      repository.insert(session).futureValue
      val runId = session.jobRunId.get
      repository.setInFlight(session._id, "stale-run", List("a")).futureValue shouldBe None
      repository.completeSubmission(session._id, "stale-run").futureValue shouldBe None
      repository.setInFlight(session._id, runId, List("a")).futureValue shouldBe defined

      val claimed = repository.claimStalled(session._id, Instant.now.plusSeconds(1), "user").futureValue.get
      claimed.jobRunId should not be Some(runId)
      repository.completeSubmission(session._id, runId).futureValue shouldBe None
      repository.completeSubmission(session._id, claimed.jobRunId.get).futureValue shouldBe defined
    }
  }

  "DmsMetadataBulkUpdateSessionRepo.deleteCancelled" should {
    "only delete cancelled sessions" in {
      val inReview = newSession(List("a"), DmsMetadataBulkUpdateStatus.InReview)
      val cancelled = newSession(List("b"), DmsMetadataBulkUpdateStatus.Cancelled)
      repository.insert(inReview).futureValue
      repository.insert(cancelled).futureValue
      repository.deleteCancelled(inReview._id).futureValue shouldBe false
      repository.deleteCancelled(cancelled._id).futureValue shouldBe true
      repository.find(cancelled._id).futureValue shouldBe None
      repository.find(inReview._id).futureValue shouldBe defined
    }
  }

  "DmsMetadataBulkUpdateSession" should {
    "write instants as ISO strings in the API format" in {
      val session = newSession(List("a"), DmsMetadataBulkUpdateStatus.InReview)
      (Json.toJson(session) \ "createdAt").as[String] shouldBe session.createdAt.toString
      Json.toJson(session).as[DmsMetadataBulkUpdateSession] shouldBe session
    }

    "keep the user's choice for unchanged files after a re-check and reset changed files to their default" in {
      def file(name: String, formId: String, matched: Boolean) =
        DmsMetadataFileMatch(name, None, Some(formId), Some("Q"), matched)
      def sel(envelopeId: String, name: String) = DmsMetadataFileSelection(envelopeId, name, None)
      val previous = List(
        DmsMetadataEnvelopeMatch("e1", List(file("a", "BAD", true), file("b", "OK", false)), true, None),
        DmsMetadataEnvelopeMatch("e2", List(file("c", "BAD", true)), true, None)
      )
      // The user deselected e2's matched file and included e1's unmatched file
      val userSelection = List(sel("e1", "a"), sel("e1", "b"))
      val refreshed = List(
        // a was fixed elsewhere so no longer matches; b is unchanged
        DmsMetadataEnvelopeMatch("e1", List(file("a", "GOOD", false), file("b", "OK", false)), false, None),
        DmsMetadataEnvelopeMatch("e2", List(file("c", "BAD", true)), true, None),
        // A file that was not present before reverts to its default
        DmsMetadataEnvelopeMatch("e3", List(file("d", "BAD", true)), true, None)
      )
      DmsMetadataBulkUpdateSession.retainSelection(previous, userSelection, refreshed) shouldBe
        List(sel("e1", "b"), sel("e3", "d"))
    }

    "restrict a selection to files in the session" in {
      val matches = List(
        DmsMetadataEnvelopeMatch(
          "a",
          List(DmsMetadataFileMatch("a-metadata.xml", None, None, None, matched = true)),
          true,
          None
        )
      )
      val session = newSession(List("a"), DmsMetadataBulkUpdateStatus.InReview).copy(matches = matches)
      val valid = DmsMetadataFileSelection("a", "a-metadata.xml", None)
      session.validSelection(List(valid, valid, DmsMetadataFileSelection("z", "z-metadata.xml", None))) shouldBe List(
        valid
      )
    }
  }
}
