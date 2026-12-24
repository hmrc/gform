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

import org.bson.conversions.Bson
import org.mongodb.scala.model.Filters.{ and, equal, exists, in, lt, or }
import org.mongodb.scala.model.Projections.include
import org.mongodb.scala.model.Sorts.descending
import org.mongodb.scala.model.{ FindOneAndUpdateOptions, IndexModel, IndexOptions, Indexes, ReturnDocument, Updates }
import play.api.libs.json.{ Json, Writes }
import uk.gov.hmrc.mongo.MongoComponent
import uk.gov.hmrc.mongo.play.json.formats.MongoJavatimeFormats
import uk.gov.hmrc.mongo.play.json.{ Codecs, PlayMongoRepository }

import java.time.Instant
import java.util.UUID
import scala.concurrent.{ ExecutionContext, Future }

/** Sessions are kept indefinitely as an audit of what was changed and resent, so there is no TTL index */
class DmsMetadataBulkUpdateSessionRepo(mongoComponent: MongoComponent)(implicit ec: ExecutionContext)
    extends PlayMongoRepository[DmsMetadataBulkUpdateSession](
      mongoComponent,
      "dmsMetadataBulkUpdateSession",
      DmsMetadataBulkUpdateSession.mongoFormat,
      Seq(IndexModel(Indexes.descending("createdAt"), IndexOptions().name("createdAtIdx")))
    ) {
  override lazy val requiresTtlIndex: Boolean = false

  import DmsMetadataBulkUpdateStatus._

  private val returnUpdated = FindOneAndUpdateOptions().returnDocument(ReturnDocument.AFTER)

  private def bson[A: Writes](a: A) = Codecs.toBson(Json.toJson(a))
  private def instant(i: Instant) = Codecs.toBson(i)(MongoJavatimeFormats.instantFormat)
  private def setStatus(status: DmsMetadataBulkUpdateStatus) = Updates.set("status", status.value)
  private def heartbeat = Updates.set("jobHeartbeat", instant(Instant.now))
  private def newJobRun = Updates.set("jobRunId", UUID.randomUUID().toString)

  def insert(session: DmsMetadataBulkUpdateSession): Future[Unit] =
    collection.insertOne(session).toFuture().map(_ => ())

  def find(id: String): Future[Option[DmsMetadataBulkUpdateSession]] =
    collection.find(equal("_id", id)).headOption()

  /** Deletes the session only if it has been cancelled, returning whether it was deleted */
  def deleteCancelled(id: String): Future[Boolean] =
    collection
      .deleteOne(and(equal("_id", id), equal("status", Cancelled.value)))
      .toFuture()
      .map(_.getDeletedCount > 0)

  def list(limit: Int): Future[List[DmsMetadataBulkUpdateSessionSummary]] =
    collection
      .find[org.bson.BsonDocument]()
      .projection(include(DmsMetadataBulkUpdateSessionSummary.fields: _*))
      .sort(descending("createdAt"))
      .limit(limit)
      .toFuture()
      .map(_.toList.map(doc => Codecs.fromBson(doc)(DmsMetadataBulkUpdateSessionSummary.mongoFormat)))

  /** Applies the updates only if the session is in one of the expected statuses, returning the updated session.
    * User actions record who made the change, background job steps record a heartbeat instead.
    */
  private def updateIfStatus(
    id: String,
    expected: Seq[DmsMetadataBulkUpdateStatus],
    user: Option[String],
    updates: Bson*
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    update(and(equal("_id", id), in("status", expected.map(_.value): _*)), user, updates: _*)

  /** A background job step, applied only if the job run still owns the session */
  private def jobUpdate(
    id: String,
    runId: String,
    expected: DmsMetadataBulkUpdateStatus,
    updates: Bson*
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    update(and(equal("_id", id), equal("status", expected.value), equal("jobRunId", runId)), None, updates: _*)

  private def update(
    filter: Bson,
    user: Option[String],
    updates: Bson*
  ): Future[Option[DmsMetadataBulkUpdateSession]] = {
    val audit = user.fold(Seq(heartbeat))(u =>
      Seq(Updates.set("lastUpdatedBy", u), Updates.set("lastUpdated", instant(Instant.now)))
    )
    collection
      .findOneAndUpdate(
        filter,
        Updates.combine(updates ++ audit: _*),
        returnUpdated
      )
      .headOption()
  }

  def saveSelection(
    id: String,
    selectedFiles: List[DmsMetadataFileSelection],
    user: String
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    updateIfStatus(
      id,
      Seq(InReview),
      Some(user),
      Updates.set("selectedFiles", bson(selectedFiles)),
      Updates.set("counts.selectedFiles", selectedFiles.size)
    )

  /** Starts re-checking the envelopes, keeping the user's selection to reapply once the check completes */
  def startCheck(
    id: String,
    selectedFiles: List[DmsMetadataFileSelection],
    user: String
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    updateIfStatus(
      id,
      Seq(InReview),
      Some(user),
      setStatus(Checking),
      Updates.set("selectedFiles", bson(selectedFiles)),
      Updates.set("pendingMatches", bson(List.empty[DmsMetadataEnvelopeMatch])),
      Updates.set("counts.checked", 0),
      heartbeat,
      newJobRun
    )

  def appendPendingMatches(
    id: String,
    runId: String,
    matches: List[DmsMetadataEnvelopeMatch]
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    jobUpdate(
      id,
      runId,
      Checking,
      Updates.pushEach("pendingMatches", matches.map(m => Codecs.toBson(m)): _*),
      Updates.inc("counts.checked", matches.size)
    )

  def completeCheck(
    id: String,
    runId: String,
    matches: List[DmsMetadataEnvelopeMatch],
    selectedFiles: List[DmsMetadataFileSelection]
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    jobUpdate(
      id,
      runId,
      Checking,
      setStatus(InReview),
      Updates.set("matches", bson(matches)),
      Updates.set("pendingMatches", bson(List.empty[DmsMetadataEnvelopeMatch])),
      Updates.set("selectedFiles", bson(selectedFiles)),
      Updates.set("lastCheckedAt", instant(Instant.now)),
      Updates.set("counts.files", matches.map(_.files.size).sum),
      Updates.set("counts.matchedFiles", matches.map(_.files.count(_.matched)).sum),
      Updates.set("counts.selectedFiles", selectedFiles.size)
    )

  def cancel(id: String, user: String): Future[Option[DmsMetadataBulkUpdateSession]] =
    updateIfStatus(id, Seq(InReview, Checking), Some(user), setStatus(Cancelled))

  /** Atomically claims an in-review session for submission so it cannot be submitted twice */
  def startSubmission(
    id: String,
    selectedFiles: List[DmsMetadataFileSelection],
    user: String
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    updateIfStatus(
      id,
      Seq(InReview),
      Some(user),
      setStatus(Submitting),
      Updates.set("selectedFiles", bson(selectedFiles)),
      Updates.set("results", bson(List.empty[DmsMetadataEnvelopeUpdateResult])),
      Updates.set("inFlightEnvelopeIds", bson(List.empty[String])),
      Updates.set("counts.selectedFiles", selectedFiles.size),
      Updates.set("counts.submittingEnvelopes", selectedFiles.map(_.envelopeId).distinct.size),
      Updates.set("counts.processed", 0),
      Updates.set("counts.failed", 0),
      heartbeat,
      newJobRun
    )

  def setInFlight(
    id: String,
    runId: String,
    envelopeIds: List[String]
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    jobUpdate(id, runId, Submitting, Updates.set("inFlightEnvelopeIds", bson(envelopeIds)))

  def appendResults(
    id: String,
    runId: String,
    results: List[DmsMetadataEnvelopeUpdateResult]
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    jobUpdate(
      id,
      runId,
      Submitting,
      Updates.pushEach("results", results.map(r => Codecs.toBson(r)): _*),
      Updates.set("inFlightEnvelopeIds", bson(List.empty[String])),
      Updates.inc("counts.processed", results.size),
      Updates.inc("counts.failed", results.count(_.error.isDefined))
    )

  def completeSubmission(id: String, runId: String): Future[Option[DmsMetadataBulkUpdateSession]] =
    jobUpdate(id, runId, Submitting, setStatus(Submitted))

  /** Claims a running session whose job has stopped updating its heartbeat (e.g. the service restarted) for a new job
    * run. If the old job is in fact still running, it stops at its next step as it no longer owns the session
    */
  def claimStalled(id: String, staleBefore: Instant, user: String): Future[Option[DmsMetadataBulkUpdateSession]] =
    collection
      .findOneAndUpdate(
        and(
          equal("_id", id),
          in("status", running.map(_.value): _*),
          or(lt("jobHeartbeat", instant(staleBefore)), exists("jobHeartbeat", false))
        ),
        Updates.combine(
          heartbeat,
          newJobRun,
          Updates.set("lastUpdatedBy", user),
          Updates.set("lastUpdated", instant(Instant.now))
        ),
        returnUpdated
      )
      .headOption()
}
