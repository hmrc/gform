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

import org.slf4j.{ Logger, LoggerFactory }
import uk.gov.hmrc.http.HeaderCarrier

import java.time.Instant
import scala.concurrent.duration._
import scala.concurrent.{ ExecutionContext, Future }
import scala.util.control.NonFatal

/** Runs the envelope check and the submission of a bulk update session in the background, a chunk of envelopes at
  * a time. Progress is saved to the session after every chunk, so the user can refresh the page to follow it and an
  * interrupted job (e.g. the service restarted) can be resumed.
  *
  * Gform runs on several instances, so every step is applied only while this job run still owns the session (its
  * `jobRunId`). A job that has been superseded, e.g. resumed on another instance while it was slow, stops at its next
  * step rather than processing envelopes the new run is also processing.
  */
class DmsMetadataBulkUpdateJob(
  bulkUpdateAlgebra: DmsMetadataBulkUpdateAlgebra[Future],
  sessionRepo: DmsMetadataBulkUpdateSessionRepo
)(implicit ec: ExecutionContext) {
  import DmsMetadataBulkUpdateJob._

  private val logger: Logger = LoggerFactory.getLogger(getClass)

  def staleBefore: Instant = Instant.now.minusMillis(stalledAfter.toMillis)

  /** Starts the job for a session that has just been put into Checking or Submitting */
  def start(session: DmsMetadataBulkUpdateSession): Unit =
    (session.status, session.jobRunId) match {
      case (DmsMetadataBulkUpdateStatus.Checking, Some(runId)) =>
        runInBackground(session._id, "check")(check(session._id, runId))
      case (DmsMetadataBulkUpdateStatus.Submitting, Some(runId)) =>
        runInBackground(session._id, "submit")(submit(session._id, runId))
      case _ => ()
    }

  /** The session, if it is in the expected status and still owned by this job run */
  private def owned(
    sessionId: String,
    runId: String,
    status: DmsMetadataBulkUpdateStatus
  ): Future[Option[DmsMetadataBulkUpdateSession]] =
    sessionRepo.find(sessionId).map(_.filter(s => s.status == status && s.jobRunId.contains(runId)))

  /** Carries on with the next step if the last one was applied, otherwise the session was cancelled or taken over */
  private def continue(sessionId: String, step: Option[DmsMetadataBulkUpdateSession])(next: => Future[Unit]) =
    step.fold {
      logger.info(s"DMS metadata bulk update job for session '$sessionId' stopped, it no longer owns the session")
      Future.unit
    }(_ => next)

  private def runInBackground(sessionId: String, name: String)(job: => Future[Unit]): Unit = {
    logger.info(s"Starting DMS metadata bulk update $name job for session '$sessionId'")
    Future(job).flatten
      .map(_ => logger.info(s"DMS metadata bulk update $name job for session '$sessionId' finished"))
      .recover { case NonFatal(ex) =>
        // The session is left as it is, so it shows as stalled and can be resumed by the user
        logger.error(s"DMS metadata bulk update $name job for session '$sessionId' failed", ex)
      }
    ()
  }

  private def check(sessionId: String, runId: String): Future[Unit] = {
    implicit val hc: HeaderCarrier = HeaderCarrier()
    owned(sessionId, runId, DmsMetadataBulkUpdateStatus.Checking).flatMap {
      case Some(session) =>
        val checked = session.pendingMatches.map(_.envelopeId).toSet
        session.envelopeIds.filterNot(checked).take(checkChunkSize) match {
          case Nil =>
            val selected =
              if (session.lastCheckedAt.isEmpty) DmsMetadataBulkUpdateSession.matchedFiles(session.pendingMatches)
              else
                DmsMetadataBulkUpdateSession
                  .retainSelection(session.matches, session.selectedFiles, session.pendingMatches)
            val ordered = orderLike(session.envelopeIds, session.pendingMatches)(_.envelopeId)
            sessionRepo.completeCheck(sessionId, runId, ordered, selected).flatMap(continue(sessionId, _)(Future.unit))
          case chunk =>
            bulkUpdateAlgebra
              .preview(session.criteria.toRequest(chunk))
              .map[Either[String, List[DmsMetadataEnvelopeMatch]]](Right(_))
              .recover { case NonFatal(ex) => Left(ex.getMessage) }
              .flatMap { result =>
                val matches = result.fold(
                  error =>
                    chunk.map(id => DmsMetadataEnvelopeMatch(id, Nil, matched = false, Some(s"Check failed: $error"))),
                  // gform returns one entry per envelope, but guard against any being missing so the job always progresses
                  found =>
                    found ++ chunk
                      .filterNot(found.map(_.envelopeId).toSet)
                      .map(id => DmsMetadataEnvelopeMatch(id, Nil, matched = false, Some("Envelope not checked")))
                )
                sessionRepo.appendPendingMatches(sessionId, runId, matches)
              }
              .flatMap(continue(sessionId, _)(check(sessionId, runId)))
        }
      case _ => Future.unit
    }
  }

  private def submit(sessionId: String, runId: String): Future[Unit] = {
    implicit val hc: HeaderCarrier = HeaderCarrier()
    owned(sessionId, runId, DmsMetadataBulkUpdateStatus.Submitting).flatMap {
      case Some(session) =>
        if (session.inFlightEnvelopeIds.nonEmpty) {
          // A previous run was interrupted part way through these envelopes, so it is unsafe to resend them
          val interrupted = session.inFlightEnvelopeIds.map(id =>
            DmsMetadataEnvelopeUpdateResult(
              id,
              Nil,
              Nil,
              Some("Interrupted while being processed - the outcome is unknown, check the envelope before retrying")
            )
          )
          sessionRepo
            .appendResults(sessionId, runId, interrupted)
            .flatMap(continue(sessionId, _)(submit(sessionId, runId)))
        } else {
          val done = session.results.map(_.envelopeId).toSet
          session.selectedFiles.map(_.envelopeId).distinct.filterNot(done).take(submitChunkSize) match {
            case Nil =>
              sessionRepo.completeSubmission(sessionId, runId).flatMap(continue(sessionId, _)(Future.unit))
            case chunk =>
              val chunkSet = chunk.toSet
              val request = session.criteria.toRequest(
                chunk,
                session.selectedFiles.filter(f => chunkSet(f.envelopeId)),
                reviewedValues(session, chunkSet)
              )
              sessionRepo.setInFlight(sessionId, runId, chunk).flatMap {
                case None => continue(sessionId, None)(Future.unit)
                case Some(_) =>
                  bulkUpdateAlgebra
                    .update(request)
                    .map[Either[String, List[DmsMetadataEnvelopeUpdateResult]]](Right(_))
                    .recover { case NonFatal(ex) => Left(ex.getMessage) }
                    .flatMap { result =>
                      val results = result.fold(
                        error =>
                          chunk.map(id =>
                            DmsMetadataEnvelopeUpdateResult(
                              id,
                              Nil,
                              Nil,
                              Some(
                                s"Update failed - the outcome is unknown, check the envelope before retrying: $error"
                              )
                            )
                          ),
                        found =>
                          found ++ chunk
                            .filterNot(found.map(_.envelopeId).toSet)
                            .map(id =>
                              DmsMetadataEnvelopeUpdateResult(id, Nil, Nil, Some("No result returned for envelope"))
                            )
                      )
                      logger.info(
                        s"DMS metadata bulk update session '$sessionId' processed ${results.size} envelopes (${results
                          .count(_.error.isDefined)} failed)"
                      )
                      sessionRepo.appendResults(sessionId, runId, results)
                    }
                    .flatMap(continue(sessionId, _)(submit(sessionId, runId)))
              }
          }
        }
      case _ => Future.unit
    }
  }

  /** The values each selected file had when it was reviewed, so files changed since are not updated */
  private def reviewedValues(
    session: DmsMetadataBulkUpdateSession,
    envelopeIds: Set[String]
  ): List[DmsMetadataFileExpectation] =
    for {
      m <- session.matches if envelopeIds(m.envelopeId)
      f <- m.files
    } yield DmsMetadataFileExpectation(m.envelopeId, f.fileName, f.subDirectory, f.formId, f.classificationType)

  private def orderLike[A](ids: List[String], as: List[A])(id: A => String): List[A] = {
    val byId = as.map(a => id(a) -> a).toMap
    ids.flatMap(byId.get)
  }
}

object DmsMetadataBulkUpdateJob {
  val checkChunkSize = 25
  val submitChunkSize = 10
  val stalledAfter: FiniteDuration = 5.minutes
}
