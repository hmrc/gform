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

import org.slf4j.LoggerFactory
import play.api.libs.json.Json
import play.api.mvc.{ Action, AnyContent, ControllerComponents, Result }
import uk.gov.hmrc.gform.controllers.BaseController

import java.time.Instant
import java.util.UUID
import scala.concurrent.{ ExecutionContext, Future }

class DmsMetadataBulkUpdateSessionController(
  cc: ControllerComponents,
  sessionRepo: DmsMetadataBulkUpdateSessionRepo,
  job: DmsMetadataBulkUpdateJob
)(implicit ec: ExecutionContext)
    extends BaseController(cc) {

  private val logger = LoggerFactory.getLogger(getClass)

  private val maxEnvelopeIds = 2000
  private val maxTicketReferenceLength = 100

  def create(): Action[DmsMetadataBulkUpdateSessionCreate] =
    Action.async(parse.json[DmsMetadataBulkUpdateSessionCreate]) { request =>
      val body = request.body
      val envelopeIds = body.envelopeIds.map(_.trim).filter(_.nonEmpty).distinct
      val ticketReference = body.ticketReference.trim
      val errors = body.criteria.validationErrors ++ List(
        if (ticketReference.isEmpty) Some("An incident or ticket number must be provided")
        else if (ticketReference.length > maxTicketReferenceLength)
          Some(s"The incident or ticket number must be $maxTicketReferenceLength characters or fewer")
        else None,
        if (envelopeIds.isEmpty) Some("At least one envelope id must be provided") else None,
        if (envelopeIds.size > maxEnvelopeIds) Some(s"No more than $maxEnvelopeIds envelope ids can be provided")
        else None
      ).flatten
      if (errors.nonEmpty) Future.successful(BadRequest(Json.obj("errors" -> errors)))
      else {
        val now = Instant.now
        val session = DmsMetadataBulkUpdateSession(
          _id = UUID.randomUUID().toString,
          createdBy = body.createdBy,
          createdAt = now,
          lastUpdatedBy = body.createdBy,
          lastUpdated = now,
          uploadedFileName = body.uploadedFileName,
          ticketReference = ticketReference,
          criteria = body.criteria,
          envelopeIds = envelopeIds,
          envelopeCount = envelopeIds.size,
          status = DmsMetadataBulkUpdateStatus.Checking,
          jobHeartbeat = Some(now),
          jobRunId = Some(UUID.randomUUID().toString)
        )
        sessionRepo.insert(session).map { _ =>
          logger.info(
            s"User '${body.createdBy}' created DMS metadata bulk update session '${session._id}' for ${envelopeIds.size} envelopes (incident or ticket number: $ticketReference)"
          )
          job.start(session)
          Created(Json.obj("_id" -> session._id))
        }
      }
    }

  def list(limit: Int): Action[AnyContent] = Action.async { _ =>
    sessionRepo.list(Math.min(Math.max(limit, 1), 500)).map(sessions => Ok(Json.toJson(sessions)))
  }

  def find(sessionId: String): Action[AnyContent] = Action.async { _ =>
    sessionRepo.find(sessionId).map {
      case Some(session) => Ok(Json.toJson(session))
      case None          => NotFound
    }
  }

  def saveSelection(sessionId: String): Action[DmsMetadataBulkUpdateSessionAction] =
    withSession(sessionId) { (session, action) =>
      sessionRepo.saveSelection(sessionId, session.validSelection(action.selectedFiles), action.user)
    }

  def check(sessionId: String): Action[DmsMetadataBulkUpdateSessionAction] =
    withSession(sessionId) { (session, action) =>
      logger.info(s"User '${action.user}' re-checking DMS metadata bulk update session '$sessionId'")
      sessionRepo.startCheck(sessionId, session.validSelection(action.selectedFiles), action.user).map(started)
    }

  def cancel(sessionId: String): Action[DmsMetadataBulkUpdateSessionAction] =
    withSession(sessionId) { (_, action) =>
      sessionRepo.cancel(sessionId, action.user).map { cancelled =>
        cancelled
          .foreach(_ => logger.info(s"User '${action.user}' cancelled DMS metadata bulk update session '$sessionId'"))
        cancelled
      }
    }

  def submit(sessionId: String): Action[DmsMetadataBulkUpdateSessionAction] =
    withSession(sessionId) { (session, action) =>
      val selectedFiles = session.validSelection(action.selectedFiles)
      if (selectedFiles.isEmpty) Future.successful(None)
      else {
        logSubmission(session, selectedFiles, action.user)
        // Fails to claim the session if it was already submitted or cancelled, e.g. a double submission
        sessionRepo.startSubmission(sessionId, selectedFiles, action.user).map(started)
      }
    }

  def resume(sessionId: String): Action[DmsMetadataBulkUpdateSessionAction] =
    withSession(sessionId) { (_, action) =>
      logger.info(s"User '${action.user}' resuming DMS metadata bulk update session '$sessionId'")
      sessionRepo.claimStalled(sessionId, job.staleBefore, action.user).map(started)
    }

  def delete(sessionId: String, user: String): Action[AnyContent] = Action.async { _ =>
    sessionRepo.deleteCancelled(sessionId).map {
      case true =>
        logger.info(s"User '$user' deleted cancelled DMS metadata bulk update session '$sessionId'")
        NoContent
      case false => Conflict(Json.obj("error" -> "Only an existing cancelled session can be deleted"))
    }
  }

  /** Runs a state transition, responding NoContent if it was applied or Conflict if the session was not in a state
    * that allowed it (e.g. it had already been submitted or cancelled)
    */
  private def withSession(sessionId: String)(
    f: (DmsMetadataBulkUpdateSession, DmsMetadataBulkUpdateSessionAction) => Future[
      Option[DmsMetadataBulkUpdateSession]
    ]
  ): Action[DmsMetadataBulkUpdateSessionAction] =
    Action.async(parse.json[DmsMetadataBulkUpdateSessionAction]) { request =>
      sessionRepo.find(sessionId).flatMap {
        case None => Future.successful(NotFound)
        case Some(session) =>
          f(session, request.body).map[Result] {
            case Some(_) => NoContent
            case None    => Conflict(Json.obj("error" -> s"Session is ${session.status.value}"))
          }
      }
    }

  private def started(maybeSession: Option[DmsMetadataBulkUpdateSession]): Option[DmsMetadataBulkUpdateSession] = {
    maybeSession.foreach(job.start)
    maybeSession
  }

  private def logSubmission(
    session: DmsMetadataBulkUpdateSession,
    selectedFiles: List[DmsMetadataFileSelection],
    user: String
  ): Unit = {
    val c = session.criteria
    logger.info(
      s"User '$user' confirmed DMS metadata bulk update session '${session._id}' (incident or ticket number: ${session.ticketReference}) for ${selectedFiles.size} metadata files in ${selectedFiles.map(_.envelopeId).distinct.size} envelopes (incorrect form_ids: ${c.incorrectFormIds
        .mkString(", ")}, incorrect classification_types: ${c.incorrectClassificationTypes
        .mkString(", ")}, new form_id: ${c.correctFormId.getOrElse("unchanged")}, new classification_type: ${c.correctClassificationType
        .getOrElse("unchanged")})"
    )
  }
}
