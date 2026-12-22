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

import play.api.libs.json.{ Format, JsError, JsString, JsSuccess, Json, OFormat, Reads, Writes }
import uk.gov.hmrc.mongo.play.json.formats.MongoJavatimeFormats

import java.time.Instant

sealed abstract class DmsMetadataBulkUpdateStatus(val value: String)

object DmsMetadataBulkUpdateStatus {
  case object Checking extends DmsMetadataBulkUpdateStatus("Checking")
  case object InReview extends DmsMetadataBulkUpdateStatus("InReview")
  case object Submitting extends DmsMetadataBulkUpdateStatus("Submitting")
  case object Submitted extends DmsMetadataBulkUpdateStatus("Submitted")
  case object Cancelled extends DmsMetadataBulkUpdateStatus("Cancelled")
  case object Failed extends DmsMetadataBulkUpdateStatus("Failed")

  val values: List[DmsMetadataBulkUpdateStatus] = List(Checking, InReview, Submitting, Submitted, Cancelled, Failed)

  /** Statuses in which a background job is working through the envelopes */
  val running: List[DmsMetadataBulkUpdateStatus] = List(Checking, Submitting)

  implicit val format: Format[DmsMetadataBulkUpdateStatus] = Format(
    Reads {
      case JsString(s) =>
        values
          .find(_.value == s)
          .fold[play.api.libs.json.JsResult[DmsMetadataBulkUpdateStatus]](JsError(s"Unknown status '$s'"))(JsSuccess(_))
      case other => JsError(s"Expected status string, got $other")
    },
    Writes(status => JsString(status.value))
  )
}

final case class DmsMetadataBulkUpdateCriteria(
  incorrectFormIds: List[String],
  incorrectClassificationTypes: List[String],
  correctFormId: Option[String],
  correctClassificationType: Option[String]
) {
  def toRequest(
    envelopeIds: List[String],
    selectedFiles: List[DmsMetadataFileSelection] = Nil,
    expectedValues: List[DmsMetadataFileExpectation] = Nil
  ): DmsMetadataBulkUpdateRequest =
    DmsMetadataBulkUpdateRequest(
      envelopeIds,
      incorrectFormIds,
      incorrectClassificationTypes,
      correctFormId,
      correctClassificationType,
      selectedFiles,
      expectedValues
    )

  def validationErrors: List[String] =
    List(
      if (incorrectFormIds.isEmpty && incorrectClassificationTypes.isEmpty)
        Some("At least one incorrect form_id or classification_type must be provided")
      else None,
      if (correctFormId.forall(_.trim.isEmpty) && correctClassificationType.forall(_.trim.isEmpty))
        Some("A correct form_id and/or classification_type must be provided")
      else None
    ).flatten
}

object DmsMetadataBulkUpdateCriteria {
  implicit val format: OFormat[DmsMetadataBulkUpdateCriteria] = Json.format[DmsMetadataBulkUpdateCriteria]
}

/** Denormalised progress counts, so the session list does not need to load every match and result */
final case class DmsMetadataBulkUpdateCounts(
  checked: Int = 0,
  files: Int = 0,
  matchedFiles: Int = 0,
  selectedFiles: Int = 0,
  submittingEnvelopes: Int = 0,
  processed: Int = 0,
  failed: Int = 0
)

object DmsMetadataBulkUpdateCounts {
  implicit val format: OFormat[DmsMetadataBulkUpdateCounts] =
    Json.using[Json.WithDefaultValues].format[DmsMetadataBulkUpdateCounts]
}

/** The fields needed to list sessions */
final case class DmsMetadataBulkUpdateSessionSummary(
  _id: String,
  createdBy: String,
  createdAt: Instant,
  lastUpdatedBy: String,
  lastUpdated: Instant,
  uploadedFileName: Option[String],
  criteria: DmsMetadataBulkUpdateCriteria,
  envelopeCount: Int,
  status: DmsMetadataBulkUpdateStatus,
  counts: DmsMetadataBulkUpdateCounts = DmsMetadataBulkUpdateCounts()
)

object DmsMetadataBulkUpdateSessionSummary {
  val fields: List[String] = List(
    "_id",
    "createdBy",
    "createdAt",
    "lastUpdatedBy",
    "lastUpdated",
    "uploadedFileName",
    "criteria",
    "envelopeCount",
    "status",
    "counts"
  )

  implicit val format: OFormat[DmsMetadataBulkUpdateSessionSummary] =
    Json.using[Json.WithDefaultValues].format[DmsMetadataBulkUpdateSessionSummary]

  val mongoFormat: OFormat[DmsMetadataBulkUpdateSessionSummary] = {
    implicit val instantFormat: Format[Instant] = MongoJavatimeFormats.instantFormat
    Json.using[Json.WithDefaultValues].format[DmsMetadataBulkUpdateSessionSummary]
  }
}

/** A bulk update of the form_id and/or classification_type in DMS metadata files, kept indefinitely as an audit of
  * what was changed and resent.
  *
  * @param pendingMatches matches found so far by an in-progress check, which replace `matches` once complete
  * @param inFlightEnvelopeIds envelopes currently being submitted. If a submission is interrupted these are recorded
  *                            as outcome unknown rather than being resent
  * @param jobHeartbeat updated by the background job as it progresses, used to detect an interrupted job
  * @param jobRunId identifies the background job run that owns the session. Starting or resuming a job gives it a new
  *                 id, and a job stops as soon as it no longer owns the session, so two instances never process the
  *                 same session at once (e.g. if a slow job is resumed on another instance while it is still running)
  */
final case class DmsMetadataBulkUpdateSession(
  _id: String,
  createdBy: String,
  createdAt: Instant,
  lastUpdatedBy: String,
  lastUpdated: Instant,
  uploadedFileName: Option[String],
  criteria: DmsMetadataBulkUpdateCriteria,
  envelopeIds: List[String],
  envelopeCount: Int,
  matches: List[DmsMetadataEnvelopeMatch] = Nil,
  pendingMatches: List[DmsMetadataEnvelopeMatch] = Nil,
  lastCheckedAt: Option[Instant] = None,
  selectedFiles: List[DmsMetadataFileSelection] = Nil,
  status: DmsMetadataBulkUpdateStatus,
  results: List[DmsMetadataEnvelopeUpdateResult] = Nil,
  inFlightEnvelopeIds: List[String] = Nil,
  jobHeartbeat: Option[Instant] = None,
  counts: DmsMetadataBulkUpdateCounts = DmsMetadataBulkUpdateCounts(),
  jobRunId: Option[String] = None
) {
  def allFiles: List[DmsMetadataFileSelection] =
    matches.flatMap(m => m.files.map(f => DmsMetadataFileSelection(m.envelopeId, f.fileName, f.subDirectory)))

  /** Restricts a selection to files that belong to this session, in the order they appear */
  def validSelection(selectedFiles: List[DmsMetadataFileSelection]): List[DmsMetadataFileSelection] = {
    val selected = selectedFiles.toSet
    allFiles.filter(selected).distinct
  }
}

object DmsMetadataBulkUpdateSession {

  /** Selects every matched file, the default before the user changes the selection */
  def matchedFiles(matches: List[DmsMetadataEnvelopeMatch]): List[DmsMetadataFileSelection] =
    for {
      m <- matches
      f <- m.files if f.matched
    } yield DmsMetadataFileSelection(m.envelopeId, f.fileName, f.subDirectory)

  /** After re-checking envelopes a file keeps the user's previous choice only if its values are unchanged,
    * otherwise it reverts to the default (selected only if it matches) so stale selections are not resent
    */
  def retainSelection(
    previousMatches: List[DmsMetadataEnvelopeMatch],
    previousSelection: List[DmsMetadataFileSelection],
    matches: List[DmsMetadataEnvelopeMatch]
  ): List[DmsMetadataFileSelection] = {
    val previousValues: Map[DmsMetadataFileSelection, (Option[String], Option[String])] = (for {
      m <- previousMatches
      f <- m.files
    } yield DmsMetadataFileSelection(
      m.envelopeId,
      f.fileName,
      f.subDirectory
    ) -> (f.formId -> f.classificationType)).toMap
    val previouslySelected = previousSelection.toSet

    for {
      m <- matches
      f <- m.files
      key = DmsMetadataFileSelection(m.envelopeId, f.fileName, f.subDirectory)
      unchanged = previousValues.get(key).contains(f.formId -> f.classificationType)
      if (if (unchanged) previouslySelected(key) else f.matched)
    } yield key
  }

  implicit val format: OFormat[DmsMetadataBulkUpdateSession] =
    Json.using[Json.WithDefaultValues].format[DmsMetadataBulkUpdateSession]

  val mongoFormat: OFormat[DmsMetadataBulkUpdateSession] = {
    implicit val instantFormat: Format[Instant] = MongoJavatimeFormats.instantFormat
    Json.using[Json.WithDefaultValues].format[DmsMetadataBulkUpdateSession]
  }
}

final case class DmsMetadataBulkUpdateSessionCreate(
  createdBy: String,
  uploadedFileName: Option[String],
  criteria: DmsMetadataBulkUpdateCriteria,
  envelopeIds: List[String]
)

object DmsMetadataBulkUpdateSessionCreate {
  implicit val format: OFormat[DmsMetadataBulkUpdateSessionCreate] = Json.format[DmsMetadataBulkUpdateSessionCreate]
}

/** A user's action on a session. `selectedFiles` is used by the actions that save the selection */
final case class DmsMetadataBulkUpdateSessionAction(
  user: String,
  selectedFiles: List[DmsMetadataFileSelection] = Nil
)

object DmsMetadataBulkUpdateSessionAction {
  implicit val format: OFormat[DmsMetadataBulkUpdateSessionAction] =
    Json.using[Json.WithDefaultValues].format[DmsMetadataBulkUpdateSessionAction]
}
