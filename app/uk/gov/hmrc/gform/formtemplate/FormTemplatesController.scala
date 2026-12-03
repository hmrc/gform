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

package uk.gov.hmrc.gform.formtemplate

import cats.implicits._
import org.slf4j.LoggerFactory
import play.api.libs.json.{ JsObject, Json }
import play.api.mvc._
import uk.gov.hmrc.gform.auditing.loggingHelpers
import uk.gov.hmrc.gform.controllers.BaseController
import uk.gov.hmrc.gform.core.{ FOpt, fromFutureA }
import uk.gov.hmrc.gform.formredirect.FormRedirectService
import uk.gov.hmrc.gform.formtemplate.FormTemplatePIIRefsHelper.PIIDetailsResponse
import uk.gov.hmrc.gform.handlebarstemplate.HandlebarsValidationHelpers
import uk.gov.hmrc.gform.notificationbanner.NotificationService
import uk.gov.hmrc.gform.sharedmodel.LatestFormTemplateNotFoundException
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.DataOutputFormat.HBS
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.Destination.{ AsyncHandlebarsHttpApi, DataStore, HandlebarsHttpApi, HmrcDms }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.{ Destination, Destinations }
import uk.gov.hmrc.gform.sharedmodel.formtemplate._
import uk.gov.hmrc.gform.shutter.ShutterService
import uk.gov.hmrc.gform.translation.TextExtractor

import scala.concurrent.{ ExecutionContext, Future }

class FormTemplatesController(
  controllerComponents: ControllerComponents,
  formTemplateService: FormTemplateService,
  formRedirectService: FormRedirectService,
  shutterService: ShutterService,
  notificationService: NotificationService,
  handler: RequestHandlerAlg[FOpt]
)(implicit
  ex: ExecutionContext
) extends BaseController(controllerComponents) {

  private val logger = LoggerFactory.getLogger(getClass)

  val inputStream = getClass.getClassLoader.getResourceAsStream("formTemplateSchema.json")
  val schemaStream = scala.io.Source.fromInputStream(inputStream).mkString

  def upsert() = Action.async(parse.tolerantText) { implicit request =>
    val templateString: String = request.body
    JsonSchemaValidator.checkSchema(templateString, schemaStream, JsonSchemaErrorParser.parseErrorMessages) match {
      case Left(error) => error.asBadRequest.pure[Future]
      case Right(())   => upsertAndCheckHandlebars(Json.parse(templateString).as[JsObject])
    }
  }

  private def upsertAndCheckHandlebars(jsValue: JsObject): Future[Result] = {
    val formTemplateRaw = FormTemplateRaw(jsValue)

    val optF = for {
      _         <- doUpsert(formTemplateRaw)
      hbsIssues <- checkHandlebars(FormTemplateId(formTemplateRaw._id.value.toLowerCase))
    } yield hbsIssues

    resultFromHbsCheck(optF)
  }

  def validateHandlebars(formTemplateId: FormTemplateId): Action[AnyContent] = Action.async { _ =>
    resultFromHbsCheck(checkHandlebars(formTemplateId))
  }

  private def resultFromHbsCheck(hbsCheck: FOpt[Option[String]]): Future[Result] =
    hbsCheck.fold(_.asBadRequest, _.fold(Results.NoContent)(Results.Ok(_)))

  private def checkHandlebars(formTemplateId: FormTemplateId): FOpt[Option[String]] =
    fromFutureA(
      for {
        formTemplate <- formTemplateService.get(formTemplateId)
        hbsDestinations = (formTemplate.destinations match {
                            case Destinations.DestinationList(destinations, _, _) => destinations.toList
                            case _                                                => List.empty[Destination]
                          }).collect {
                            // format: off
                            case HmrcDms(id, _, _, _, _, _, _, _, Some(HBS), _, _, _, _, Some(p), _, _, _, _,_) => id -> p
                            case DataStore(id, _, _, _, _, _, _, _, _, true, _, _, Some(p), _, _, _, _)         => id -> p
                            case HandlebarsHttpApi(id, _, _, _, Some(p), _, _, _, _, _, _, _, _, _, _)          => id -> p
                            case AsyncHandlebarsHttpApi(id, _, _, _, Some(p), _, _, _, _, _, _, _, _, _)        => id -> p
                            // format: on
                          }
        maybeHbsIssues <- hbsDestinations.traverse { case (id, payload) =>
                            HandlebarsValidationHelpers
                              .validateHandlebarsTemplate(
                                payload,
                                formTemplate,
                                conditionPayload = false
                              )
                              .map(_.map(issues => s"\nDestination ID '${id.id}'\n * $issues"))
                          }
        issues = maybeHbsIssues.flatten
      } yield
        if (issues.nonEmpty)
          Some(s"Handlebars issues found for form template ${formTemplateId.value}:\n${issues.mkString("\n")}")
        else None
    )

  // No Schema validation
  def upsertFast() = Action.async(parse.json[FormTemplateRaw]) { implicit request =>
    val formTemplateRaw: FormTemplateRaw = request.body
    addFormTemplateIdToMdc(FormTemplateId(formTemplateRaw._id.value))
    logger.info(s"FormTemplatesController.upsert: ${loggingHelpers.cleanHeaders(request.headers)}")
    doUpsert(formTemplateRaw).fold(_.asBadRequest, _ => Results.NoContent)
  }

  def validateHtml() = Action.async(parse.tolerantText) { implicit request =>
    val templateString: String = request.body
    val translatableRows: List[List[String]] = TextExtractor.generateTranslatableRows(templateString)

    val maybeInvalidHtmlError = HtmlValidator.validate(
      translatableRows.map {
        case en :: cy :: rest => (en, cy)
        case _                => throw new RuntimeException("en or cy column is missing")
      }
    )

    maybeInvalidHtmlError match {
      case Some(invalidHtmlError) => BadRequest(invalidHtmlError.asJson).pure[Future]
      case None                   => Ok.pure[Future]
    }
  }

  def validateSchema() = Action.async(parse.tolerantText) { implicit request =>
    val templateString: String = request.body
    JsonSchemaValidator.checkSchema(templateString, schemaStream, JsonSchemaErrorParser.parseErrorMessages) match {
      case Left(error) => error.asBadRequest.pure[Future]
      case Right(())   => Ok.pure[Future]
    }
  }

  private def doUpsert(formTemplateRaw: FormTemplateRaw): FOpt[Unit] =
    handler.handleRequest(formTemplateRaw, updateHistory = true)

  def getTitlesWithPII(formTemplateRawId: FormTemplateRawId, filters: Option[String], includeJson: Boolean) =
    Action.async { _ =>
      formTemplateService
        .get(formTemplateRawId)
        .map { ftr =>
          val json = Json.prettyPrint(ftr.value)
          PIIDetailsResponse(
            FormTemplatePIIRefsHelper
              .getTitlesWithPII(json, filters.map(_.split(",").toList).getOrElse(List.empty)),
            if (includeJson) Some(json) else None
          )
        }
        .asOkJson
    }

  def get(id: FormTemplateId) = formTemplateAction("get", id) { _ =>
    findFormTemplate(id).asOkJson
  }

  def getWithRedirects(id: FormTemplateId) = formTemplateAction("getWithRedirects", id) { _ =>
    val formTemplateContext =
      for {
        formTemplate <- findLatestFormTemplate(id)
        redirects    <- formRedirectService.find(formTemplate._id)
      } yield FormTemplateContext(formTemplate, redirects.map(_.redirect))
    formTemplateContext.asOkJson
  }

  def getBehavior(id: FormTemplateId): Action[AnyContent] = formTemplateAction("getBehavior", id) { _ =>
    val formTemplateBehavior =
      for {
        shutter            <- shutterService.find(id)
        notificationBanner <- notificationService.find(id)
      } yield FormTemplateBehavior(shutter, notificationBanner)
    formTemplateBehavior.asOkJson
  }

  def createE2e(id: FormTemplateId): Action[AnyContent] = formTemplateAction("createE2e", id) { _ =>
    formTemplateService.createE2e(id).fold(_.asBadRequest, _ => NoContent)
  }

  private def findFormTemplate(id: FormTemplateId): Future[FormTemplate] =
    formTemplateService
      .find(id)
      .flatMap {
        case Some(ft) => Future.successful(ft)
        case None     => Future.failed(new NoSuchElementException(s"'$id' not found"))
      }

  def getLatest(id: FormTemplateId) = formTemplateAction("getLatest", id) { _ =>
    findLatestFormTemplate(id).asOkJson
  }

  private def findLatestFormTemplate(id: FormTemplateId): Future[FormTemplate] =
    findLatestFormTemplateId(id)
      .flatMap(id =>
        formTemplateService
          .find(id)
          .flatMap {
            case Some(ft) => Future.successful(ft)
            case None     => Future.failed(LatestFormTemplateNotFoundException(s"Latest form template of '$id' not found"))
          }
      )

  private def findLatestFormTemplateId(id: FormTemplateId): Future[FormTemplateId] =
    formRedirectService.find(id) flatMap {
      case Some(fr) => findLatestFormTemplateId(fr.redirect)
      case None     => Future.successful(id)
    }

  def getRaw(id: FormTemplateRawId) = formTemplateAction("getRaw", FormTemplateId(id.value)) { _ =>
    formTemplateService
      .get(id)
      .asOkPrettyJson
  }

  def getRawSensitive(id: String) = formTemplateAction("getRaw", FormTemplateId(id)) { _ =>
    formTemplateService
      .get(FormTemplateRawId(id))
      .asOkJson
  }

  def remove(formTemplateId: FormTemplateId) = formTemplateAction("remove", formTemplateId) { _ =>
    val result = for {
      r <- formTemplateService.delete(formTemplateId)
    } yield r

    result.fold(_.asBadRequest, deleteResults => Ok(Json.toJson(deleteResults)))
  }

  def removeSensitive(formTemplateId: String) = formTemplateAction("remove", FormTemplateId(formTemplateId)) { _ =>
    val result = for {
      r <- formTemplateService.delete(FormTemplateId(formTemplateId))
    } yield r

    result.fold(_.asBadRequest, deleteResults => Ok(Json.toJson(deleteResults)))
  }

  def all() = Action.async { implicit request =>
    logger.info(s"FormTemplatesController.all, ${loggingHelpers.cleanHeaders(request.headers)}")

    formTemplateService.list().asOkJson
  }

  def getRedirects(page: Int, pageSize: Int) = Action.async { _ =>
    formRedirectService.findAllPaginated(page, pageSize).asOkJson
  }

  def getHandlebarsTemplateIds(formTemplateId: FormTemplateId) = Action.async { implicit request =>
    logger.info(s"FormTemplatesController.getAllHandlebarsIds, ${loggingHelpers.cleanHeaders(request.headers)}")
    formTemplateService.getFormTemplateHandlebars(formTemplateId).map(_.map(_.value)).asOkJson
  }
}
