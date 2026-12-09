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

package uk.gov.hmrc.gform.integrationFramework

import org.slf4j.LoggerFactory
import play.api.libs.json._
import play.api.mvc._
import uk.gov.hmrc.gform.config.{ AuthorizationName, ConfigModule }
import uk.gov.hmrc.gform.controllers.BaseController
import uk.gov.hmrc.gform.sharedmodel.DataRetrieveDefinitions
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.ProfileName
import uk.gov.hmrc.gform.wshttp.WSHttpModule
import uk.gov.hmrc.http.HttpReads.Implicits.readRaw
import uk.gov.hmrc.http.client.RequestBuilder
import uk.gov.hmrc.http.{ HeaderCarrier, HttpException, StringContextOps }

import java.net.URL
import java.time.format.DateTimeFormatter
import java.time.{ ZoneOffset, ZonedDateTime }
import scala.concurrent.ExecutionContext
import scala.util.Try

case class ManageEmailsResponse(primaryEmail: String, secondaryEmails: Seq[String])

object ManageEmailsResponse {
  implicit val format: Format[ManageEmailsResponse] = Json.format
}

class IfController(configModule: ConfigModule, wSHttpModule: WSHttpModule, cc: ControllerComponents)(implicit
  ec: ExecutionContext
) extends BaseController(cc) {

  private val logger = LoggerFactory.getLogger(getClass)

  private class IfRequest(fullUrl: URL, headers: Seq[(String, String)]) {
    def get(implicit hc: HeaderCarrier): RequestBuilder =
      wSHttpModule.httpClient.get(url"$fullUrl")(hc).setHeader(headers: _*)
    def post(implicit hc: HeaderCarrier): RequestBuilder =
      wSHttpModule.httpClient.post(url"$fullUrl")(hc).setHeader(headers: _*)
  }

  private def ifRequest(path: String, correlationId: String, authorizationName: AuthorizationName) = {
    val profileConfig = configModule.DestinationsServicesConfig()(
      ProfileName("cma")
    ) //TODO: Not sure if it's a good idea to pull config from "cma" profile
    val fullUrl = s"${profileConfig.baseUrl}$path"

    val auth = profileConfig.authorizationMap.getOrElse(
      authorizationName,
      throw new RuntimeException(s"""Authorization name: "$authorizationName" is not available for profile "cma" """)
    )

    val headers = Seq(
      "Accept"           -> "application/json",
      "X-Forwarded-Host" -> "MDTP",
      "X-Correlation-Id" -> correlationId,
      "Date" -> DateTimeFormatter
        .ofPattern("EEE, dd MMM yyyy HH:mm:ss 'UTC'")
        .format(ZonedDateTime.now(ZoneOffset.UTC)),
      "Authorization" -> auth.value
    )

    new IfRequest(url"$fullUrl", headers)
  }

  private def withCorrelationIdHeader[T](req: Request[_])(f: String => T) =
    req.headers
      .get("correlationId")
      .map(correlationId => f(correlationId))
      .getOrElse(throw new RuntimeException("Request didn't contain correlationId header"))

  def manageEmails(eori: String): Action[AnyContent] = Action.async { implicit req =>
    withCorrelationIdHeader(req) { correlationId =>
      val urlPath = DataRetrieveDefinitions.ftaManageEmails.getFilledPath(
        Map("eori" -> eori)
      )

      ifRequest(urlPath, correlationId, AuthorizationName("ifta")).get.execute
        .map { resp =>
          if (resp.status > 299) {
            // GFORMS-4768 - reduce app error messages for 400 and 404 responses from IF manageemails API call, as these
            // are expected for some scenarios (e.g. when the user has no emails or the user isn't found). Log these as
            // warnings instead of errors.
            val msg = s"non 2xx response from IF manageemails. Response code: ${resp.status}. Body: ${resp.body}"
            if (
              resp.status == 500 && (resp.body
                .contains("with statusCode: 400") || resp.body.contains("with statusCode: 404"))
            ) {
              logger.warn(msg)
            } else {
              logger.error(msg)
            }
          }

          val respTyped = resp.json.validate[ManageEmailsResponse]

          respTyped match {
            case JsSuccess(respTyped, path) =>
              val respSeq = respTyped.secondaryEmails match {
                case Seq() =>
                  Seq(
                    JsObject(
                      Map(
                        "primaryEmail"   -> JsString(respTyped.primaryEmail),
                        "secondaryEmail" -> JsString("")
                      )
                    )
                  )
                case seq =>
                  seq.map { secondaryEmail =>
                    JsObject(
                      Map(
                        "primaryEmail"   -> JsString(respTyped.primaryEmail),
                        "secondaryEmail" -> JsString(secondaryEmail)
                      )
                    )
                  }
              }

              val transformedJsonResp = Json.toJson(respSeq)
              Status(resp.status)(transformedJsonResp).as("application/json")
            case JsError(errors) =>
              Status(resp.status)(resp.body).as("application/json")
          }
        }
        .recover(standardErrors(correlationId))
    }
  }

  def verifyPodStatus(podReference: String): Action[AnyContent] = Action.async { implicit req =>
    withCorrelationIdHeader(req) { correlationId =>
      val urlPath = DataRetrieveDefinitions.ftaVerifyPodStatus.getFilledPath(
        Map("podReference" -> podReference)
      )

      ifRequest(urlPath, correlationId, AuthorizationName("gccverify")).get.execute
        .map { resp =>
          val body = resp.body
          if (resp.status > 299) {
            val msg = s"non 2xx response from IF verifyPodStatus. Response code: ${resp.status}. Body: $body"
            if (resp.status == 500 && body.contains("with statusCode: 400")) {
              logger.warn(msg)
            } else {
              logger.error(msg)
            }
          }

          val responseBody = if (resp.status == 200) {
            Json.parse(body).validate[VerifyPodStatusResponse] match {
              case JsSuccess(verifyResponse, _) => Json.toJson(verifyResponse.transform).toString()
              case JsError(errors) =>
                logger.debug(s"Failed to parse IF verifyPodStatus response body: ${resp.body}, with errors: $errors")
                body
            }
          } else {
            body
          }

          Status(resp.status)(responseBody).as("application/json")
        }
        .recover(standardErrors(correlationId))
    }
  }

  def podAuthorisationDetails(podReference: String): Action[AnyContent] = Action.async { implicit req =>
    withCorrelationIdHeader(req) { correlationId =>
      val urlPath = DataRetrieveDefinitions.ftaPodAuthorisationDetails.getFilledPath(
        Map("podReference" -> podReference)
      )

      ifRequest(urlPath, correlationId, AuthorizationName("gccftalookup")).get.execute
        .map { resp =>
          val body = resp.body
          // EIS returns backend (PDS) errors as HTTP 500, with the backend status in errorDetail.errorCode.
          // A backend 404 means there is no authorisation for the POD reference, so return it as a 404, which
          // gform-frontend treats as an empty data retrieve result.
          val isBackendNotFound = resp.status == 500 && isBackendError(body, "404")
          val status = if (isBackendNotFound) NOT_FOUND else resp.status

          if (resp.status > 299) {
            val msg =
              s"non 2xx response from IF podAuthorisationDetails. Response code: ${resp.status}. Body: $body"
            if (isBackendNotFound) logger.warn(msg) else logger.error(msg)
          }

          val responseBody = if (resp.status == 200) {
            Json.parse(body).validate[PodAuthorisationDetailsResponse] match {
              case JsSuccess(detailsResponse, _) => Json.toJson(detailsResponse.transform).toString()
              case JsError(errors) =>
                logger.debug(
                  s"Failed to parse IF podAuthorisationDetails response body: $body, with errors: $errors"
                )
                body
            }
          } else {
            body
          }

          Status(status)(responseBody).as("application/json")
        }
        .recover(standardErrors(correlationId))
    }
  }

  private def isBackendError(body: String, errorCode: String): Boolean =
    Try(Json.parse(body)).toOption.exists { json =>
      val errorDetail = json \ "errorDetail"
      val code = (errorDetail \ "errorCode").toOption.collect {
        case JsString(value) => value
        case JsNumber(value) => value.toString
      }
      (errorDetail \ "source").asOpt[String].contains("Backend") && code.contains(errorCode)
    }

  private def standardErrors(correlationId: String): PartialFunction[Throwable, Result] = {
    case e: HttpException =>
      logger.error(
        s"Connection with IF failed. Status: ${e.responseCode}. Message: ${e.message}. CorrelationId: $correlationId"
      )
      Status(e.responseCode)(e.message)
    case e =>
      logger.error(s"Connection with IF failed. Message: ${e.getMessage}. CorrelationId: $correlationId", e)
      ServiceUnavailable
  }
}
