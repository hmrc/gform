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

package uk.gov.hmrc.gform.submission.handlebars

import uk.gov.hmrc.gform.config.{ AuthorizationName, ConfigModule }
import uk.gov.hmrc.gform.sharedmodel.form.EnvelopeId
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.{ HttpMethod, ProfileName }
import uk.gov.hmrc.gform.submission.WorkItemHistoryAlgebra
import uk.gov.hmrc.gform.wshttp.WSHttpModule
import uk.gov.hmrc.http.client.RequestBuilder
import uk.gov.hmrc.http.{ HeaderCarrier, StringContextOps }

import java.time.format.DateTimeFormatter
import java.time.{ ZoneOffset, ZonedDateTime }
import scala.concurrent.{ ExecutionContext, Future }
import scala.util.matching.Regex

object HandlebarsHttpApiModule {
  private val standaloneToken: Regex = """^\{(.*)\}$""".r

  // A quoted date literal may contain `)}`; only an unquoted `)}` ends the token.
  private val datePatternPart = """(?:'[^']*'|(?!\)\}).)"""
  private val dynamicToken: Regex = raw"\{(?:envelopeId|dateFormat\(($datePatternPart*+)\))\}".r

  private[handlebars] def resolveHeaderValue(value: String, envelopeId: EnvelopeId): String = {
    lazy val now = ZonedDateTime.now(ZoneOffset.UTC)
    if (dynamicToken.findFirstIn(value).isDefined)
      dynamicToken.replaceAllIn(
        value,
        token =>
          Regex.quoteReplacement(
            Option(token.group(1)).fold(envelopeId.value)(pattern => DateTimeFormatter.ofPattern(pattern).format(now))
          )
      )
    else
      value match {
        case standaloneToken(token) => token
        case literal                => literal
      }
  }
}

class HandlebarsHttpApiModule(
  wSHttpModule: WSHttpModule,
  configModule: ConfigModule,
  workItemHistoryService: WorkItemHistoryAlgebra[Future]
)(implicit ec: ExecutionContext) {

  private def appendUriSegment(base: String, toAppend: String): String =
    if (toAppend.isEmpty) base
    else if (base.endsWith("/") || toAppend.startsWith("/")) s"$base$toAppend"
    else s"$base/$toAppend"

  def buildRequest(
    profile: ProfileName,
    envelopeId: EnvelopeId,
    uri: String,
    method: HttpMethod,
    hc: HeaderCarrier,
    authorizationName: Option[AuthorizationName],
    destinationHttpHeaders: Map[String, String]
  ): RequestBuilder = {
    val profileConfig = configModule.DestinationsServicesConfig()(profile)
    val fullUrl = appendUriSegment(profileConfig.baseUrl, uri)

    val auth = authorizationName
      .map { authName =>
        profileConfig.authorizationMap
          .getOrElse(
            authName,
            throw new RuntimeException(s"""Authorization name "$authName" not found for profile "$profile" """)
          )
      }
      .orElse(profileConfig.authorization)

    val mergedProfileAndDestinationHeaders = profileConfig.httpHeaders ++ destinationHttpHeaders

    val headers: Seq[(String, String)] = hc.extraHeaders ++ mergedProfileAndDestinationHeaders.map { case (k, v) =>
      k -> HandlebarsHttpApiModule.resolveHeaderValue(v, envelopeId)
    }.toSeq ++
      auth
        .orElse(hc.authorization)
        .map(auth => "Authorization" -> auth.value)

    val builder = method match {
      case HttpMethod.GET  => wSHttpModule.httpClient.get(url"$fullUrl")(hc)
      case HttpMethod.POST => wSHttpModule.httpClient.post(url"$fullUrl")(hc)
      case HttpMethod.PUT  => wSHttpModule.httpClient.put(url"$fullUrl")(hc)
    }

    builder.setHeader(headers: _*)
  }

  val handlebarsHttpSubmitter: HandlebarsHttpApiSubmitter =
    new RealHandlebarsHttpApiSubmitter(buildRequest)

  val asyncHandlebarsApiExecutor: AsyncHandlebarsApiExecutor[Future] =
    new RealAsyncHandlebarsApiExecutor(buildRequest, workItemHistoryService)
}
