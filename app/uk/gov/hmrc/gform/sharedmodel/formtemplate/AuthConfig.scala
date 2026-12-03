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

package uk.gov.hmrc.gform.sharedmodel.formtemplate

import cats.data.NonEmptyList
import julienrf.json.derived
import play.api.libs.json._
import uk.gov.hmrc.gform.sharedmodel.email.LocalisedEmailTemplateId
import uk.gov.hmrc.gform.sharedmodel.formtemplate.JsonUtils.nelFormat
import uk.gov.hmrc.gform.sharedmodel.{ EmailVerifierService, LocalisedString, ValueClassFormat }

case class EnrolmentAuth(
  serviceId: ServiceId,
  enrolmentCheck: EnrolmentCheck,
  enrolmentOutcomes: EnrolmentOutcomes
)
object EnrolmentAuth {
  implicit val format: OFormat[EnrolmentAuth] = derived.oformat()
}

sealed trait EnrolmentCheck extends Product with Serializable
case class DoCheck(
  enrolmentCheckPredicate: EnrolmentCheckPredicate,
  needEnrolment: NeedEnrolment,
  check: EnrolmentPostCheck
) extends EnrolmentCheck
case object Never extends EnrolmentCheck
object EnrolmentCheck {
  implicit val format: OFormat[EnrolmentCheck] = derived.oformat()
}

sealed trait EnrolmentCheckPredicate extends Product with Serializable
case object Always extends EnrolmentCheckPredicate
case object ForNonAgents extends EnrolmentCheckPredicate
object EnrolmentCheckPredicate {
  implicit val format: OFormat[EnrolmentCheckPredicate] = derived.oformat()
}

sealed trait NeedEnrolment extends Product with Serializable
case class RequireEnrolment(enrolmentSection: EnrolmentSection, enrolmentAction: EnrolmentAction) extends NeedEnrolment
case object RejectAccess extends NeedEnrolment
object NeedEnrolment {
  implicit val format: OFormat[NeedEnrolment] = derived.oformat()
}

sealed trait EnrolmentPostCheck extends Product with Serializable
case object NoCheck extends EnrolmentPostCheck
case class RegimeIdCheck(regimeId: RegimeId) extends EnrolmentPostCheck
object EnrolmentPostCheck {
  implicit val format: OFormat[EnrolmentPostCheck] = derived.oformat()
}

sealed trait EnrolmentCheckVerb extends Product with Serializable
case object NeverVerb extends EnrolmentCheckVerb
case object AlwaysVerb extends EnrolmentCheckVerb
case object ForNonAgentsVerb extends EnrolmentCheckVerb

object EnrolmentCheckVerb {

  private val never = "never"
  private val always = "always"
  private val forNonAgents = "forNonAgents"

  implicit val format: Format[EnrolmentCheckVerb] =
    ADTFormat.formatEnumeration(never -> NeverVerb, always -> AlwaysVerb, forNonAgents -> ForNonAgentsVerb)

  def asString(verb: EnrolmentCheckVerb): String = verb match {
    case NeverVerb        => never
    case AlwaysVerb       => always
    case ForNonAgentsVerb => forNonAgents
  }
}

sealed trait AuthModule extends Product with Serializable

object AuthModule {

  case object Hmrc extends AuthModule
  case object Email extends AuthModule
  case object HmrcAny extends AuthModule
  case object HmrcVerified extends AuthModule
  case object AnonymousAccess extends AuthModule
  case object AWSALBAccess extends AuthModule
  case object OfstedModule extends AuthModule
  case object Composite extends AuthModule

  private val hmrc = "hmrc"
  private val email = "email"
  private val hmrcAny = "hmrcAny"
  private val hmrcVerified = "hmrcVerified"
  private val anonymous = "anonymous"
  private val awsAlb = "awsAlbAuth"
  private val ofstedAuth = "ofsted"
  private val composite = "composite"

  implicit val format: Format[AuthModule] = ADTFormat.formatEnumeration(
    hmrc         -> Hmrc,
    email        -> Email,
    hmrcAny      -> HmrcAny,
    hmrcVerified -> HmrcVerified,
    anonymous    -> AnonymousAccess,
    awsAlb       -> AWSALBAccess,
    ofstedAuth   -> OfstedModule,
    composite    -> Composite
  )

  def asString(o: AuthModule): String = o match {
    case Hmrc            => hmrc
    case Email           => email
    case HmrcAny         => hmrcAny
    case HmrcVerified    => hmrcVerified
    case AnonymousAccess => anonymous
    case AWSALBAccess    => awsAlb
    case OfstedModule    => ofstedAuth
    case Composite       => composite
  }
}

sealed trait AuthConfig extends Product with Serializable
case object Anonymous extends AuthConfig
case object AWSALBAuth extends AuthConfig
case class EmailAuthConfig(
  service: EmailVerifierService,
  emailUseInfo: Option[LocalisedString],
  emailCodeHelp: Option[LocalisedString],
  emailConfirmation: Option[LocalisedString]
) extends AuthConfig
case object HmrcAny extends AuthConfig
case class HmrcVerified(
  ivFailure: LocalisedString,
  agentAccess: AgentAccess,
  minimumCL: String,
  allowOrganisations: Boolean,
  allowSAIndividuals: Boolean
) extends AuthConfig
case object HmrcSimpleModule extends AuthConfig
case class HmrcEnrolmentModule(enrolmentAuth: EnrolmentAuth) extends AuthConfig
case class HmrcAgentModule(agentAccess: AgentAccess) extends AuthConfig
case class HmrcAgentWithEnrolmentModule(agentAccess: AgentAccess, enrolmentAuth: EnrolmentAuth) extends AuthConfig
case object OfstedUser extends AuthConfig
case class Composite(configs: NonEmptyList[AuthConfig]) extends AuthConfig

object HasEnrolmentSection {
  def unapply(ac: AuthConfig): Option[(ServiceId, EnrolmentSection, EnrolmentAction)] = ac match {
    case HmrcEnrolmentModule(EnrolmentAuth(serviceId, DoCheck(_, RequireEnrolment(es, enrolmentAction), _), _)) =>
      Some((serviceId, es, enrolmentAction))
    case HmrcAgentWithEnrolmentModule(
          _,
          EnrolmentAuth(serviceId, DoCheck(_, RequireEnrolment(es, enrolmentAction), _), _)
        ) =>
      Some((serviceId, es, enrolmentAction))
    case _ => None
  }
}

object AuthConfig {

  private def toEnrolmentPostCheck(maybeRegimeId: Option[RegimeId]): EnrolmentPostCheck =
    maybeRegimeId.fold(NoCheck: EnrolmentPostCheck)(RegimeIdCheck.apply)

  def enrolmentActionMatch(enrolmentAction: Option[EnrolmentAction]): EnrolmentAction =
    enrolmentAction.getOrElse(NoAction)

  private def toEnrolmentAuth(
    serviceId: ServiceId,
    maybeRegimeId: Option[RegimeId],
    maybeEnrolmentAction: Option[EnrolmentAction],
    maybeEnrolmentCheck: Option[EnrolmentCheckVerb],
    maybeEnrolmentSection: Option[EnrolmentSection],
    enrolmentOutcomes: EnrolmentOutcomes
  ): EnrolmentAuth =
    (maybeEnrolmentCheck, maybeEnrolmentSection) match {
      case (Some(AlwaysVerb), Some(enrolmentSection)) =>
        EnrolmentAuth(
          serviceId,
          DoCheck(
            Always,
            RequireEnrolment(enrolmentSection, enrolmentActionMatch(maybeEnrolmentAction)),
            toEnrolmentPostCheck(maybeRegimeId)
          ),
          enrolmentOutcomes
        )
      case (Some(ForNonAgentsVerb), Some(enrolmentSection)) =>
        EnrolmentAuth(
          serviceId,
          DoCheck(
            ForNonAgents,
            RequireEnrolment(enrolmentSection, enrolmentActionMatch(maybeEnrolmentAction)),
            toEnrolmentPostCheck(maybeRegimeId)
          ),
          enrolmentOutcomes
        )
      case (Some(AlwaysVerb), None) =>
        EnrolmentAuth(
          serviceId,
          DoCheck(Always, RejectAccess, toEnrolmentPostCheck(maybeRegimeId)),
          enrolmentOutcomes
        )
      case (Some(ForNonAgentsVerb), None) =>
        EnrolmentAuth(
          serviceId,
          DoCheck(ForNonAgents, RejectAccess, toEnrolmentPostCheck(maybeRegimeId)),
          enrolmentOutcomes
        )
      case (Some(NeverVerb) | None, _) => EnrolmentAuth(serviceId, Never, enrolmentOutcomes)
    }

  private val authModuleProperties = Map(
    "hmrc" -> List(
      "authModule",
      "serviceId",
      "agentAccess",
      "enrolmentOutcomes",
      "enrolmentCheck",
      "enrolmentSection",
      "regimeId",
      "legacyFcEnrolmentVerifier"
    ),
    "hmrcVerified" -> List(
      "authModule",
      "ivFailure",
      "agentAccess",
      "minimumCL",
      "allowOrganisations",
      "allowSAIndividuals"
    ),
    "email" -> List(
      "authModule",
      "emailCodeTemplate",
      "emailService",
      "emailUseInfo",
      "emailCodeHelp",
      "emailConfirmation"
    ),
    "composite" -> List("authModule", "configs"),
    "hmrcAny"   -> List("authModule"),
    "anonymous" -> List("authModule")
  )

  private val otherProperties = Map(
    "emailCodeTemplate" -> List(
      "en",
      "cy"
    )
  )

  def getUnknownAuthConfigProperties(key: String, json: JsValue): List[String] = {
    val jsonKeys = json.as[JsObject].keys.toList
    jsonKeys.diff(authModuleProperties.getOrElse(key, List.empty))
  }

  def getUnknownProperties(key: String, json: JsValue): List[String] = {
    val childKeys: List[String] = (json \ key)
      .asOpt[JsObject]
      .map(_.keys.toList)
      .getOrElse(List.empty)
    childKeys.diff(otherProperties.getOrElse(key, List.empty))
  }

  implicit val format: OFormat[AuthConfig] = {
    val rawTemplateReads = Reads[AuthConfig] { json =>
      (json \ "authModule").asOpt[String] match {
        case None =>
          JsError("Error at <#/authConfig>: authConfig requires property(s) [authModule] to be present.")
        case Some(module) if !authModuleProperties.contains(module) =>
          JsError(s"Error at <#/authConfig>: authModule: has invalid value '$module'")
        case Some("hmrc") =>
          for {
            maybeRegimeId         <- (json \ "regimeId").validateOpt[RegimeId]
            maybeServiceId        <- (json \ "serviceId").validateOpt[ServiceId]
            maybeEnrolmentSection <- (json \ "enrolmentSection").validateOpt[EnrolmentSection]
            maybeAgentAccess      <- (json \ "agentAccess").validateOpt[AgentAccess]
            maybeEnrolmentCheck   <- (json \ "enrolmentCheck").validateOpt[EnrolmentCheckVerb]
            maybeLegacyFcEnrolmentVerifier <-
              (json \ "legacyFcEnrolmentVerifier").validateOpt[LegacyFcEnrolmentVerifier]
            maybeEnrolmentOutcomes <- (json \ "enrolmentOutcomes").validateOpt[EnrolmentOutcomes]
            unknownProperties = getUnknownAuthConfigProperties("hmrc", json)

            authConfig <-
              (maybeServiceId, unknownProperties) match {
                case (_, unknownProperties) if unknownProperties.nonEmpty =>
                  JsError(
                    s"Error at <#/authConfig>: authModule: 'hmrc' has invalid properties: [${unknownProperties.mkString(", ")}]."
                  )
                case (None, _) =>
                  val enteredProp = Map(
                    "RegimeId"                  -> maybeRegimeId,
                    "LegacyFcEnrolmentVerifier" -> maybeLegacyFcEnrolmentVerifier,
                    "EnrolmentCheck"            -> maybeEnrolmentCheck,
                    "EnrolmentSection"          -> maybeEnrolmentSection,
                    "EnrolmentOutcomes"         -> maybeEnrolmentOutcomes
                  ).filter(_._2.isDefined).keys
                  if (enteredProp.nonEmpty) {
                    JsError(
                      s"Error at <#/authConfig>: authModule: 'hmrc' has property(s) [${enteredProp.mkString(", ")}] which require property [serviceId] to be present."
                    )
                  } else
                    maybeAgentAccess.fold(JsSuccess(HmrcSimpleModule: AuthConfig))(agentAccess =>
                      JsSuccess(HmrcAgentModule(agentAccess))
                    )
                case (Some(serviceId), _) =>
                  maybeEnrolmentOutcomes match {
                    case Some(enrolmentOutcomes) =>
                      val enrolmentAuth =
                        toEnrolmentAuth(
                          serviceId,
                          maybeRegimeId,
                          maybeLegacyFcEnrolmentVerifier,
                          maybeEnrolmentCheck,
                          maybeEnrolmentSection,
                          enrolmentOutcomes
                        )

                      JsSuccess(
                        maybeAgentAccess.fold(HmrcEnrolmentModule(enrolmentAuth): AuthConfig)(
                          HmrcAgentWithEnrolmentModule(_, enrolmentAuth)
                        )
                      )
                    case None =>
                      JsError(
                        "Error at <#/authConfig>: authModule: 'hmrc' has property(s) [serviceId] which require property [enrolmentOutcomes] to be present."
                      )
                  }
              }
          } yield authConfig
        case Some("hmrcVerified") =>
          for {
            maybeAgentAccess        <- (json \ "agentAccess").validateOpt[AgentAccess]
            maybeIvFailure          <- (json \ "ivFailure").validateOpt[LocalisedString]
            maybeMinimumCL          <- (json \ "minimumCL").validateOpt[String]
            maybeAllowOrganisations <- (json \ "allowOrganisations").validateOpt[Boolean]
            maybeAllowSAIndividuals <- (json \ "allowSAIndividuals").validateOpt[Boolean]
            unknownProperties = getUnknownAuthConfigProperties("hmrcVerified", json)

            authConfig <-
              (
                unknownProperties,
                maybeIvFailure,
                maybeAgentAccess,
                maybeMinimumCL,
                maybeAllowOrganisations,
                maybeAllowSAIndividuals
              ) match {
                case (unknownProperties, _, _, _, _, _) if unknownProperties.nonEmpty =>
                  JsError(
                    s"Error at <#/authConfig>: authModule: 'hmrcVerified' has invalid properties: [${unknownProperties.mkString(", ")}]."
                  )
                case (
                      _,
                      Some(ivFailure),
                      Some(maybeAgentAccess),
                      Some(maybeMinimumCL),
                      Some(allowOrganisations),
                      Some(allowSAIndividuals)
                    ) =>
                  JsSuccess(
                    HmrcVerified(
                      ivFailure,
                      maybeAgentAccess,
                      maybeMinimumCL,
                      allowOrganisations,
                      allowSAIndividuals
                    )
                  )
                case (
                      _,
                      otherIvFailure,
                      otherAgentAccess,
                      otherMinimumCL,
                      otherAllowOrganisations,
                      otherAllowSAIndividuals
                    ) =>
                  val result = Map(
                    "ivFailure"          -> otherIvFailure,
                    "agentAccess"        -> otherAgentAccess,
                    "minimumCL"          -> otherMinimumCL,
                    "allowOrganisations" -> otherAllowOrganisations,
                    "allowSAIndividuals" -> otherAllowSAIndividuals
                  ).filterNot(_._2.isDefined).keys
                  JsError(
                    s"Error at <#/authConfig>: authModule: 'hmrcVerified' requires property(s) [${result.mkString(", ")}] to be present."
                  )
              }
          } yield authConfig
        case Some("email") =>
          for {
            maybeEmailCodeTemplate <- (json \ "emailCodeTemplate").validateOpt[LocalisedEmailTemplateId]
            maybeEmailUseInfo      <- (json \ "emailUseInfo").validateOpt[LocalisedString]
            maybeEmailCodeHelp     <- (json \ "emailCodeHelp").validateOpt[LocalisedString]
            maybeEmailConfirmation <- (json \ "emailConfirmation").validateOpt[LocalisedString]
            maybeEmailService      <- (json \ "emailService").validateOpt[String]
            unknownProperties = getUnknownAuthConfigProperties("email", json)
            unknownEmailCodeTemplateProperties = getUnknownProperties("emailCodeTemplate", json)

            authConfig <-
              (maybeEmailCodeTemplate, unknownProperties, unknownEmailCodeTemplateProperties) match {
                case (_, unknownProperties, _) if unknownProperties.nonEmpty =>
                  JsError(
                    s"Error at <#/authConfig>: authModule: 'email' has invalid property(s) [${unknownProperties.mkString(", ")}]."
                  )
                case (_, _, unknownEmailCodeTemplateProperties) if unknownEmailCodeTemplateProperties.nonEmpty =>
                  JsError(
                    s"Error at <#/authConfig/emailCodeTemplate>: emailCodeTemplate has invalid key(s) [${unknownEmailCodeTemplateProperties
                      .mkString(", ")}]."
                  )
                case (Some(localisedEmailTemplateId), _, _) =>
                  maybeEmailService match {
                    case Some("dc") | None =>
                      JsSuccess(
                        EmailAuthConfig(
                          localisedEmailTemplateId.toDigitalContact,
                          maybeEmailUseInfo,
                          maybeEmailCodeHelp,
                          maybeEmailConfirmation
                        )
                      )
                    case Some("notify") =>
                      JsSuccess(
                        EmailAuthConfig(
                          localisedEmailTemplateId.toNotify,
                          maybeEmailUseInfo,
                          maybeEmailCodeHelp,
                          maybeEmailConfirmation
                        )
                      )
                    case Some(other) =>
                      JsError(
                        s"Error at <#/authConfig/emailService>: Property emailService: [$other] is Invalid. Accepted value(s) [dc, notify]."
                      )
                  }
                case (None, _, _) =>
                  JsError(
                    "Error at <#/authConfig>: authModule: 'email' requires property(s) [emailCodeTemplate] to be present."
                  )
              }
          } yield authConfig
        case Some("composite") =>
          for {
            maybeCompositeConfigs <- (json \ "configs").validateOpt[NonEmptyList[AuthConfig]]
            unknownProperties = getUnknownAuthConfigProperties("composite", json)

            authConfig <-
              (maybeCompositeConfigs, unknownProperties) match {
                case (_, unknownProperties) if unknownProperties.nonEmpty =>
                  JsError(
                    s"Error at <#/authConfig>: authModule: 'composite' has invalid properties(s) [${unknownProperties.mkString(", ")}]."
                  )
                case (Some(configs), _) =>
                  val onlyAllowedConfigs = configs.toList.forall {
                    case HmrcSimpleModule | EmailAuthConfig(_, _, _, _) => true
                    case _                                              => false
                  }
                  if (onlyAllowedConfigs)
                    JsSuccess(Composite(configs))
                  else
                    JsError("Error at <#/authConfig>: authModule: 'composite' only allows 'hmrc' and 'email' auths.")

                case (None, _) =>
                  JsError("Error at <#/authConfig>: authModule: 'composite' requires property [configs] to be present.")
              }
          } yield authConfig
        case Some("anonymous") =>
          getUnknownAuthConfigProperties("anonymous", json) match {
            case unknownProperties if unknownProperties.nonEmpty =>
              JsError(
                s"Error at <#/authConfig>: authModule: 'anonymous' has invalid properties(s) [${unknownProperties.mkString(", ")}]."
              )
            case _ =>
              JsSuccess(Anonymous)
          }
        case Some("hmrcAny") =>
          getUnknownAuthConfigProperties("hmrcAny", json) match {
            case unknownProperties if unknownProperties.nonEmpty =>
              JsError(
                s"Error at <#/authConfig>: authModule: 'hmrcAny' has invalid properties(s) [${unknownProperties.mkString(", ")}]."
              )
            case _ =>
              JsSuccess(HmrcAny)
          }
        case _ =>
          JsError(
            s"Error at <#/authConfig/authModule>: Property authModule has invalid value. Accepted value(s) [${authModuleProperties.keys
              .mkString(", ")}]."
          )

      }
    }

    OFormatWithTemplateReadFallback(rawTemplateReads)
  }
}

case class ServiceId(value: String) extends AnyVal
object ServiceId {
  implicit val format: OFormat[ServiceId] = ValueClassFormat.oformat("value", ServiceId.apply, _.value)
}

sealed trait EnrolmentAction
case class LegacyFcEnrolmentVerifier(value: String) extends EnrolmentAction
case object NoAction extends EnrolmentAction

object EnrolmentAction {
  implicit val format: Format[EnrolmentAction] = derived.oformat()
}

object LegacyFcEnrolmentVerifier {
  implicit val format: Format[LegacyFcEnrolmentVerifier] =
    ValueClassFormat.oformat("value", LegacyFcEnrolmentVerifier.apply, _.value)

}
case class RegimeId(value: String) extends AnyVal
object RegimeId {
  implicit val format: Format[RegimeId] = ValueClassFormat.oformat("regimeId", RegimeId.apply, _.value)
}

sealed trait AgentAccess
case object RequireMTDAgentEnrolment extends AgentAccess
case object DenyAnyAgentAffinityUser extends AgentAccess
case object AllowAnyAgentAffinityUser extends AgentAccess

object AgentAccess {
  private val requireMTDAgentEnrolment = "requireMTDAgentEnrolment"
  private val denyAnyAgentAffinityUser = "denyAnyAgentAffinityUser"
  private val allowAnyAgentAffinityUser = "allowAnyAgentAffinityUser"

  implicit val format: Format[AgentAccess] = ADTFormat.formatEnumerationWithDefault(
    RequireMTDAgentEnrolment,
    Seq(RequireMTDAgentEnrolment, DenyAnyAgentAffinityUser, AllowAnyAgentAffinityUser).map(t => (asString(t) -> t)): _*
  )

  def asString(access: AgentAccess): String = access match {
    case RequireMTDAgentEnrolment  => requireMTDAgentEnrolment
    case DenyAnyAgentAffinityUser  => denyAnyAgentAffinityUser
    case AllowAnyAgentAffinityUser => allowAnyAgentAffinityUser
  }
}
