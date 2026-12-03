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
import munit.FunSuite
import org.scalacheck.{ Prop, Test }
import play.api.libs.json.{ JsError, JsResult, JsSuccess, Json, JsonValidationError, Reads }
import uk.gov.hmrc.gform.Helpers._
import uk.gov.hmrc.gform.sharedmodel.EmailVerifierService.{ DigitalContact, Notify }
import uk.gov.hmrc.gform.sharedmodel.email.EmailTemplateId
import uk.gov.hmrc.gform.sharedmodel.formtemplate.generators.AuthConfigGen
import uk.gov.hmrc.gform.sharedmodel.notifier.NotifierTemplateId

class AuthConfigSuite extends FunSuite {

  val enrolmentOutcome = EnrolmentOutcome(toSmartString("title"), toSmartString("content"))
  val enrolmentOutcomes =
    EnrolmentOutcomes(enrolmentOutcome, enrolmentOutcome, enrolmentOutcome, enrolmentOutcome, enrolmentOutcome)

  private case class AuthConfigError(input: JsResult[AuthConfig], expectedResult: JsonValidationError)

  test("Default Read and Write should round trip derived JSON") {
    val property = Prop.forAll(AuthConfigGen.authConfigGen) { config =>
      Json.fromJson[AuthConfig](Json.toJson(config)).asEither == Right(config)
    }
    val result = Test.check(Test.Parameters.default, property)
    this.assert(result.passed, result.toString)
  }

  test("parse simplest HMRC auth") {
    val authConfigValue = toAuthConfig(s"""|{
     |  "authModule": "hmrc"
    |}""")
    assertEquals(authConfigValue, JsSuccess[AuthConfig](HmrcSimpleModule))
  }

  test("parse HMRC auth with agentAccess") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "hmrc",
                                           |  "agentAccess": "allowAnyAgentAffinityUser"
                                           |}""")
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        HmrcAgentModule(AllowAnyAgentAffinityUser)
      )
    )
  }

  test("parse HMRC auth with serviceId") {
    val authConfigValue = toAuthConfig("""
                                         |{
                                         |  "authModule": "hmrc",
                                         |  "agentAccess": "allowAnyAgentAffinityUser",
                                         |  "enrolmentCheck": "always",
                                         |  "serviceId": "Z",
                                         |  "enrolmentOutcomes": {
                                         |    "notMatchedPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "alreadyLinkedPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "technicalFailurePage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "successPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "insufficientCredentialsPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    }
                                         |  }
                                         |}""")
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        HmrcAgentWithEnrolmentModule(
          AllowAnyAgentAffinityUser,
          EnrolmentAuth(
            ServiceId("Z"),
            DoCheck(Always, RejectAccess, NoCheck),
            enrolmentOutcomes
          )
        )
      )
    )
  }

  test("parse HMRC auth with regimeId") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "hmrc",
                                           |  "agentAccess": "allowAnyAgentAffinityUser",
                                           |  "enrolmentCheck": "always",
                                           |  "serviceId": "Z",
                                           |  "regimeId": "IP",
                                           |  "enrolmentOutcomes": {
                                           |    "notMatchedPage": {
                                           |      "title": "title",
                                           |      "content": "content"
                                           |    },
                                           |    "alreadyLinkedPage": {
                                           |      "title": "title",
                                           |      "content": "content"
                                           |    },
                                           |    "technicalFailurePage": {
                                           |      "title": "title",
                                           |      "content": "content"
                                           |    },
                                           |    "successPage": {
                                           |      "title": "title",
                                           |      "content": "content"
                                           |    },
                                           |    "insufficientCredentialsPage": {
                                           |      "title": "title",
                                           |      "content": "content"
                                           |    }
                                           |  }
                                           |}""")
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        HmrcAgentWithEnrolmentModule(
          AllowAnyAgentAffinityUser,
          EnrolmentAuth(ServiceId("Z"), DoCheck(Always, RejectAccess, RegimeIdCheck(RegimeId("IP"))), enrolmentOutcomes)
        )
      )
    )
  }

  test("parse HMRC auth with enrolmentSection") {
    val authConfigValue = toAuthConfig("""
                                         |{
                                         |  "authModule": "hmrc",
                                         |  "agentAccess": "allowAnyAgentAffinityUser",
                                         |  "enrolmentCheck": "always",
                                         |  "serviceId": "Z",
                                         |  "enrolmentSection": {
                                         |     "title": "t",
                                         |     "fields":[],
                                         |     "identifiers": [
                                         |        {
                                         |          "key": "EtmpRegistrationNumber",
                                         |          "value": "${eeittReferenceNumber}"
                                         |        }
                                         |     ],
                                         |     "verifiers": []
                                         |   },
                                         |  "enrolmentOutcomes": {
                                         |    "notMatchedPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "alreadyLinkedPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "technicalFailurePage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "successPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "insufficientCredentialsPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    }
                                         |  }
                                         |}""")
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        HmrcAgentWithEnrolmentModule(
          AllowAnyAgentAffinityUser,
          EnrolmentAuth(
            ServiceId("Z"),
            DoCheck(
              Always,
              RequireEnrolment(
                EnrolmentSection(
                  toSmartString("t"),
                  None,
                  None,
                  List.empty,
                  NonEmptyList.of(
                    IdentifierRecipe("EtmpRegistrationNumber", FormCtx(FormComponentId("eeittReferenceNumber")))
                  ),
                  List.empty,
                  None
                ),
                NoAction
              ),
              NoCheck
            ),
            enrolmentOutcomes
          )
        )
      )
    )
  }

  test("parse HMRC auth with everything") {
    val authConfigValue = toAuthConfig("""
                                         |{
                                         |  "authModule": "hmrc",
                                         |  "agentAccess": "allowAnyAgentAffinityUser",
                                         |  "serviceId": "Z",
                                         |  "enrolmentCheck": "always",
                                         |  "regimeId": "IP",
                                         |  "legacyFcEnrolmentVerifier": "NonUKCountryCode",
                                         |  "enrolmentSection": {
                                         |     "title": "t",
                                         |     "fields":[],
                                         |     "identifiers": [
                                         |        {
                                         |          "key": "EtmpRegistrationNumber",
                                         |          "value": "${eeittReferenceNumber}"
                                         |        }
                                         |     ],
                                         |     "verifiers": [],
                                         |     "continueLabel": "Save"
                                         |   },
                                         |  "enrolmentOutcomes": {
                                         |    "notMatchedPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "alreadyLinkedPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "technicalFailurePage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "successPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    },
                                         |    "insufficientCredentialsPage": {
                                         |      "title": "title",
                                         |      "content": "content"
                                         |    }
                                         |  }
                                         |}""")
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        HmrcAgentWithEnrolmentModule(
          AllowAnyAgentAffinityUser,
          EnrolmentAuth(
            ServiceId("Z"),
            DoCheck(
              Always,
              RequireEnrolment(
                EnrolmentSection(
                  toSmartString("t"),
                  None,
                  None,
                  List.empty,
                  NonEmptyList.of(
                    IdentifierRecipe("EtmpRegistrationNumber", FormCtx(FormComponentId("eeittReferenceNumber")))
                  ),
                  List.empty,
                  Some(toSmartString("Save"))
                ),
                LegacyFcEnrolmentVerifier("NonUKCountryCode")
              ),
              RegimeIdCheck(RegimeId("IP"))
            ),
            enrolmentOutcomes
          )
        )
      )
    )
  }

  test("return error with hmrc auth with invalid AuthConfig data") {

    val authConfigs = List(
      AuthConfigError(
        toAuthConfig(s"""{}"""),
        JsonValidationError("Error at <#/authConfig>: authConfig requires property(s) [authModule] to be present.")
      ),
      AuthConfigError(
        toAuthConfig(s"""|{
                         |  "authModule": "unknown"
                         |}"""),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: has invalid value 'unknown'"
        )
      ),
      AuthConfigError(
        toAuthConfig(s"""|{
                         |  "authModule": "hmrc",
                         |  "agentAccess": "allowAnyAgentAffinityUser",
                         |  "emailService": "emailService-text",
                         |  "emailService2": "emailService-text"
                         |}"""),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'hmrc' has invalid properties: [emailService, emailService2]."
        )
      ),
      AuthConfigError(
        toAuthConfig(
          s"""{ "authModule": "hmrc", "minimumCL": "200", "allowOrganisations": true, "allowSAIndividuals": true }"""
        ),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'hmrc' has invalid properties: [minimumCL, allowOrganisations, allowSAIndividuals]."
        )
      ),
      AuthConfigError(
        toAuthConfig(s"""{ "authModule": "hmrc", "serviceId": "service" }"""),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'hmrc' has property(s) [serviceId] which require property [enrolmentOutcomes] to be present."
        )
      ),
      AuthConfigError(
        toAuthConfig(s"""{ "authModule": "hmrc", "regimeId": "regimeId", "legacyFcEnrolmentVerifier": "1234" }"""),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'hmrc' has property(s) [RegimeId, LegacyFcEnrolmentVerifier] which require property [serviceId] to be present."
        )
      ),
      AuthConfigError(
        toAuthConfig(s"""|{
                         |  "authModule": "hmrcVerified",
                         |  "agentAccess": "allowAnyAgentAffinityUser",
                         |  "emailService": "emailService-text",
                         |  "regimeId": "regimeId-text"
                         |}"""),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'hmrcVerified' has invalid properties: [emailService, regimeId]."
        )
      ),
      AuthConfigError(
        toAuthConfig(s"""{ "authModule": "email" }"""),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'email' requires property(s) [emailCodeTemplate] to be present."
        )
      ),
      AuthConfigError(
        toAuthConfig(
          s"""{ "authModule": "email", "emailCodeTemplate": "template", "emailService": "wrong-email-service" }"""
        ),
        JsonValidationError(
          "Error at <#/authConfig/emailService>: Property emailService: [wrong-email-service] is Invalid. Accepted value(s) [dc, notify]."
        )
      ),
      AuthConfigError(
        toAuthConfig(
          s"""{ "authModule": "email", "emailCodeTemplate": { "wrong-key": "wrong value", "en": "english", "cy": "welsh" }}"""
        ),
        JsonValidationError(
          "Error at <#/authConfig/emailCodeTemplate>: emailCodeTemplate has invalid key(s) [wrong-key]."
        )
      ),
      AuthConfigError(
        toAuthConfig(
          s"""{ "authModule": "composite", "minimumCL": "200" }"""
        ),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'composite' has invalid properties(s) [minimumCL]."
        )
      ),
      AuthConfigError(
        toAuthConfig(
          s"""{ "authModule": "composite", "configs": [{"authModule": "hmrc"}, {"authModule": "email", "minimumCL": "200"}] }"""
        ),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'email' has invalid property(s) [minimumCL]."
        )
      ),
      AuthConfigError(
        toAuthConfig(
          s"""{ "authModule": "composite", "configs": [{"authModule": "anonymous"}, {"authModule": "email", "emailCodeTemplate": "200"}] }"""
        ),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'composite' only allows 'hmrc' and 'email' auths."
        )
      ),
      AuthConfigError(
        toAuthConfig(
          s"""{ "authModule": "anonymous", "emailCodeTemplate": "200" }"""
        ),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'anonymous' has invalid properties(s) [emailCodeTemplate]."
        )
      ),
      AuthConfigError(
        toAuthConfig(
          s"""{ "authModule": "hmrcAny", "emailCodeTemplate": "200" }"""
        ),
        JsonValidationError(
          "Error at <#/authConfig>: authModule: 'hmrcAny' has invalid properties(s) [emailCodeTemplate]."
        )
      )
    )
    authConfigs.foreach(authConfig =>
      assertAuthError(
        authConfig.input,
        authConfig.expectedResult
      )
    )
  }

  test("parse email auth with no 'emailService'") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": "someTemplate"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(DigitalContact(EmailTemplateId("someTemplate"), None), None, None, None)
      )
    )
  }

  test("parse email auth with no 'emailService' having localised emailCodeTemplate") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": {
                                           |      "en": "someTemplate-en",
                                           |      "cy": "someTemplate-cy"
                                           |    }
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(
          DigitalContact(EmailTemplateId("someTemplate-en"), Some(EmailTemplateId("someTemplate-cy"))),
          None,
          None,
          None
        )
      )
    )
  }

  test("parse email auth with no 'emailService' but having optional EmailAuthConfig details") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": "someTemplate",
                                           |  "emailUseInfo": "useInfo",
                                           |  "emailCodeHelp": "codeHelp",
                                           |  "emailConfirmation": "confirmation"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(
          DigitalContact(EmailTemplateId("someTemplate"), None),
          Some(toLocalisedString("useInfo")),
          Some(toLocalisedString("codeHelp")),
          Some(toLocalisedString("confirmation"))
        )
      )
    )
  }

  test("parse email auth with 'emailService' (dc)") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": "someTemplate",
                                           |  "emailService": "dc"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(DigitalContact(EmailTemplateId("someTemplate"), None), None, None, None)
      )
    )
  }

  test("parse email auth with 'emailService' (dc) having optional EmailAuthConfig details") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": "someTemplate",
                                           |  "emailService": "dc",
                                           |  "emailUseInfo": "useInfo",
                                           |  "emailCodeHelp": "codeHelp",
                                           |  "emailConfirmation": "confirmation"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(
          DigitalContact(EmailTemplateId("someTemplate"), None),
          Some(toLocalisedString("useInfo")),
          Some(toLocalisedString("codeHelp")),
          Some(toLocalisedString("confirmation"))
        )
      )
    )
  }

  test("parse email auth with 'emailService' (dc) having localised emailCodeTemplate") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": {
                                           |      "en": "someTemplate-En",
                                           |      "cy": "someTemplate-Cy"
                                           |    },
                                           |  "emailService": "dc"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(
          DigitalContact(EmailTemplateId("someTemplate-En"), Some(EmailTemplateId("someTemplate-Cy"))),
          None,
          None,
          None
        )
      )
    )
  }

  test(
    "parse email auth with 'emailService' (dc) having localised emailCodeTemplate with only english template version"
  ) {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": {
                                           |      "en": "someTemplate-En"
                                           |    },
                                           |  "emailService": "dc"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(DigitalContact(EmailTemplateId("someTemplate-En"), None), None, None, None)
      )
    )
  }

  test(
    "parse email auth with 'emailService' (dc) having localised emailCodeTemplate with only welsh template version"
  ) {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": {
                                           |      "cy": "someTemplate-Cy"
                                           |    },
                                           |  "emailService": "dc"
                                           |}""".stripMargin)
    assertAuthError(
      authConfigValue,
      JsonValidationError("Invalid email template id definition. Missing 'en' field with english template id")
    )
  }

  test("return error with 'emailService' (dc) having emailCodeTemplate of wrong type (not string or object)") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": true,
                                           |  "emailService": "dc"
                                           |}""".stripMargin)
    assertAuthError(
      authConfigValue,
      JsonValidationError("Invalid email template id definition. Expected json String or json Object, but got: true")
    )
  }

  test("parse email auth with 'emailService' (notify)") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": "someTemplate",
                                           |  "emailService": "notify"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(Notify(NotifierTemplateId("someTemplate"), None), None, None, None)
      )
    )
  }

  test("parse email auth with 'emailService' (notify) having optional EmailAuthConfig details") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": "someTemplate",
                                           |  "emailService": "notify",
                                           |  "emailUseInfo": "useInfo",
                                           |  "emailCodeHelp": "codeHelp",
                                           |  "emailConfirmation": "confirmation"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(
          Notify(NotifierTemplateId("someTemplate"), None),
          Some(toLocalisedString("useInfo")),
          Some(toLocalisedString("codeHelp")),
          Some(toLocalisedString("confirmation"))
        )
      )
    )
  }

  test("parse email auth with 'emailService' (notify) having localised emailCodeTemplate") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": {
                                           |    "en": "someTemplate",
                                           |    "cy": "someTemplateCy"
                                           |  },
                                           |  "emailService": "notify"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(
          Notify(NotifierTemplateId("someTemplate"), Some(NotifierTemplateId("someTemplateCy"))),
          None,
          None,
          None
        )
      )
    )
  }

  test(
    "parse email auth with 'emailService' (notify) having localised emailCodeTemplate with only english template version"
  ) {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": {
                                           |    "en": "someTemplate"
                                           |  },
                                           |  "emailService": "notify"
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        EmailAuthConfig(
          Notify(NotifierTemplateId("someTemplate"), None),
          None,
          None,
          None
        )
      )
    )
  }

  test(
    "return error with 'emailService' (notify) having localised emailCodeTemplate with missing english template version"
  ) {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": {
                                           |    "cy": "someTemplateCy"
                                           |  },
                                           |  "emailService": "notify"
                                           |}""".stripMargin)

    assertAuthError(
      authConfigValue,
      JsonValidationError("Invalid email template id definition. Missing 'en' field with english template id")
    )
  }

  test("return error with 'emailService' (notify) having emailCodeTemplate of wrong type (not string or object)") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": true,
                                           |  "emailService": "notify"
                                           |}""".stripMargin)

    assertAuthError(
      authConfigValue,
      JsonValidationError("Invalid email template id definition. Expected json String or json Object, but got: true")
    )
  }

  test("return error for email auth with wrong-email-service 'emailService'") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email",
                                           |  "emailCodeTemplate": "someTemplate",
                                           |  "emailService": "wrong-email-service"
                                           |}""".stripMargin)
    assertAuthError(
      authConfigValue,
      JsonValidationError(
        "Error at <#/authConfig/emailService>: Property emailService: [wrong-email-service] is Invalid. Accepted value(s) [dc, notify]."
      )
    )
  }

  test("return error for email auth when 'emailCodeTemplate' missing") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "email"
                                           |}""".stripMargin)
    assertAuthError(
      authConfigValue,
      JsonValidationError(
        "Error at <#/authConfig>: authModule: 'email' requires property(s) [emailCodeTemplate] to be present."
      )
    )
  }

  test("parse composite auth with `hmrc` and `email` auths") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "composite",
                                           |  "configs": [
                                           |    {
                                           |      "authModule": "hmrc"
                                           |    },
                                           |    {
                                           |      "authModule": "email",
                                           |      "emailCodeTemplate": {
                                           |        "en": "someTemplate-En",
                                           |        "cy": "someTemplate-Cy"
                                           |      }
                                           |    }
                                           |  ]
                                           |}""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        Composite(
          NonEmptyList.of(
            HmrcSimpleModule,
            EmailAuthConfig(
              DigitalContact(EmailTemplateId("someTemplate-En"), Some(EmailTemplateId("someTemplate-Cy"))),
              None,
              None,
              None
            )
          )
        )
      )
    )
  }

  test("return error for composite auth without `configs`") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "composite"
                                           |}""".stripMargin)
    assertAuthError(
      authConfigValue,
      JsonValidationError("Error at <#/authConfig>: authModule: 'composite' requires property [configs] to be present.")
    )
  }

  test("return error for composite auth having auths other than hmrc and email auths`") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |  "authModule": "composite",
                                           |  "configs": [
                                           |    {
                                           |      "authModule": "hmrc"
                                           |    },
                                           |    {
                                           |      "authModule": "email",
                                           |      "emailCodeTemplate": {
                                           |        "en": "someTemplate-En",
                                           |        "cy": "someTemplate-Cy"
                                           |      }
                                           |    },
                                           |    {
                                           |      "authModule": "hmrcAny"
                                           |    }
                                           |  ]
                                           |}""".stripMargin)
    assertAuthError(
      authConfigValue,
      JsonValidationError("Error at <#/authConfig>: authModule: 'composite' only allows 'hmrc' and 'email' auths.")
    )
  }

  test("return error for hmrcVerified auth without allowOrganisations defined") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |    "authModule": "hmrcVerified",
                                           |    "ivFailure": "#You are unable to use this service because we have not been able to confirm your identity",
                                           |    "agentAccess": "denyAnyAgentAffinityUser",
                                           |    "minimumCL": "200",
                                           |    "allowSAIndividuals": false
                                           |  }""".stripMargin)
    assertAuthError(
      authConfigValue,
      JsonValidationError(
        "Error at <#/authConfig>: authModule: 'hmrcVerified' requires property(s) [allowOrganisations] to be present."
      )
    )
  }

  test("return error for hmrcVerified auth without allowSAIndividuals defined") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |    "authModule": "hmrcVerified",
                                           |    "ivFailure": "#You are unable to use this service because we have not been able to confirm your identity",
                                           |    "agentAccess": "denyAnyAgentAffinityUser",
                                           |    "minimumCL": "200",
                                           |    "allowOrganisations": false
                                           |  }""".stripMargin)
    assertAuthError(
      authConfigValue,
      JsonValidationError(
        "Error at <#/authConfig>: authModule: 'hmrcVerified' requires property(s) [allowSAIndividuals] to be present."
      )
    )
  }

  test("parse hmrcVerified auth with everything") {
    val authConfigValue = toAuthConfig(s"""|{
                                           |    "authModule": "hmrcVerified",
                                           |    "ivFailure": "#You are unable to use this service because we have not been able to confirm your identity",
                                           |    "agentAccess": "denyAnyAgentAffinityUser",
                                           |    "minimumCL": "200",
                                           |    "allowOrganisations": false,
                                           |    "allowSAIndividuals": true
                                           |  }""".stripMargin)
    assertEquals(
      authConfigValue,
      JsSuccess[AuthConfig](
        HmrcVerified(
          toLocalisedString(
            "#You are unable to use this service because we have not been able to confirm your identity"
          ),
          DenyAnyAgentAffinityUser,
          "200",
          allowOrganisations = false,
          allowSAIndividuals = true
        )
      )
    )
  }

  test("enrolmentActionMatch returns no action with input None") {
    assertEquals(AuthConfig.enrolmentActionMatch(None), NoAction: EnrolmentAction)
  }

  test("return no action with input NoAction") {
    assertEquals(AuthConfig.enrolmentActionMatch(Some(NoAction)), NoAction: EnrolmentAction)
  }

  test("return no action with input LegacyFcEnrolmentVerifier('NonUKCountryCode')") {
    assertEquals(
      AuthConfig.enrolmentActionMatch(Some(LegacyFcEnrolmentVerifier("NonUKCountryCode"))),
      LegacyFcEnrolmentVerifier("NonUKCountryCode"): EnrolmentAction
    )
  }

  private def assertAuthError(result: JsResult[AuthConfig], expected: JsonValidationError): Unit =
    result match {
      case error: JsError => this.assert(error.errors.flatMap(_._2).contains(expected), error.toString)
      case success        => this.fail(s"Expected a validation error, got $success")
    }

  private def toAuthConfig(authConfig: String): JsResult[AuthConfig] = {

    val authConfigAsJson = Json.parse(authConfig.stripMargin)

    implicitly[Reads[AuthConfig]].reads(authConfigAsJson)
  }
}
