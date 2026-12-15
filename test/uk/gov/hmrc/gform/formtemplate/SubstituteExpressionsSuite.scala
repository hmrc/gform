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

import munit.FunSuite
import play.api.libs.json.{ JsError, JsObject, JsSuccess, Json }

import scala.language.implicitConversions
import uk.gov.hmrc.gform.core.Opt
import uk.gov.hmrc.gform.sharedmodel.{ DataRetrieve, DataRetrieveId, LangADT, LocalisedString, SmartString }
import uk.gov.hmrc.gform.sharedmodel.formtemplate._
import OffsetUnit.Year
import OffsetUnit.Day
import OffsetUnit.Month
import cats.data.NonEmptyList
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.{ Destination, DestinationId, DestinationIncludeIf, HttpMethod, ProfileName, TemplateType }

class SubstituteExpressionsSuite extends FunSuite with FormTemplateSupport {

  import ExprSubstituter._

  implicit def stringToFormComponentId(str: String): FormComponentId = FormComponentId(str)

  val substituteExpressions = new SubstituteExpressions {}

  def smartStringWithExpr(expr: Expr) = SmartString(
    LocalisedString(Map(LangADT.En -> "stringEn", LangADT.Cy -> "stringCy")),
    List(ScopedExpr.normal(expr))
  )

  def sectionWithSmartString(smartString: SmartString) = mkSectionNonRepeatingPage(
    name = "section1",
    formComponents = List(
      mkFormComponent(
        "section1Component1",
        Some(Instruction(Some(smartString), Some(1)))
      )
    ),
    Some(Instruction(Some(smartString), Some(1)))
  )

  test("SubstituteExpressions should substitute FormCtx references with corresponding substitute expressions") {

    val sustitute = Add(Constant("1"), Constant("2"))

    val substitutions = ExprSubstitutions(
      Map(ExpressionId("isHappy") -> sustitute)
    )

    val title = smartStringWithExpr(FormCtx(FormComponentId("isHappy")))
    val titleSubstituted = smartStringWithExpr(sustitute)

    val section = sectionWithSmartString(title)
    val sectionSubstituted = sectionWithSmartString(titleSubstituted)

    val formTemplate = mkFormTemplate(List(section))
    val formTemplateExpected = mkFormTemplate(List(sectionSubstituted))

    val substituted = substituteExpressions.substituteExpressions(formTemplate, substitutions)

    assertEquals(substituted.formKind, formTemplateExpected.formKind)
  }

  test("SubstituteExpressions should substitute internal expressions in HTTP headers") {
    val destination = Destination.HandlebarsHttpApi(
      id = DestinationId("api"),
      profile = ProfileName("hip"),
      uri = "/some-uri",
      method = HttpMethod.POST,
      payload = None,
      payloadType = TemplateType.JSON,
      includeIf = DestinationIncludeIf.HandlebarValue("true"),
      failOnError = true,
      multiRequestPayload = false,
      convertSingleQuotes = None,
      credential = None,
      httpHeaders = Map(
        "x-originator"         -> ScopedExpr.normal(Constant("gForm")),
        "x-target-application" -> ScopedExpr.normal(FormCtx(FormComponentId("xTargetApplication"))),
        "correlationid"        -> ScopedExpr.normal(Constant("{envelopeId}"))
      ),
      validateHandlebarPayload = false,
      jsonSchemaName = None,
      jsonSchema = None
    )
    val substitutions = ExprSubstitutions(Map(ExpressionId("xTargetApplication") -> Constant("RES1")))

    val substituted = Substituter[ExprSubstitutions, Destination].substitute(substitutions, destination)

    substituted match {
      case substitutedDestination: Destination.HandlebarsHttpApi =>
        assertEquals(
          substitutedDestination.httpHeaders.view.mapValues(_.expr).toMap,
          Map(
            "x-originator"         -> Constant("gForm"),
            "x-target-application" -> Constant("RES1"),
            "correlationid"        -> Constant("{envelopeId}")
          )
        )
      case unexpectedDestination =>
        fail(s"Unexpected destination: $unexpectedDestination")
    }
  }

  test("Page validators should resolve top-level expressions before checking PII in their error messages") {
    val jsonStr =
      """{
        |  "_id": "page-validators",
        |  "formName": "Page validators",
        |  "version": 1,
        |  "description": "",
        |  "authConfig": { "authModule": "anonymous" },
        |  "expressions": { "total": "first + second" },
        |  "sections": [{
        |    "title": "Shared validation",
        |    "fields": [
        |      { "id": "first", "type": "text", "label": "Tax", "format": "sterling" },
        |      { "id": "second", "type": "text", "label": "Tax 2", "format": "sterling" }
        |    ],
        |    "validators": [{
        |      "validIf": "${total > 10}",
        |      "fieldIds": ["second", "first"],
        |      "ariaLabel": "Total",
        |      "errorMessage": "Total must be more than 10. It was ${total}"
        |    }]
        |  }],
        |  "acknowledgementSection": { "fields": [] },
        |  "destinations": [{
        |    "id": "transitionToSubmitted",
        |    "type": "stateTransition",
        |    "requiredState": "Submitted"
        |  }]
        |}""".stripMargin

    toFormTemplateAndSubstitutions(jsonStr) { (formTemplate, substitutions) =>
      val substituted = substituteExpressions.substituteExpressions(formTemplate, substitutions)
      val page = SectionHelper.pages(substituted.formKind.allSections).head
      val validator = page.validators.get.head
      val total = Add(FormCtx("first"), FormCtx("second"))

      assert(page.fields.forall(!_.notPII))
      assertEquals(validator.validIf, ValidIf(ScopedBooleanExpr.normal(GreaterThan(total, Constant("10")))))
      assertEquals(validator.fieldIds, NonEmptyList.of(FormComponentId("second"), FormComponentId("first")))
      assertEquals(validator.errorMessage.internals.flatMap(_.interpolations).map(_.expr), List(total))
      assertEquals(
        FormTemplateValidator.validateErrorMessageConstraints(
          substituted,
          LeafExpr(TemplatePath.root, substituted)
        ),
        uk.gov.hmrc.gform.core.Invalid("sections.validators.errorMessage contains PII fcId: first")
      )

      val nonPiiPage = page.copy(fields = page.fields.map(_.copy(notPII = true)))
      val nonPiiTemplate = mkFormTemplate(List(Section.NonRepeatingPage(nonPiiPage)))
      assertEquals(
        FormTemplateValidator.validateErrorMessageConstraints(
          nonPiiTemplate,
          LeafExpr(TemplatePath.root, nonPiiTemplate)
        ),
        uk.gov.hmrc.gform.core.Valid
      )
    }
  }

  test("SubstituteExpressions should allow alias DateExpr fragments") {
    val jsonStr =
      """|{
         |  "_id": "top-level-expressions",
         |  "formName": "Top level",
         |  "version": 1,
         |  "description": "",
         |  "emailTemplateId": "",
         |  "authConfig": {
         |    "authModule": "anonymous"
         |  },
         |  "expressions": {
         |    "claimDateOnly": "claimDate",
         |    "claimDateYAgo": "claimDate -1y",
         |    "claimDateYMAgo": "claimDate -1y-1m",
         |    "claimDateYMDAgo": "claimDate -1y-1m-1d",
         |    "todayOnly": "TODAY",
         |    "todayY": "TODAY+2y",
         |    "todayYM": "TODAY+2y+3m",
         |    "todayYMD": "TODAY+2y+3m+4d",
         |    "concrete": "'31 12 2014'"
         |  },
         |  "sections": [
         |    {
         |      "title": "${claimDateOnly -1y-1m-1d} ${claimDate -1y-1m-1d} ${claimDateYAgo-1m-1d} ${claimDateYMAgo-1d} ${claimDateYMDAgo} ${TODAY+2y+3m+4d} ${todayOnly+2y+3m+4d} ${todayY+3m+4d} ${todayYM+4d} ${todayYMD} ${concrete}",
         |      "fields": []
         |    }
         |  ],
         |  "declarationSection": {
         |    "title": "Declaration",
         |    "fields": []
         |  },
         |  "acknowledgementSection": {
         |    "title": "Confirmation page ",
         |    "fields": []
         |  },
         |  "destinations": [
         |    {
         |      "id": "transitionToSubmitted",
         |      "type": "stateTransition",
         |      "requiredState": "Submitted"
         |    }
         |  ]
         |}""".stripMargin

    toFormTemplateAndSubstitutions(jsonStr) { (formTemplate, substitutions) =>
      val res = substituteExpressions.substituteExpressions(formTemplate, substitutions)
      val section = res.formKind.allSections.head
      section match {
        case Section.NonRepeatingPage(page) =>
          val expectedDateCtx = DateCtx(
            DateExprWithOffset(
              DateFormCtxVar(FormCtx("claimDate")),
              OffsetYMD(List(Year(-1), Month(-1), Day(-1)))
            )
          )

          val expectedTodayCtx = DateCtx(
            DateExprWithOffset(DateValueExpr(TodayDateExprValue), OffsetYMD(List(Year(2), Month(3), Day(4))))
          )
          val expected = List(
            expectedDateCtx,
            expectedDateCtx,
            expectedDateCtx,
            expectedDateCtx,
            expectedDateCtx,
            expectedTodayCtx,
            expectedTodayCtx,
            expectedTodayCtx,
            expectedTodayCtx,
            expectedTodayCtx,
            DateCtx(DateValueExpr(ExactDateExprValue(2014, 12, 31)))
          )
          assertEquals(page.title.internals.flatMap(_.interpolations).map(_.expr), expected)
        case unexpectedSection => fail(s"Unexpected Section $unexpectedSection")
      }
    }
  }

  test("SubstituteExpressions should allow to make an alias") {
    val jsonStr =
      """|{
         |  "_id": "top-level-expressions",
         |  "formName": "Top level",
         |  "version": 1,
         |  "description": "",
         |  "emailTemplateId": "",
         |  "authConfig": {
         |    "authModule": "anonymous"
         |  },
         |  "expressions": {
         |    "fooPlusBar": "foo + bar"
         |  },
         |  "sections": [
         |    {
         |      "title": "${a + (foo + bar) + c} ${a + fooPlusBar + c}",
         |      "fields": []
         |    }
         |  ],
         |  "declarationSection": {
         |    "title": "Declaration",
         |    "fields": []
         |  },
         |  "acknowledgementSection": {
         |    "title": "Confirmation page ",
         |    "fields": []
         |  },
         |  "destinations": [
         |    {
         |      "id": "transitionToSubmitted",
         |      "type": "stateTransition",
         |      "requiredState": "Submitted"
         |    }
         |  ]
         |}""".stripMargin

    toFormTemplateAndSubstitutions(jsonStr) { (formTemplate, substitutions) =>
      val res = substituteExpressions.substituteExpressions(formTemplate, substitutions)
      val section = res.formKind.allSections.head
      section match {
        case Section.NonRepeatingPage(page) =>
          val expectedAdd = Add(Add(FormCtx("a"), Add(FormCtx("foo"), FormCtx("bar"))), FormCtx("c"))

          val expected = List(
            expectedAdd,
            expectedAdd
          )
          assertEquals(page.title.internals.flatMap(_.interpolations).map(_.expr), expected)
        case unexpectedSection => fail(s"Unexpected Section $unexpectedSection")
      }
    }
  }

  test("SubstituteExpressions should substitute aliases in choice option summaryValue") {
    val jsonStr =
      """|{
         |  "_id": "summary-value-expression-substitution",
         |  "formName": "Summary value substitution",
         |  "version": 1,
         |  "description": "",
         |  "emailTemplateId": "",
         |  "authConfig": {
         |    "authModule": "anonymous"
         |  },
         |  "expressions": {
         |    "ASAemail": "dataRetrieve.agencyInfo.agencyEmail"
         |  },
         |  "sections": [
         |    {
         |      "title": "Email",
         |      "fields": [
         |        {
         |          "id": "individualEmail",
         |          "type": "choice",
         |          "choices": [
         |            {
         |              "en": "To ${ASAemail}",
         |              "value": "Known",
         |              "summaryValue": "${ASAemail}"
         |            }
         |          ]
         |        }
         |      ]
         |    }
         |  ],
         |  "dataRetrieve": [
         |    {
         |      "type": "agentDetails",
         |      "id": "agencyInfo",
         |      "parameters": {
         |        "agentReferenceNumber": "${'XARN1234567'}"
         |      }
         |    }
         |  ],
         |  "declarationSection": {
         |    "title": "Declaration",
         |    "fields": []
         |  },
         |  "acknowledgementSection": {
         |    "title": "Confirmation page",
         |    "fields": []
         |  },
         |  "destinations": [
         |    {
         |      "id": "transitionToSubmitted",
         |      "type": "stateTransition",
         |      "requiredState": "Submitted"
         |    }
         |  ]
         |}""".stripMargin

    toFormTemplateAndSubstitutions(jsonStr) { (formTemplate, substitutions) =>
      val substituted = substituteExpressions.substituteExpressions(formTemplate, substitutions)

      val optionSummaryValueInterpolation = substituted.formKind.allSections.head match {
        case Section.NonRepeatingPage(page) =>
          page.fields.head match {
            case IsChoice(Choice(_, options, _, _, _, _, _, _, _, _, _, _)) =>
              options.head match {
                case OptionData.IndexBased(_, _, _, _, summaryValue) =>
                  summaryValue.flatMap(_.internals.flatMap(_.interpolations).headOption)
                case OptionData.ValueBased(_, _, _, _, _, summaryValue, _) =>
                  summaryValue.flatMap(_.internals.flatMap(_.interpolations).headOption)
              }
            case unexpectedField =>
              fail(s"Unexpected field: $unexpectedField")
          }
        case unexpectedSection => fail(s"Unexpected section: $unexpectedSection")
      }

      assertEquals(
        optionSummaryValueInterpolation.map(_.expr),
        Some[Expr](DataRetrieveCtx(DataRetrieveId("agencyInfo"), DataRetrieve.Attribute("agencyEmail")))
      )
    }
  }

  test("SubstituteExpression should substitue IfElse Expression in the SmartString ") {
    val title =
      smartStringWithExpr(IfElse(Equals(Constant("1"), Constant("1")), Constant("something"), Constant("else")))
    val titleSubstituted = smartStringWithExpr(Constant("[dynamic value]"))

    val section = sectionWithSmartString(title)
    val sectionSubstituted = sectionWithSmartString(titleSubstituted)

    val formTemplate = mkFormTemplate(List(section))
    val formTemplateExpected = mkFormTemplate(List(sectionSubstituted))

    val substituted = substituteExpressions.substituteExpressions(formTemplate, new SpecimenExprSubstitutions())

    assertEquals(substituted.formKind, formTemplateExpected.formKind)
  }

  test("SubstituteExpression should substitue Else Expression in the SmartString ") {
    val title =
      smartStringWithExpr(Else(Constant("something"), Constant("else")))
    val titleSubstituted = smartStringWithExpr(Constant("[dynamic value]"))

    val section = sectionWithSmartString(title)
    val sectionSubstituted = sectionWithSmartString(titleSubstituted)

    val formTemplate = mkFormTemplate(List(section))
    val formTemplateExpected = mkFormTemplate(List(sectionSubstituted))

    val substituted = substituteExpressions.substituteExpressions(formTemplate, new SpecimenExprSubstitutions())

    assertEquals(substituted.formKind, formTemplateExpected.formKind)
  }

  test(
    "SubstituteExpression should substitue FormCtx(FormComponentId(value)) Expression in the SmartString wit Const(value) "
  ) {
    val title =
      smartStringWithExpr(FormCtx(FormComponentId("compValue")))
    val titleSubstituted = smartStringWithExpr(Constant("[compValue]"))

    val section = sectionWithSmartString(title)
    val sectionSubstituted = sectionWithSmartString(titleSubstituted)

    val formTemplate = mkFormTemplate(List(section))
    val formTemplateExpected = mkFormTemplate(List(sectionSubstituted))

    val substituted = substituteExpressions.substituteExpressions(formTemplate, new SpecimenExprSubstitutions())

    assertEquals(substituted.formKind, formTemplateExpected.formKind)
  }

  private def toFormTemplateAndSubstitutions[A](jsonStr: String)(f: (FormTemplate, ExprSubstitutions) => A) = {
    val maybeNormalisedJson = FormTemplatesControllerRequestHandler.normaliseJSON(Json.parse(jsonStr))

    maybeNormalisedJson match {
      case JsError(error) => fail(s"Failed to normalise json $error")
      case JsSuccess(normalisedJson, _) =>
        val formTemplate: FormTemplate = normalisedJson.as[FormTemplate]
        val maybeSubstitutions: Opt[ExprSubstitutions] =
          ExprSubstitutions.resolvedFrom(FormTemplateRaw(normalisedJson.as[JsObject]))

        maybeSubstitutions match {
          case Left(unexpectedState) => fail(unexpectedState.error)
          case Right(substitutions)  => f(formTemplate, substitutions)
        }
    }
  }
}
