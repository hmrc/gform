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

import cats.data.NonEmptyList
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import uk.gov.hmrc.gform.Helpers.toSmartString
import uk.gov.hmrc.gform.core.Opt
import uk.gov.hmrc.gform.exceptions.UnexpectedState
import uk.gov.hmrc.gform.sharedmodel._
import uk.gov.hmrc.gform.sharedmodel.formtemplate._

class FormComponentMakerSpec extends AnyFlatSpecLike with Matchers with FormTemplateSupport {

  private val lastChoiceJson = Json.obj(
    "id"                  -> "producedAlcohol",
    "type"                -> "choice",
    "label"               -> "Alcohol type",
    "hideChoicesSelected" -> true,
    "choices"             -> Json.arr(Json.obj("label" -> "Beer", "value" -> "beer")),
    "whenOnlyOneChoiceRemains" -> Json.obj(
      "id"       -> "lastAlcohol",
      "type"     -> "info",
      "infoType" -> "noformat",
      "infoText" -> "You need to tell us about ${lastOption(producedAlcohol)}."
    )
  )

  "whenOnlyOneChoiceRemains" should "decode and retain an info component and its expression" in {
    val component = new FormComponentMaker(lastChoiceJson).optFieldValue().toOption.get
    val info = component.`type`.asInstanceOf[Choice].whenOnlyOneChoiceRemains.get
    info.id shouldBe FormComponentId("lastAlcohol")
    info.`type` shouldBe InformationMessage(
      NoFormat,
      SmartString(
        LocalisedString(Map(LangADT.En -> "You need to tell us about {0}.")),
        List(ScopedExpr.normal(LastOption(FormComponentId("producedAlcohol"))))
      ),
      None
    )
    Json.toJson(component).as[FormComponent] shouldBe component
  }

  it should "require hideChoicesSelected" in {
    new FormComponentMaker(lastChoiceJson + ("hideChoicesSelected" -> Json.toJson(false))).optFieldValue() shouldBe
      Left(UnexpectedState("'whenOnlyOneChoiceRemains' requires 'hideChoicesSelected: true'"))
  }

  it should "validate replacement info before evaluating choice constructor fields" in {
    val invalidJson = lastChoiceJson ++ Json.obj(
      "dividerPosition"     -> BigDecimal("1.5"),
      "hideChoicesSelected" -> false
    )

    new FormComponentMaker(invalidJson).optFieldValue() shouldBe
      Left(UnexpectedState("'whenOnlyOneChoiceRemains' requires 'hideChoicesSelected: true'"))
  }

  it should "reject a non-info replacement" in {
    val replacement = Json.obj("id" -> "lastAlcohol", "type" -> "text", "label" -> "Alcohol", "format" -> "text")
    new FormComponentMaker(lastChoiceJson + ("whenOnlyOneChoiceRemains" -> replacement)).optFieldValue() shouldBe
      Left(UnexpectedState("'whenOnlyOneChoiceRemains' must be an info component"))
  }

  it should "keep legacy choices without replacement info unchanged" in {
    val component = new FormComponentMaker(lastChoiceJson - "whenOnlyOneChoiceRemains").optFieldValue().toOption.get
    component.`type`.asInstanceOf[Choice].whenOnlyOneChoiceRemains shouldBe None
  }

  "optMaybeFormatExpr" should "parse and validate format expression" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "format": "text"
                                                                 |}
                                                                 |""".stripMargin))

    val result: Opt[Option[FormatExpr]] =
      formComponentMaker.optMaybeFormatExpr(RoundingMode.defaultRoundingMode)(None)(EmailVerification.noVerification)
    result shouldBe Right(Some(TextFormat(TextWithRestrictions(0, 1000))))
  }

  it should "return error when format is not valid" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "format": "some-invalid-format"
                                                                 |}
                                                                 |""".stripMargin))

    val result: Opt[Option[FormatExpr]] =
      formComponentMaker.optMaybeFormatExpr(RoundingMode.defaultRoundingMode)(None)(EmailVerification.noVerification)
    result shouldBe Left(UnexpectedState("""|Unable to parse expression some-invalid-format.
                                            |Errors:
                                            |end of input expected""".stripMargin))
  }

  "infoOpt" should "parse info component" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "info",
                                                                 |   "infoText": "Some text",
                                                                 |   "infoType": "noformat"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue()

    result shouldBe Right(
      mkInfoMessageComponent(
        "id1",
        "Some text"
      )
    )
  }

  it should "parse info component with summaryValue" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "info",
                                                                 |   "infoText": "Some text",
                                                                 |   "summaryValue": "Summary text",
                                                                 |   "infoType": "noformat"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue()

    result shouldBe Right(
      mkInfoMessageComponent(
        "id1",
        "Some text",
        Some(toSmartString("Summary text"))
      )
    )
  }

  it should "parse info component with htmllink infoType" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "info",
                                                                 |   "infoText": "Some text",
                                                                 |   "infoType": "htmllink"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue()

    result shouldBe Right(
      mkInfoMessageComponent(
        "id1",
        "Some text",
        infoType = Some(HtmlLink)
      )
    )
  }

  it should "parse info component with pdflink infoType" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "info",
                                                                 |   "infoText": "Some text",
                                                                 |   "infoType": "pdflink"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue()

    result shouldBe Right(
      mkInfoMessageComponent(
        "id1",
        "Some text",
        infoType = Some(PdfLink)
      )
    )
  }

  "textOpt" should "parse text component" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Right(Text(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value)))
  }

  it should "parse text component with both prefix and suffix" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "prefix": "prefixTest",
                                                                 |   "suffix": "suffixTest"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Right(
      Text(
        TextWithRestrictions(0, 1000),
        ScopedExpr.normal(Value),
        prefix = Some(toSmartString("prefixTest")),
        suffix = Some(toSmartString("suffixTest"))
      )
    )
  }

  it should "parse text component with only prefix" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "prefix": "prefixTest"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Right(
      Text(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value), prefix = Some(toSmartString("prefixTest")))
    )
  }

  it should "parse text component with only suffix" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "suffix": "suffixTest"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Right(
      Text(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value), suffix = Some(toSmartString("suffixTest")))
    )
  }

  it should "return error when format is not valid for text" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "invalid"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Left(UnexpectedState("""|Missing or invalid format for text field
                                            |Id: id1
                                            |Format: Some(OrientationFormat(invalid))
                                            |Value: None
                                            |""".stripMargin))
  }

  it should "parse multiline text component" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "multiline": true
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Right(TextArea(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value), dataThreshold = None))
  }

  it should "parse multiline text component with no of rows" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "multiline": true,
                                                                 |   "rows": 7
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Right(
      TextArea(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value), rows = 7, dataThreshold = None)
    )
  }

  it should "parse multiline text component with displayCharCount false" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "multiline": true,
                                                                 |   "displayCharCount": false
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Right(
      TextArea(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value), displayCharCount = false, dataThreshold = None)
    )
  }

  it should "parse multiline text component with displayCharCount true" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "multiline": true,
                                                                 |   "displayCharCount": true
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Right(TextArea(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value), dataThreshold = None))
  }

  it should "parse multiline text component without displayCharCount" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "multiline": true
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Right(TextArea(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value), dataThreshold = None))
  }

  it should "return error when format is not valid for multiline text" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "invalid",
                                                                 |   "multiline": true
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.textOpt
    result shouldBe Left(UnexpectedState("""|Missing or invalid format for multiline text field
                                            |Id: id1
                                            |Format: Some(OrientationFormat(invalid))
                                            |Value: None
                                            |""".stripMargin))
  }

  "optFieldValue" should "parse text component with pageIdsToDisplayOnChange" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "pageIdsToDisplayOnChange": [
                                                                 |       "pageId1",
                                                                 |       "pageId2"
                                                                 |   ]
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue()
    result shouldBe Right(
      FormComponent(
        FormComponentId("id1"),
        Text(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value)),
        toSmartString("Field 1"),
        false,
        None,
        None,
        None,
        None,
        Mandatory.True,
        true,
        true,
        false,
        false,
        None,
        None,
        pageIdsToDisplayOnChange = Some(List(PageId("pageId1"), PageId("pageId2")))
      )
    )
  }

  it should "fail to parse text component with invalid pageIdsToDisplayOnChange" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "pageIdsToDisplayOnChange": [
                                                                 |       "not-a-valid-id",
                                                                 |       "pageId2"
                                                                 |   ]
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue()
    result shouldBe Left(
      UnexpectedState(
        """{"obj":[{"msg":["Page Ids cannot contain any special characters other than an underscore. They also must not start with a number - 'not-a-valid-id'"],"args":[]}]}"""
      )
    )
  }

  it should "parse calendarDate component" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "calendarDate1",
                                                                 |   "type": "calendarDate",
                                                                 |   "label": "calendarDate1"
                                                                 |}
                                                                 |""".stripMargin))
    formComponentMaker.optFieldValue() shouldBe Right(mkFormComponent("calendarDate1", CalendarDate, true))
  }

  it should "parse calendarDate component with labelSize" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "calendarDate1",
                                                                 |   "type": "calendarDate",
                                                                 |   "label": "calendarDate1",
                                                                 |   "labelSize": "m"
                                                                 |}
                                                                 |""".stripMargin))
    formComponentMaker.optFieldValue() shouldBe Right(
      mkFormComponentWithLabelSize("calendarDate1", CalendarDate, Some(Medium))
    )
  }

  it should "return error when labelSize input is not valid" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "calendarDate1",
                                                                 |   "type": "calendarDate",
                                                                 |   "label": "calendarDate1",
                                                                 |   "labelSize": "invalid"
                                                                 |}
                                                                 |""".stripMargin))
    formComponentMaker.optFieldValue() shouldBe Left(
      UnexpectedState("""|Unable to parse expression invalid.
                         |Errors:
                         |'xs' expected but 'i' found""".stripMargin)
    )
  }

  it should "parse summaryList" in {
    val summaryListJson = Json.parse("""
                                       |{
                                       |          "id": "bankDetailsConfirmedInfo",
                                       |          "type": "miniSummaryList",
                                       |          "keyDisplayWidth": "m",
                                       |          "label": "summaryListLabel",
                                       |          "rows": [
                                       |            {
                                       |              "includeIf": "${2 = 3}",
                                       |              "key": "Sort Code",
                                       |              "value": "sortCode"
                                       |            },
                                       |            {
                                       |              "header": "test header"
                                       |            },
                                       |            {
                                       |              "includeIf": "${15 = 11}",
                                       |              "value": "${2 + 3}"
                                       |            },
                                       |            {
                                       |              "includeIf": "${11 = 11}",
                                       |              "value": "${2 + 3}",
                                       |              "pageId": "atlId"
                                       |            },
                                       |            {
                                       |              "atlId": "atlID",
                                       |              "repeat": [
                                       |                {
                                       |                  "header": "test repeat header"
                                       |                }
                                       |              ]
                                       |            },
                                       |            {
                                       |              "key": "Number + Date",
                                       |              "value": "${numericAmount} - ${enteredDate}",
                                       |              "includeIf": "${1 = 1}",
                                       |              "taskId": "taskId"
                                       |            }
                                       |          ]
                                       |    }
                                       |""".stripMargin)
    val formComponentMaker = new FormComponentMaker(summaryListJson)
    val result = formComponentMaker.optFieldValue()

    result shouldBe Right(
      FormComponent(
        FormComponentId("bankDetailsConfirmedInfo"),
        MiniSummaryList(
          List(
            MiniSummaryRow.ValueRow(
              Some(SmartString(LocalisedString(Map(LangADT.En -> "Sort Code")), List())),
              MiniSummaryListValue.Reference(FormComponentId("sortCode")),
              Some(IncludeIf(ScopedBooleanExpr.normal(Equals(Constant("2"), Constant("3"))))),
              None,
              None
            ),
            MiniSummaryRow.HeaderRow(
              SmartString(LocalisedString(Map(LangADT.En -> "test header")), List())
            ),
            MiniSummaryRow.ValueRow(
              None,
              MiniSummaryListValue.AnyExpr(ScopedExpr.normal(Add(Constant("2"), Constant("3")))),
              Some(IncludeIf(ScopedBooleanExpr.normal(Equals(Constant("15"), Constant("11"))))),
              None,
              None
            ),
            MiniSummaryRow.ValueRow(
              None,
              MiniSummaryListValue.AnyExpr(ScopedExpr.normal(Add(Constant("2"), Constant("3")))),
              Some(IncludeIf(ScopedBooleanExpr.normal(Equals(Constant("11"), Constant("11"))))),
              Some(PageId("atlId")),
              None
            ),
            MiniSummaryRow.ATLRow(
              FormComponentId("atlID"),
              None,
              List(
                MiniSummaryRow.HeaderRow(
                  SmartString(LocalisedString(Map(LangADT.En -> "test repeat header")), List())
                )
              )
            ),
            MiniSummaryRow.SmartStringRow(
              Some(SmartString(LocalisedString(Map(LangADT.En -> "Number + Date")), List())),
              SmartString(
                LocalisedString(Map(LangADT.En -> "{0} - {1}")),
                List(
                  ScopedExpr.normal(FormCtx(FormComponentId("numericAmount"))),
                  ScopedExpr.normal(FormCtx(FormComponentId("enteredDate")))
                )
              ),
              Some(IncludeIf(ScopedBooleanExpr.normal(Equals(Constant("1"), Constant("1"))))),
              None,
              Some(TaskId("taskId"))
            )
          ),
          DisplayInSummary(ScopedBooleanExpr.normal(IsFalse)),
          Some(KeyDisplayWidth.M)
        ),
        SmartString(LocalisedString(Map(LangADT.En -> "summaryListLabel")), List()),
        false,
        None,
        None,
        None,
        None,
        Mandatory.True,
        true,
        true,
        false,
        false,
        None,
        None,
        List(),
        None,
        None
      )
    )
  }

  it should "parse table" in {
    val tableJson = Json.parse("""
                                 | {
                                 |   "id": "gformTable",
                                 |   "type": "table",
                                 |   "label": "Table of data",
                                 |   "summaryValue": "Summary value",
                                 |   "caption": "This is caption",
                                 |   "captionClasses": "test-caption-classes",
                                 |   "firstCellIsHeader": "false",
                                 |   "smallText": true,
                                 |   "classes": "test-classes",
                                 |   "header": [
                                 |     {
                                 |        "label": "Column 1"
                                 |     },
                                 |     {
                                 |        "label": "Column 2"
                                 |     },
                                 |     {
                                 |        "label": "Column 3"
                                 |     }
                                 |   ],
                                 |   "rows": [
                                 |     {
                                 |       "includeIf": "${expression}",
                                 |       "values": [
                                 |         {
                                 |           "class": "header",
                                 |           "value": "Row 1"
                                 |         },
                                 |         {
                                 |           "value": "${value1}"
                                 |         },
                                 |         {
                                 |           "value": "${value2}"
                                 |         }
                                 |       ]
                                 |     },
                                 |     {
                                 |       "includeIf": "${expression}",
                                 |       "values": [
                                 |         {
                                 |           "class": "header",
                                 |           "value": "Row 2"
                                 |         },
                                 |         {
                                 |           "colspan": 2,
                                 |           "value": "${value3}"
                                 |         }
                                 |       ]
                                 |     },
                                 |     {
                                 |       "values": [
                                 |         {
                                 |           "class": "header-xl",
                                 |           "value": "Total due"
                                 |         },
                                 |         {
                                 |           "class": "header-xxl",
                                 |           "value": "${total1}"
                                 |         },
                                 |         {
                                 |           "class": "header-xxl",
                                 |           "value": "${total2}"
                                 |         }
                                 |       ]
                                 |     }
                                 |   ]
                                 | }
                                 |""".stripMargin)
    val tableMaker = new FormComponentMaker(tableJson)
    val result = tableMaker.optFieldValue()
    result shouldBe Right(
      FormComponent(
        FormComponentId("gformTable"),
        TableComp(
          List(
            TableHeaderCell(SmartString(LocalisedString(Map(LangADT.En -> "Column 1")), List()), None),
            TableHeaderCell(SmartString(LocalisedString(Map(LangADT.En -> "Column 2")), List()), None),
            TableHeaderCell(SmartString(LocalisedString(Map(LangADT.En -> "Column 3")), List()), None)
          ),
          List(
            TableValueRow(
              List(
                TableValue(
                  SmartString(LocalisedString(Map(LangADT.En -> "Row 1")), List()),
                  Some("header"),
                  None,
                  None
                ),
                TableValue(
                  SmartString(
                    LocalisedString(Map(LangADT.En -> "{0}")),
                    List(ScopedExpr.normal(FormCtx(FormComponentId("value1"))))
                  ),
                  None,
                  None,
                  None
                ),
                TableValue(
                  SmartString(
                    LocalisedString(Map(LangADT.En -> "{0}")),
                    List(ScopedExpr.normal(FormCtx(FormComponentId("value2"))))
                  ),
                  None,
                  None,
                  None
                )
              ),
              Some(IncludeIf(ScopedBooleanExpr.normal(TopLevelRef(BooleanExprId("expression"))))),
              Option.empty[Dynamic]
            ),
            TableValueRow(
              List(
                TableValue(
                  SmartString(LocalisedString(Map(LangADT.En -> "Row 2")), List()),
                  Some("header"),
                  None,
                  None
                ),
                TableValue(
                  SmartString(
                    LocalisedString(Map(LangADT.En -> "{0}")),
                    List(ScopedExpr.normal(FormCtx(FormComponentId("value3"))))
                  ),
                  None,
                  Some(2),
                  None
                )
              ),
              Some(IncludeIf(ScopedBooleanExpr.normal(TopLevelRef(BooleanExprId("expression"))))),
              Option.empty[Dynamic]
            ),
            TableValueRow(
              List(
                TableValue(
                  SmartString(LocalisedString(Map(LangADT.En -> "Total due")), List()),
                  Some("header-xl"),
                  None,
                  None
                ),
                TableValue(
                  SmartString(
                    LocalisedString(Map(LangADT.En -> "{0}")),
                    List(ScopedExpr.normal(FormCtx(FormComponentId("total1"))))
                  ),
                  Some("header-xxl"),
                  None,
                  None
                ),
                TableValue(
                  SmartString(
                    LocalisedString(Map(LangADT.En -> "{0}")),
                    List(ScopedExpr.normal(FormCtx(FormComponentId("total2"))))
                  ),
                  Some("header-xxl"),
                  None,
                  None
                )
              ),
              None,
              Option.empty[Dynamic]
            )
          ),
          toSmartString("Summary value"),
          Some("This is caption"),
          "test-caption-classes",
          "test-classes govuk-table--small-text-until-tablet",
          false
        ),
        SmartString(LocalisedString(Map(LangADT.En -> "Table of data")), List()),
        false,
        None,
        None,
        None,
        None,
        Mandatory.True,
        true,
        true,
        false,
        false,
        None,
        None,
        List(),
        None,
        None
      )
    )
  }

  it should "parse Address with FormCtx value" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |  "id": "userAddressCopy",
                                                                 |  "type": "address",
                                                                 |  "label": "Address copy",
                                                                 |  "submitMode": "summaryinfoonly",
                                                                 |  "value": "${userAddress}"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue().map(_.`type`)
    result shouldBe Right(
      Address(false, List(), false, Some(ScopedExpr.normal(FormCtx(FormComponentId("userAddress")))))
    )
  }

  it should "parse Address with auth.itmpAddress value" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |  "id": "userAddressCopy",
                                                                 |  "type": "address",
                                                                 |  "label": "Address copy",
                                                                 |  "submitMode": "summaryinfoonly",
                                                                 |  "value": "${auth.itmpAddress}"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue().map(_.`type`)
    result shouldBe Right(Address(false, List(), false, Some(ScopedExpr.normal(AuthCtx(AuthInfo.ItmpAddress)))))
  }

  it should "parse Overseas Address with FormCtx value" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |  "type": "overseasAddress",
                                                                 |  "id": "colombiaAddress",
                                                                 |  "label": "",
                                                                 |  "line2Mandatory": true,
                                                                 |  "cityMandatory": false,
                                                                 |  "postcodeMandatory": true,
                                                                 |  "value": "${userAddress}"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue().map(_.`type`)
    val expected = OverseasAddress(
      List(OverseasAddress.Configurable.Mandatory.Line2, OverseasAddress.Configurable.Mandatory.Postcode),
      List(OverseasAddress.Configurable.Optional.City),
      true,
      Some(ScopedExpr.normal(FormCtx(FormComponentId("userAddress")))),
      true
    )
    result shouldBe Right(expected)
  }

  it should "parse Overseas Address with itmpAddress value" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |  "type": "overseasAddress",
                                                                 |  "id": "colombiaAddress",
                                                                 |  "label": "",
                                                                 |  "line2Mandatory": true,
                                                                 |  "cityMandatory": false,
                                                                 |  "postcodeMandatory": true,
                                                                 |  "value": "${auth.itmpAddress}"
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue().map(_.`type`)
    val expected = OverseasAddress(
      List(OverseasAddress.Configurable.Mandatory.Line2, OverseasAddress.Configurable.Mandatory.Postcode),
      List(OverseasAddress.Configurable.Optional.City),
      true,
      Some(ScopedExpr.normal(AuthCtx(AuthInfo.ItmpAddress))),
      true
    )
    result shouldBe Right(expected)
  }

  it should "parse text component with errorShortName" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "errorShortName": "error short name"
                                                                 |}
                                                                 |""".stripMargin))
    formComponentMaker.optFieldValue().map(_.errorShortName) shouldBe Right(Some(toSmartString("error short name")))
  }

  it should "parse text component with errorShortNameStart" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "errorShortNameStart": "error short name start"
                                                                 |}
                                                                 |""".stripMargin))
    formComponentMaker.optFieldValue().map(_.errorShortNameStart) shouldBe Right(
      Some(toSmartString("error short name start"))
    )
  }

  it should "parse text component with errorExample" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "errorExample": "error example"
                                                                 |}
                                                                 |""".stripMargin))
    formComponentMaker.optFieldValue().map(_.errorExample) shouldBe Right(
      Some(toSmartString("error example"))
    )
  }

  it should "parse text component with displayInSummary" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |   "id": "id1",
                                                                 |   "type": "text",
                                                                 |   "label": "Field 1",
                                                                 |   "format": "text",
                                                                 |   "displayInSummary": false
                                                                 |}
                                                                 |""".stripMargin))
    formComponentMaker.optFieldValue().map(_.displayInSummary) shouldBe Right(
      Some(DisplayInSummary(ScopedBooleanExpr.normal(IsFalse)))
    )
  }

  it should "parse button" in {
    val buttonJson = Json.parse("""
                                  |{
                                  |          "id": "paymentJourney",
                                  |          "type": "button",
                                  |          "label": "Pay",
                                  |          "reference": "${reference}",
                                  |          "amountInPence": "${amount * 100}"
                                  |}
                                  |""".stripMargin)
    val formComponentMaker = new FormComponentMaker(buttonJson)
    val result = formComponentMaker.optFieldValue().map(_.`type`)

    val expected = Button(
      ScopedExpr.normal(FormCtx(FormComponentId("reference"))),
      ScopedExpr.normal(Multiply(FormCtx(FormComponentId("amount")), Constant("100"))),
      false,
      None
    )
    result shouldBe Right(expected)
  }

  it should "parse multiFile component" in {
    val json =
      Json.parse("""
                   |{
                   |  "id": "fileTest",
                   |  "type": "multiFile",
                   |  "label": "Upload a file",
                   |  "uploadAnotherLabel": "Upload another file",
                   |  "labelSize": "m",
                   |  "errorShortNameStart": "Supporting document",
                   |  "errorShortName": "supporting document",
                   |  "helpText": "This file must be a PDF, JPG, DOCX or PPTX, maximum 10MB in size.",
                   |  "continueText": "If you have finished uploading your files you can continue to the next page",
                   |  "fileSizeLimit": 10,
                   |  "minFiles": 2,
                   |  "maxFiles": "${maxFileUploads}",
                   |  "allowedFileTypes": [
                   |    "pdf",
                   |    "jpg",
                   |    "docx",
                   |    "pptx"
                   |  ]
                   |}
                   |""".stripMargin)

    val formComponentMaker = new FormComponentMaker(json)
    val result = formComponentMaker.optFieldValue()

    val expected = FormComponent(
      FormComponentId("fileTest"),
      MultiFileUpload(
        Some(10),
        Some(AllowedFileTypes(NonEmptyList("pdf", List("jpg", "docx", "pptx")))),
        None,
        Some(toSmartString("Upload another file")),
        Some(toSmartString("If you have finished uploading your files you can continue to the next page")),
        Some(ScopedExpr.normal(Constant("2"))),
        Some(ScopedExpr.normal(FormCtx(FormComponentId("maxFileUploads"))))
      ),
      toSmartString("Upload a file"),
      isPageHeading = false,
      Some(toSmartString("This file must be a PDF, JPG, DOCX or PPTX, maximum 10MB in size.")),
      None,
      None,
      None,
      mandatory = Mandatory.True,
      editable = true,
      submissible = true,
      derived = false,
      onlyShowOnSummary = false,
      None,
      None,
      List(),
      None,
      Some(Medium),
      Some(toSmartString("supporting document")),
      Some(toSmartString("Supporting document")),
      None,
      notPII = false,
      None,
      None,
      None
    )

    result shouldBe Right(expected)
  }

  "choiceOpt" should "return error when top-level hints array is used" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |  "id": "taxYearChoiceAtl",
                                                                 |  "type": "choice",
                                                                 |  "label": "Tax year",
                                                                 |  "choices": [
                                                                 |    {
                                                                 |      "label": "2024",
                                                                 |      "value": "2024"
                                                                 |    },
                                                                 |    {
                                                                 |      "label": "2023",
                                                                 |      "value": "2023"
                                                                 |    }
                                                                 |  ],
                                                                 |  "hints": [
                                                                 |    "",
                                                                 |    {
                                                                 |      "en": "Hint Test"
                                                                 |    }
                                                                 |  ]
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue()
    result shouldBe Left(
      UnexpectedState(
        "Top-level 'hints' array is no longer supported. Use inline 'hint' on individual choice options instead."
      )
    )
  }

  it should "parse choice component without top-level hints" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |  "id": "taxYearChoiceAtl",
                                                                 |  "type": "choice",
                                                                 |  "label": "Tax year",
                                                                 |  "choices": [
                                                                 |    {
                                                                 |      "label": "2024",
                                                                 |      "value": "2024",
                                                                 |      "hint": "a hint"
                                                                 |    },
                                                                 |    {
                                                                 |      "label": "2023",
                                                                 |      "value": "2023"
                                                                 |    }
                                                                 |  ]
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue()
    result.isRight shouldBe true
    result.map(_.`type`) shouldBe Right(
      Choice(
        Radio,
        NonEmptyList.of(
          OptionData
            .ValueBased(
              toSmartString("2024"),
              Some(toSmartString("a hint")),
              None,
              None,
              OptionDataValue.StringBased("2024"),
              None,
              None
            ),
          OptionData
            .ValueBased(toSmartString("2023"), None, None, None, OptionDataValue.StringBased("2023"), None, None)
        ),
        Vertical,
        List.empty[Int],
        None,
        None,
        SmartString(LocalisedString(Map(LangADT.En -> "or", LangADT.Cy -> "neu")), Nil),
        None,
        None,
        false,
        false,
        None
      )
    )
  }

  it should "preserve choice shapes and matching precedence" in {
    val baseJson = (lastChoiceJson - "whenOnlyOneChoiceRemains") ++ Json.obj("noDuplicates" -> true)
    val original = new FormComponentMaker(baseJson).optFieldValue().toOption.get.`type`.asInstanceOf[Choice]
    val yesNoOptions = NonEmptyList
      .of(
        SmartString(LocalisedString(Map(LangADT.En -> "Yes", LangADT.Cy -> "Iawn")), Nil),
        SmartString(LocalisedString(Map(LangADT.En -> "No", LangADT.Cy -> "Na")), Nil)
      )
      .map(OptionData.IndexBased(_, None, None, None, None))
    val cases = List(
      (Json.obj(), Radio, Vertical, original.options),
      (Json.obj("multivalue" -> true), Checkbox, Vertical, original.options),
      (Json.obj("format" -> "horizontal"), Radio, Horizontal, original.options),
      (Json.obj("format" -> "horizontal", "multivalue" -> true), Checkbox, Horizontal, original.options),
      (Json.obj("format" -> "yesno", "choices" -> Json.arr()), YesNo, Horizontal, yesNoOptions),
      (Json.obj("format" -> "yesno", "multivalue" -> true), YesNo, Horizontal, yesNoOptions),
      (Json.obj("typeAhead" -> true), TypeAhead, Vertical, original.options),
      (Json.obj("format" -> "yesno", "typeAhead" -> true), TypeAhead, Vertical, original.options)
    )

    cases.foreach { case (overrides, choiceType, orientation, options) =>
      withClue(s"Choice configuration: $overrides: ") {
        val result = new FormComponentMaker(baseJson ++ overrides).optFieldValue().map(_.`type`)
        result shouldBe Right(original.copy(`type` = choiceType, orientation = orientation, options = options))
      }
    }

    val withoutChoices = (baseJson - "choices") ++ Json.obj("format" -> "yesno")
    new FormComponentMaker(withoutChoices).optFieldValue().map(_.`type`) shouldBe
      Right(original.copy(`type` = YesNo, orientation = Horizontal, options = yesNoOptions))
  }

  "revealingChoiceOpt" should "return error when top-level hints array is used" in {
    val formComponentMaker =
      new FormComponentMaker(Json.parse("""
                                          |{
                                          |  "id": "contactEmailAddress",
                                          |  "type": "revealingChoice",
                                          |  "label": "Email",
                                          |  "choices": [
                                          |    {
                                          |      "label": "Email on file"
                                          |    },
                                          |    {
                                          |      "label": "A different email address"
                                          |    }
                                          |  ],
                                          |  "hints": [
                                          |    "This is the email address for this Government Gateway user ID.",
                                          |    ""
                                          |  ],
                                          |  "revealingFields": [
                                          |    [],
                                          |    [
                                          |      {
                                          |        "id": "emailAlt",
                                          |        "type": "text",
                                          |        "label": "Email address",
                                          |        "format": "email"
                                          |      }
                                          |    ]
                                          |  ]
                                          |}
                                          |""".stripMargin))
    val result = formComponentMaker.optFieldValue()
    result shouldBe Left(
      UnexpectedState(
        "Top-level 'hints' array is no longer supported. Use inline 'hint' on individual choice options instead."
      )
    )
  }

  it should "parse revealingChoice component without top-level hints" in {
    val formComponentMaker = new FormComponentMaker(Json.parse("""
                                                                 |{
                                                                 |  "id": "contactEmailAddress",
                                                                 |  "type": "revealingChoice",
                                                                 |  "label": "Email",
                                                                 |  "choices": [
                                                                 |    {
                                                                 |      "label": "Email on file",
                                                                 |      "hint": "a hint"
                                                                 |    },
                                                                 |    {
                                                                 |      "label": "A different email address"
                                                                 |    }
                                                                 |  ],
                                                                 |  "revealingFields": [
                                                                 |    [],
                                                                 |    [
                                                                 |      {
                                                                 |        "id": "emailAlt",
                                                                 |        "type": "text",
                                                                 |        "label": "Email address",
                                                                 |        "format": "email"
                                                                 |      }
                                                                 |    ]
                                                                 |  ]
                                                                 |}
                                                                 |""".stripMargin))
    val result = formComponentMaker.optFieldValue()
    result.isRight shouldBe true
    result.map(_.`type`) match {
      case Right(RevealingChoice(_, _)) => succeed
      case other                        => fail(s"Expected RevealingChoice but got $other")
    }
  }

}
