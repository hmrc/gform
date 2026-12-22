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

import uk.gov.hmrc.gform.sharedmodel.formtemplate.{ BooleanExpr, CountIf, DateIfElse, Expr, LessThan, Period, PeriodFn, ScopedBooleanExpr, ScopedExpr, SpreadsheetColumnCtx, SpreadsheetColumnDateCtx, Subtraction }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.{ Destination, DestinationId, DestinationIncludeIf }
import cats.data.NonEmptyList
import org.scalatest.matchers.should.Matchers
import org.scalatest.prop.TableDrivenPropertyChecks
import org.scalatest.wordspec.AnyWordSpecLike
import play.api.libs.json.{ JsError, JsSuccess, Json }
import uk.gov.hmrc.gform.Helpers.{ toLocalisedString, toSmartString }
import uk.gov.hmrc.gform.core.parsers.ValueParser
import uk.gov.hmrc.gform.core.{ Invalid, Opt, Valid, ValidationResult }
import uk.gov.hmrc.gform.sharedmodel.DataRetrieve.Attribute
import uk.gov.hmrc.gform.sharedmodel.form.Submitted
import uk.gov.hmrc.gform.sharedmodel._
import uk.gov.hmrc.gform.sharedmodel.formtemplate.InternalLink.PageLink
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.{ Destinations, PrintSection }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.{ AnyDate, BulkUpload, BulletedList, CalendarDate, Checkbox, Choice, ChoicesAvailable, ChoicesSelected, ColumnId, ColumnType, Constant, CtUTR, DataRetrieveCtx, DataRetrieveDateCtx, DataRole, Date, DateAfter, DateBefore, DateCtx, DateExprWithOffset, DateFormCtxVar, DateFunction, DateProjection, DateValueExpr, DisplayAsEntered, Dynamic, Equals, ExprWithPath, FormComponent, FormComponentId, FormComponentValidator, FormCtx, FormStartDateExprValue, FormTemplate, GreaterThan, HideZeroDecimals, Horizontal, IfElse, IncludeIf, IndexOf, IndexOfDataRetrieveCtx, InformationMessage, Instruction, IsTrue, LeafExpr, LinkCtx, LookupColumn, Mandatory, Not, NumberedList, Offset, OffsetUnit, OffsetYMD, OptionData, OptionDataValue, Page, PageId, PostcodeLookup, Radio, SaUTR, Section, ShortText, SpreadsheetColumn, StandardInfo, SubjectForms, SummariseGroupAsGrid, TaxPeriodDate, TemplatePath, Text, TextArea, TextWithRestrictions, TodayDateExprValue, TypeAhead, UkVrn, ValidIf, Value, Vertical }

class FormTemplateValidatorSpec
    extends AnyWordSpecLike with Matchers with FormTemplateSupport with TableDrivenPropertyChecks {

  private val divider = toSmartString("or", "neu")
  private val noDivider = SmartString(LocalisedString(Map()), List.empty[ScopedExpr])

  "validateBulkUpload" should {
    def validateBulkUpload(columns: List[SpreadsheetColumn], fileSizeLimit: Option[Int] = None): ValidationResult =
      FormTemplateValidator.validateComponentTypes(
        List(
          BulkUpload(SubjectForms(toSmartString("disposal"), toSmartString("disposals")), columns, fileSizeLimit, true)
        ),
        mkFormTemplate(Nil)
      )

    "accept one primary, one secondary and unique titles" in {
      val columns = List(
        SpreadsheetColumn(ColumnId("name"), "Name", mandatory = true, Some(DataRole.Primary), ColumnType.Text),
        SpreadsheetColumn(ColumnId("date"), "Date", mandatory = true, Some(DataRole.Secondary), ColumnType.Date),
        SpreadsheetColumn(ColumnId("amount"), "Amount", mandatory = false, None, ColumnType.Number)
      )
      validateBulkUpload(columns, Some(10)) shouldBe Valid
    }

    "reject spreadsheet without primary column" in {
      val columns = List(
        SpreadsheetColumn(ColumnId("name"), "Name", mandatory = true, None, ColumnType.Text)
      )
      validateBulkUpload(columns) shouldBe Invalid(
        "bulkUpload spreadsheet must have exactly one column with role 'primary', found 0"
      )
    }

    "reject spreadsheet with two primary columns" in {
      val columns = List(
        SpreadsheetColumn(ColumnId("name"), "Name", mandatory = true, Some(DataRole.Primary), ColumnType.Text),
        SpreadsheetColumn(ColumnId("date"), "Date", mandatory = true, Some(DataRole.Primary), ColumnType.Date)
      )
      validateBulkUpload(columns) shouldBe Invalid(
        "bulkUpload spreadsheet must have exactly one column with role 'primary', found 2"
      )
    }

    "reject spreadsheet with two secondary columns" in {
      val columns = List(
        SpreadsheetColumn(ColumnId("name"), "Name", mandatory = true, Some(DataRole.Primary), ColumnType.Text),
        SpreadsheetColumn(ColumnId("date"), "Date", mandatory = true, Some(DataRole.Secondary), ColumnType.Date),
        SpreadsheetColumn(ColumnId("amount"), "Amount", mandatory = true, Some(DataRole.Secondary), ColumnType.Number)
      )
      validateBulkUpload(columns) shouldBe Invalid(
        "bulkUpload spreadsheet can have at most one column with role 'secondary', found 2"
      )
    }

    "reject blank column title" in {
      val columns = List(
        SpreadsheetColumn(ColumnId("name"), "Name", mandatory = true, Some(DataRole.Primary), ColumnType.Text),
        SpreadsheetColumn(ColumnId("  "), "  ", mandatory = true, None, ColumnType.Text)
      )
      validateBulkUpload(columns) shouldBe Invalid("bulkUpload spreadsheet column titles must not be blank")
    }

    "reject duplicate column titles ignoring case and surrounding spaces" in {
      val columns = List(
        SpreadsheetColumn(ColumnId("name"), "Name", mandatory = true, Some(DataRole.Primary), ColumnType.Text),
        SpreadsheetColumn(ColumnId("name"), " name ", mandatory = true, None, ColumnType.Text)
      )
      validateBulkUpload(columns) shouldBe Invalid("bulkUpload spreadsheet has duplicate column titles: name")
    }

    "reject file size limit which is not positive" in {
      val columns = List(
        SpreadsheetColumn(ColumnId("name"), "Name", mandatory = true, Some(DataRole.Primary), ColumnType.Text)
      )
      validateBulkUpload(columns, Some(0)) shouldBe Invalid("bulkUpload fileSizeLimit must be greater than 0")
    }
  }

  "validatePageValidators" should {
    def page(groups: List[List[String]]): Page =
      mkSectionNonRepeatingPage(formComponents =
        List("first", "second", "third", "fourth").map(id => mkFormComponent(id = id))
      ).page.copy(validators =
        NonEmptyList.fromList(
          groups.map(ids =>
            uk.gov.hmrc.gform.sharedmodel.formtemplate.PageValidator(
              ValidIf(ScopedBooleanExpr.normal(Equals(Constant("a"), Constant("b")))),
              NonEmptyList.fromListUnsafe(ids.map(FormComponentId.apply)),
              toSmartString("Aria label"),
              toSmartString("Shared error")
            )
          )
        )
      )

    "allow adjacent members in either declared order and separate groups" in {
      FormTemplateValidator.validatePageValidators(
        List(page(List(List("second", "first"), List("third", "fourth"))))
      ) shouldBe Valid
    }

    List(
      List(List("first", "second"), List("first", "second")),
      List(List("first", "second"), List("second", "first")),
      List(List("first", "second", "third"), List("third", "first", "second")),
      List(List("first", "second"), List("third", "fourth"), List("second", "first"), List("fourth", "third"))
    ).foreach { groups =>
      s"reject repeated identical adjacent groups regardless of member order $groups" in {
        FormTemplateValidator.validatePageValidators(List(page(groups))) shouldBe a[Invalid]
      }
    }

    "reject duplicate groups even when their conditions and error messages differ" in {
      val original = page(List(List("first", "second")))
      val validator = original.validators.get.head
      val duplicate = validator.copy(
        validIf = ValidIf(ScopedBooleanExpr.normal(IsTrue)),
        errorMessage = toSmartString("Another error")
      )
      FormTemplateValidator.validatePageValidators(
        List(original.copy(validators = Some(NonEmptyList.of(validator, duplicate))))
      ) shouldBe a[Invalid]
    }

    "check group uniqueness separately for each page" in {
      val groups = List(List("first", "second"))
      FormTemplateValidator.validatePageValidators(List(page(groups), page(groups))) shouldBe Valid
    }

    "report the cause and offending fieldIds or validator number" in {
      val cases = Table(
        ("groups", "message"),
        (List(List("first")), "Page validator 1 must reference at least two fieldIds."),
        (
          List(List("first", "second"), List("third")),
          "Page validator 2 must reference at least two fieldIds."
        ),
        (List(List("first", "first")), "Page validator 1 contains duplicate fieldId: first."),
        (List(List("first", "missing")), "Page validator 1 references unknown fieldId: missing."),
        (
          List(List("first", "third")),
          "Page validator 1 references non-adjacent fieldIds: first, third."
        ),
        (
          List(List("first", "second"), List("second", "third")),
          "fieldId: second is used in page validators 1, 2."
        ),
        (
          List(List("first", "second"), List("second", "first")),
          "fieldId: first is used in page validators 1, 2."
        )
      )
      forAll(cases) { (groups, message) =>
        FormTemplateValidator.validatePageValidators(List(page(groups))) shouldBe Invalid(message)
      }
    }

    "identify an existing but ineligible field" in {
      val original = page(List(List("first", "second")))
      val ineligibleFields = List(
        original.fields.head.copy(derived = true),
        original.fields.head.copy(onlyShowOnSummary = true),
        original.fields.head.copy(`type` = InformationMessage(StandardInfo, toSmartString("Heading")))
      )
      ineligibleFields.foreach { field =>
        FormTemplateValidator.validatePageValidators(
          List(original.copy(fields = field :: original.fields.tail))
        ) shouldBe Invalid(
          "Page validator 1 references fieldId: first, which is not an eligible input field."
        )
      }
    }

    "allow pages without validators" in {
      FormTemplateValidator.validatePageValidators(List(page(Nil))) shouldBe Valid
    }

    List(
      List(List("first", "second"), List("second", "third")),
      List(List("first", "second", "third"), List("second", "third")),
      List(List("first", "second"), List("first", "second", "third")),
      List(List("first", "second", "third"), List("second", "third", "fourth")),
      List(List("first", "second"), List("second", "first"), List("second", "third"))
    ).foreach { groups =>
      s"reject different overlapping adjacent groups $groups" in {
        FormTemplateValidator.validatePageValidators(List(page(groups))) shouldBe a[Invalid]
      }
    }

    List(
      List(List("first")),
      List(List("first", "first")),
      List(List("first", "missing")),
      List(List("first", "third")),
      List(List("first", "second"), List("second", "fourth")),
      List(List("first", "second"), List("second", "second", "third"))
    ).foreach { groups =>
      s"reject invalid groups $groups" in {
        FormTemplateValidator.validatePageValidators(List(page(groups))) shouldBe a[Invalid]
      }
    }
  }

  "validate - for DateCtx" when {
    "expression refers to existing Form field" should {
      "return Valid" in {
        val sections = List(mkSectionNonRepeatingPage(formComponents = List(mkFormComponent(id = "someExistingId"))))
        val result =
          FormTemplateValidator.validate(DateCtx(DateFormCtxVar(FormCtx(FormComponentId("someExistingId")))), sections)
        result shouldBe Valid
      }
    }

    "expression refers to non-existing Form field" should {
      "return Invalid" in {
        val sections = List(mkSectionNonRepeatingPage(formComponents = List(mkFormComponent(id = "someExistingId"))))
        val result = FormTemplateValidator
          .validate(DateCtx(DateFormCtxVar(FormCtx(FormComponentId("someNonExistingId")))), sections)
        result shouldBe Invalid("Form field(s) 'someNonExistingId' not defined in form template.")
      }
    }
  }

  "validateInstructions" when {

    "instructions have valid fields" should {
      "return valid" in {
        val pages = List(
          mkSectionNonRepeatingPage(
            name = "section1",
            formComponents = List(
              mkFormComponent(
                "section1Component1",
                Some(Instruction(Some(toSmartString("section1Component1Instruction")), Some(1)))
              )
            ),
            Some(Instruction(Some(toSmartString("section1Instruction")), Some(1)))
          ).page
        )

        val result = FormTemplateValidator.validateInstructions(pages)

        result shouldBe Valid
      }
    }

    "instructions with no names (section)" should {
      "passes validation" in {
        val pages = List(
          mkSectionNonRepeatingPage(
            name = "section1",
            formComponents = List(
              mkFormComponent(
                "section1Component1",
                Some(Instruction(Some(toSmartString("section1Component1Instruction")), Some(1)))
              )
            ),
            Some(Instruction(None, None))
          ).page
        )

        val result = FormTemplateValidator.validateInstructions(pages)

        result shouldBe Valid
      }
    }

    "instructions have empty names (section)" should {
      "return validation error" in {
        val pages = List(
          mkSectionNonRepeatingPage(
            name = "section1",
            formComponents = List(
              mkFormComponent(
                "section1Component1",
                Some(Instruction(Some(toSmartString("section1Component1Instruction")), Some(1)))
              )
            ),
            Some(Instruction(Some(toSmartString("")), Some(1)))
          ).page
        )

        val result = FormTemplateValidator.validateInstructions(pages)

        result shouldBe Invalid("One or more sections have instruction attribute with empty names")
      }
    }

    "instructions have negative order (section)" should {
      "return validation error" in {
        val pages = List(
          mkSectionNonRepeatingPage(
            name = "section1",
            formComponents = List(
              mkFormComponent(
                "section1Component1",
                Some(Instruction(Some(toSmartString("section1Component1Instruction")), Some(1)))
              )
            ),
            Some(Instruction(Some(toSmartString("section1Instruction")), Some(-1)))
          ).page
        )

        val result = FormTemplateValidator.validateInstructions(pages)

        result shouldBe Invalid("One or more sections have instruction attribute with negative order")
      }
    }

    "instructions in section have duplicate order" should {
      "return validation error" in {
        val page = mkSectionNonRepeatingPage(
          name = "section1",
          formComponents = List(
            mkFormComponent(
              "section1Component1",
              Some(Instruction(Some(toSmartString("section1Component1Instruction")), Some(1)))
            )
          ),
          Some(Instruction(Some(toSmartString("section1Instruction")), Some(1)))
        ).page
        val pages = List(
          page,
          page.copy(title = toSmartString("section2"))
        )

        val result = FormTemplateValidator.validateInstructions(pages)

        result shouldBe Invalid("One or more sections have instruction attribute with duplicate order value")
      }
    }

    "instructions on fields within a section have duplicate order" should {
      "return validation error" in {
        val pages = List(
          mkSectionNonRepeatingPage(
            name = "section1",
            formComponents = List(
              mkFormComponent(
                "section1Component1",
                Some(Instruction(Some(toSmartString("section1Component1Instruction")), Some(1)))
              ),
              mkFormComponent(
                "section1Component2",
                Some(Instruction(Some(toSmartString("section1Component2Instruction")), Some(1)))
              )
            ),
            Some(Instruction(Some(toSmartString("section1Instruction")), Some(1)))
          ).page
        )

        val result = FormTemplateValidator.validateInstructions(pages)

        result shouldBe Invalid(
          "All fields within sections that have instruction defined, must have a unique order value"
        )
      }
    }

    "instructions have empty names (field)" should {
      "return validation error" in {
        val pages = List(
          mkSectionNonRepeatingPage(
            name = "section1",
            formComponents = List(
              mkFormComponent("section1Component1", Some(Instruction(Some(toSmartString("")), Some(1))))
            ),
            Some(Instruction(Some(toSmartString("section1Instruction")), Some(1)))
          ).page
        )

        val result = FormTemplateValidator.validateInstructions(pages)

        result shouldBe Invalid("One or more section fields have instruction attribute with empty names")
      }
    }

    "instructions have negative order (field)" should {
      "return validation error" in {
        val pages = List(
          mkSectionNonRepeatingPage(
            name = "section1",
            formComponents = List(
              mkFormComponent(
                "section1Component1",
                Some(Instruction(Some(toSmartString("section1Component1Instruction")), Some(-1)))
              )
            ),
            Some(Instruction(Some(toSmartString("section1Instruction")), Some(1)))
          ).page
        )

        val result = FormTemplateValidator.validateInstructions(pages)

        result shouldBe Invalid("One or more section fields have instruction attribute with negative order")
      }
    }
  }

  "validateShowAsVrnFunReferenceConstraints" should {

    "validate references in showAsVrn function" in {

      val table = Table(
        ("expression", "expectedResult"),
        ("${showAsVrn(vrn)}", Valid),
        ("${showAsVrn(auth.vrn)}", Valid),
        ("${showAsVrn(user.enrolments.HMRC-MTD-VAT.VRN.1)}", Valid),
        ("${showAsVrn(if (2 > 3) auth.vrn then vrn)}", Valid),
        ("${showAsVrn(auth.vrn orElse user.enrolments.HMRC-MTD-VAT.VRN.1)}", Valid),
        (
          "${showAsVrn('123456789')}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'Constant(123456789)' used in showAsVrn function should be of vrn format"
          )
        ),
        (
          "${showAsVrn(firstName)}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'firstName' used in showAsVrn function should be of ukVrn format"
          )
        ),
        (
          "${showAsVrn(vrn orElse firstName)}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'firstName' used in showAsVrn function should be of ukVrn format"
          )
        )
      )

      forAll(table) { (expression, expectedResult) =>
        val formTemplate = mkFormTemplate(
          List(
            mkSectionNonRepeatingPage(
              name = "section1",
              formComponents = List(
                mkFormComponent("vrn", Text(UkVrn, ScopedExpr.normal(Value)), editable = true),
                mkFormComponent("firstName", Text(ShortText.default, ScopedExpr.normal(Value)), editable = true)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "section2",
              formComponents = List(
                mkFormComponent(
                  "infoField",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      LocalisedString(Map(LangADT.En -> "{0}")),
                      ValueParser
                        .validateWithParser(expression, ValueParser.expr)
                        .toOption
                        .toSeq
                        .toList
                        .map(ScopedExpr.normal)
                    )
                  ),
                  true
                )
              )
            )
          )
        )
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)

        val result = FormTemplateValidator.validateVrnFunReferenceConstraints(formTemplate, allExpressions)
        result shouldBe expectedResult
      }
    }
  }

  "validateShowAsUtrFunReferenceConstraints" should {

    "validate references in showAsUtr function" in {

      val table = Table(
        ("expression", "expectedResult"),
        ("${showAsUtr(utr)}", Valid),
        ("${showAsUtr(sautr)}", Valid),
        ("${showAsUtr(auth.sautr)}", Valid),
        ("${showAsUtr(auth.ctutr)}", Valid),
        ("${showAsUtr(user.enrolments.IR-CT.UTR.1)}", Valid),
        ("${showAsUtr('1234567890')}", Valid),
        ("${showAsUtr(auth.ctutr orElse auth.sautr)}", Valid),
        ("${showAsUtr(if (1 > 2) then auth.ctutr else auth.sautr)}", Valid),
        (
          "${showAsUtr(firstName)}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'firstName' used in showAsUtr function should be of utr format"
          )
        )
      )

      forAll(table) { (expression, expectedResult) =>
        val formTemplate = mkFormTemplate(
          List(
            mkSectionNonRepeatingPage(
              name = "section1",
              formComponents = List(
                mkFormComponent("sautr", Text(SaUTR, ScopedExpr.normal(Value)), editable = true),
                mkFormComponent("utr", Text(CtUTR, ScopedExpr.normal(Value)), editable = true),
                mkFormComponent("firstName", Text(ShortText.default, ScopedExpr.normal(Value)), editable = true)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "section2",
              formComponents = List(
                mkFormComponent(
                  "infoField",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      LocalisedString(Map(LangADT.En -> "{0}")),
                      ValueParser
                        .validateWithParser(expression, ValueParser.expr)
                        .toOption
                        .toSeq
                        .toList
                        .map(ScopedExpr.normal)
                    )
                  ),
                  true
                )
              )
            )
          )
        )
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)

        val result = FormTemplateValidator.validateUtrFunReferenceConstraints(formTemplate, allExpressions)
        result shouldBe expectedResult
      }
    }
  }

  "validatePeriodFunReferenceConstraints" should {

    "validate references in period function" in {

      val table = Table(
        ("expression", "expectedResult"),
        ("${period(startDate, endDate)}", Valid),
        (
          "${period(startDate, name)}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'name' used in period function should be date like type"
          )
        ),
        (
          "${period(startDate, name).sum}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'name' used in period function should be date like type"
          )
        )
      )

      forAll(table) { (expression, expectedResult) =>
        val formTemplate = mkFormTemplate(
          List(
            mkSectionNonRepeatingPage(
              name = "section1",
              formComponents = List(
                mkFormComponent("name"),
                mkFormComponent("startDate", Date(AnyDate, Offset(0), None), true),
                mkFormComponent("endDate", Date(AnyDate, Offset(0), None), true)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "section2",
              formComponents = List(
                mkFormComponent(
                  "infoField",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      LocalisedString(Map(LangADT.En -> "{0}")),
                      ValueParser
                        .validateWithParser(expression, ValueParser.expr)
                        .toOption
                        .toSeq
                        .toList
                        .map(ScopedExpr.normal)
                    )
                  ),
                  true
                )
              )
            )
          )
        )
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)

        val result = FormTemplateValidator.validatePeriodFunReferenceConstraints(formTemplate, allExpressions)
        result shouldBe expectedResult
      }
    }
  }

  "validateBetweenFunReferenceConstraints" should {

    "validate references in daysBetween/weeksBetween function" in {

      val table = Table(
        ("expression", "expectedResult"),
        ("${daysBetween(startDate, endDate)}", Valid),
        ("${daysBetween(startDate, endDate).sum}", Valid),
        ("${weeksBetween(startDate, endDate)}", Valid),
        ("${weeksBetween(startDate, endDate).sum}", Valid),
        (
          "${daysBetween(startDate, name)}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'name' used in daysBetween/weeksBetween function should be date like type"
          )
        ),
        (
          "${daysBetween(startDate, name).sum}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'name' used in daysBetween/weeksBetween function should be date like type"
          )
        ),
        (
          "${weeksBetween(startDate, name)}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'name' used in daysBetween/weeksBetween function should be date like type"
          )
        ),
        (
          "${weeksBetween(startDate, name).sum}",
          Invalid(
            "sections.fields.[id=infoField].infoText: Form component 'name' used in daysBetween/weeksBetween function should be date like type"
          )
        )
      )

      forAll(table) { (expression, expectedResult) =>
        val formTemplate = mkFormTemplate(
          List(
            mkSectionNonRepeatingPage(
              name = "section1",
              formComponents = List(
                mkFormComponent("name"),
                mkFormComponent("startDate", Date(AnyDate, Offset(0), None), true),
                mkFormComponent("endDate", Date(AnyDate, Offset(0), None), true)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "section2",
              formComponents = List(
                mkFormComponent(
                  "infoField",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      LocalisedString(Map(LangADT.En -> "{0}")),
                      ValueParser
                        .validateWithParser(expression, ValueParser.expr)
                        .toOption
                        .toSeq
                        .toList
                        .map(ScopedExpr.normal)
                    )
                  ),
                  true
                )
              )
            )
          )
        )
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)

        val result = FormTemplateValidator.validateBetweenFunReferenceConstraints(formTemplate, allExpressions)
        result shouldBe expectedResult
      }
    }
  }

  "validateUniquePageIds" should {
    "validate page ids are unique" in {
      val table = Table(
        ("sections", "expected"),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List.empty,
              pageId = Some(PageId("page1"))
            ),
            mkSectionRepeatingPage(
              name = "page2",
              formComponents = List.empty,
              pageId = Some(PageId("page2"))
            ),
            mkAddToList(
              name = "page3",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page4",
                  formComponents = List.empty,
                  pageId = Some(PageId("page4"))
                ).page
              )
            )
          ),
          Valid
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List.empty,
              pageId = Some(PageId("page1"))
            ),
            mkSectionRepeatingPage(
              name = "page2",
              formComponents = List.empty,
              pageId = Some(PageId("page2"))
            ),
            mkAddToList(
              name = "page3",
              defaultPage = Some(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List.empty,
                  pageId = Some(PageId("page1"))
                ).page
              ),
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page3",
                  formComponents = List.empty,
                  pageId = Some(PageId("page2"))
                ).page
              )
            )
          ),
          Invalid("Some page ids are defined more than once: page1,page2")
        )
      )
      forAll(table) { (sections, expected) =>
        FormTemplateValidator.validateUniquePageIds(sections) shouldBe expected
      }
    }
  }

  "validateInvalidReferences" should {
    "validate and report non-existent page id references" in {
      val table = Table(
        ("sections", "expected"),
        (
          List(
            mkSectionRepeatingPage(
              name = "page1",
              formComponents = List.empty,
              pageId = Some(PageId("page1"))
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "page2Comp1",
                  InformationMessage(
                    StandardInfo,
                    SmartString(toLocalisedString("{0}"), List(ScopedExpr.normal(LinkCtx(PageLink(PageId("page1"))))))
                  ),
                  false
                )
              )
            )
          ),
          Valid
        ),
        (
          List(
            mkSectionRepeatingPage(
              name = "page1",
              formComponents = List.empty,
              pageId = Some(PageId("page1"))
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "page2Comp1",
                  InformationMessage(
                    StandardInfo,
                    SmartString(toLocalisedString("{0}"), List(ScopedExpr.normal(LinkCtx(PageLink(PageId("invalid"))))))
                  ),
                  false
                )
              )
            )
          ),
          Invalid("sections.fields.[id=page2Comp1].infoText: Page id 'invalid' doesn't exist in the form")
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List.empty,
              pageId = Some(PageId("page1"))
            ),
            mkAddToList(
              name = "page2",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List(
                    mkFormComponent(
                      "page2Comp1",
                      InformationMessage(
                        StandardInfo,
                        SmartString(
                          toLocalisedString("{0}"),
                          List(ScopedExpr.normal(LinkCtx(PageLink(PageId("invalid")))))
                        )
                      ),
                      false
                    )
                  ),
                  pageId = Some(PageId("page2"))
                ).page
              )
            )
          ),
          Invalid("sections.pages.fields.[id=page2Comp1].infoText: Page id 'invalid' doesn't exist in the form")
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List.empty,
              pageId = Some(PageId("page1"))
            ),
            mkAddToList(
              name = "page2",
              pageIdToDisplayAfterRemove = Some(PageId("invalid")),
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List(
                    mkFormComponent(
                      "page2Comp1",
                      InformationMessage(
                        StandardInfo,
                        SmartString(toLocalisedString("foo"), List())
                      ),
                      false
                    )
                  ),
                  pageId = Some(PageId("page2"))
                ).page
              )
            )
          ),
          Invalid("PageId(invalid): doesn't exist in the form")
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List.empty,
              pageId = Some(PageId("page1"))
            ),
            mkAddToList(
              name = "page2",
              pageIdToDisplayAfterRemove = Some(PageId("page1")),
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List(
                    mkFormComponent(
                      "page2Comp1",
                      InformationMessage(
                        StandardInfo,
                        SmartString(toLocalisedString("foo"), List())
                      ),
                      false
                    )
                  ),
                  pageId = Some(PageId("page2"))
                ).page
              )
            )
          ),
          Valid
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                getChoiceComponentWithStringBasedValues("foo", true),
                mkFormComponent(
                  "page2Comp1",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(ScopedExpr.normal(BulletedList(FormComponentId("dutyType"))))
                    )
                  ),
                  false
                )
              ),
              pageId = Some(PageId("page1"))
            )
          ),
          Valid
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                getChoiceComponentWithStringBasedValues("foo", false),
                mkFormComponent(
                  "info",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(ScopedExpr.normal(NumberedList(FormComponentId("dutyType"))))
                    )
                  ),
                  false
                )
              ),
              pageId = Some(PageId("page1"))
            )
          ),
          Invalid(
            "sections.fields.[id=info].infoText: dutyType is not AddToList ID or a checkbox component (choice) ID"
          )
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "shortText",
                  Text(ShortText(1, 10), ScopedExpr.normal(Value)),
                  false
                ),
                mkFormComponent(
                  "info",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(ScopedExpr.normal(DisplayAsEntered(FormComponentId("shortText"))))
                    )
                  ),
                  false
                )
              ),
              pageId = Some(PageId("page1"))
            )
          ),
          Invalid(
            "sections.fields.[id=info].infoText: shortText is not a Multiline Text field (Text Area) id in the form"
          )
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "textArea",
                  TextArea(TextWithRestrictions(0, 1000), ScopedExpr.normal(Value), dataThreshold = None),
                  false
                ),
                mkFormComponent(
                  "info",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(ScopedExpr.normal(DisplayAsEntered(FormComponentId("textArea"))))
                    )
                  ),
                  false
                )
              ),
              pageId = Some(PageId("page1"))
            )
          ),
          Valid
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkInfoMessageComponent("info", "Some info text"),
                mkFormComponent(
                  "expressionsField",
                  InformationMessage(
                    StandardInfo,
                    SmartString(toLocalisedString("{0}"), List(ScopedExpr.normal(FormCtx(FormComponentId("info")))))
                  ),
                  false
                )
              ),
              pageId = Some(PageId("page1"))
            )
          ),
          Invalid(
            "sections.fields.[id=expressionsField].infoText: 'info' is an info, table or miniSummaryList field and cannot be used in an expression"
          )
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkTableComponent("table"),
                mkFormComponent(
                  "expressionsField",
                  InformationMessage(
                    StandardInfo,
                    SmartString(toLocalisedString("{0}"), List(ScopedExpr.normal(FormCtx(FormComponentId("table")))))
                  ),
                  false
                )
              ),
              pageId = Some(PageId("page1"))
            )
          ),
          Invalid(
            "sections.fields.[id=expressionsField].infoText: 'table' is an info, table or miniSummaryList field and cannot be used in an expression"
          )
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkMiniSummaryListComponent("miniSummaryList"),
                mkFormComponent(
                  "expressionsField",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(ScopedExpr.normal(FormCtx(FormComponentId("miniSummaryList"))))
                    )
                  ),
                  false
                )
              ),
              pageId = Some(PageId("page1"))
            )
          ),
          Invalid(
            "sections.fields.[id=expressionsField].infoText: 'miniSummaryList' is an info, table or miniSummaryList field and cannot be used in an expression"
          )
        )
      )
      forAll(table) { (sections, expected) =>
        val formTemplate = mkFormTemplate(sections)
        val allExprs: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)
        FormTemplateValidator.validateInvalidReferences(
          mkFormTemplate(sections),
          allExprs,
          List.empty[ExpressionId]
        ) shouldBe expected
      }
    }
  }

  "validateSpreadsheetColumnReferences for template expressions" should {
    def run(expr: Expr): ValidationResult = {
      val upload = mkFormComponent(
        "upload",
        BulkUpload(
          SubjectForms(toSmartString("a"), toSmartString("as")),
          List(SpreadsheetColumn(ColumnId("status"), "Status", mandatory = true, None, ColumnType.Text)),
          None,
          true
        ),
        false
      )
      val info = mkFormComponent(
        "info",
        InformationMessage(StandardInfo, SmartString(toLocalisedString("{0}"), List(ScopedExpr.normal(expr)))),
        false
      )
      val formTemplate = mkFormTemplate(List(mkSectionNonRepeatingPage(formComponents = List(upload, info))))
      FormTemplateValidator.validateSpreadsheetColumnReferences(
        formTemplate,
        LeafExpr(TemplatePath.root, formTemplate),
        ExprSubstitutions(Map.empty),
        BooleanExprSubstitutions(Map.empty)
      )
    }
    val upload = FormComponentId("upload")
    val unknownColumnError =
      "sections.fields.[id=info].infoText: column 'nope' is not defined in the spreadsheet of Bulk Upload upload. Available columns: status"

    "accept a column defined in the bulk upload" in {
      run(CountIf(Equals(SpreadsheetColumnCtx(upload, "status"), Constant("Y")))) shouldBe Valid
    }

    "reject an unknown column" in {
      run(CountIf(Equals(SpreadsheetColumnCtx(upload, "nope"), Constant("Y")))) shouldBe
        Invalid(
          "sections.fields.[id=info].infoText: column 'nope' is not defined in the spreadsheet of Bulk Upload upload. Available columns: status"
        )
    }

    "reject a column of a component which is not a bulk upload" in {
      run(CountIf(Equals(SpreadsheetColumnCtx(FormComponentId("info"), "status"), Constant("Y")))) shouldBe
        Invalid("sections.fields.[id=info].infoText: info is not a Bulk Upload component in the form")
    }

    "reject an unknown column nested inside a date function" in {
      // countIf(year(TODAY) - year(upload.nope) < 50)
      run(
        CountIf(
          LessThan(
            Subtraction(
              DateFunction(DateProjection.Year(DateValueExpr(TodayDateExprValue))),
              DateFunction(DateProjection.Year(SpreadsheetColumnDateCtx(upload, "nope")))
            ),
            Constant("50")
          )
        )
      ) shouldBe Invalid(unknownColumnError)
    }

    "reject an unknown column nested inside a period" in {
      run(
        Period(
          DateCtx(SpreadsheetColumnDateCtx(upload, "nope")),
          DateCtx(DateValueExpr(TodayDateExprValue)),
          PeriodFn.Years
        )
      ) shouldBe
        Invalid(unknownColumnError)
    }

    "reject an unknown column nested inside a date if-else condition" in {
      run(
        DateCtx(
          DateIfElse(
            Equals(SpreadsheetColumnCtx(upload, "nope"), Constant("Y")),
            DateValueExpr(TodayDateExprValue),
            DateValueExpr(TodayDateExprValue)
          )
        )
      ) shouldBe Invalid(unknownColumnError)
    }

    "reject an unknown column in a date if-else condition inside a date comparison" in {
      run(
        CountIf(
          DateBefore(
            DateIfElse(
              Equals(SpreadsheetColumnCtx(upload, "nope"), Constant("Y")),
              DateValueExpr(TodayDateExprValue),
              DateValueExpr(TodayDateExprValue)
            ),
            DateValueExpr(TodayDateExprValue)
          )
        )
      ) shouldBe Invalid(unknownColumnError)
    }

    "accept a known column nested inside a date function" in {
      run(DateFunction(DateProjection.Year(SpreadsheetColumnDateCtx(upload, "status")))) shouldBe Valid
    }
  }

  "validateSpreadsheetColumnReferences" should {
    val upload = FormComponentId("upload")
    val formTemplate = mkFormTemplate(
      List(
        mkSectionNonRepeatingPage(formComponents =
          List(
            mkFormComponent(
              "upload",
              BulkUpload(
                SubjectForms(toSmartString("a"), toSmartString("as")),
                List(
                  SpreadsheetColumn(ColumnId("status"), "Status", mandatory = true, None, ColumnType.Text),
                  SpreadsheetColumn(ColumnId("dob"), "Date of birth", mandatory = true, None, ColumnType.Date)
                ),
                None,
                true
              ),
              false
            )
          )
        )
      )
    )

    def run(
      formTemplate: FormTemplate = formTemplate,
      expressions: Map[ExpressionId, Expr] = Map.empty,
      booleanExpressions: Map[BooleanExprId, BooleanExpr] = Map.empty
    ): ValidationResult =
      FormTemplateValidator.validateSpreadsheetColumnReferences(
        formTemplate,
        LeafExpr(TemplatePath.root, formTemplate),
        ExprSubstitutions(expressions),
        BooleanExprSubstitutions(booleanExpressions)
      )

    "accept known columns in expressions and booleanExpressions" in {
      run(
        expressions = Map(ExpressionId("x") -> CountIf(Equals(SpreadsheetColumnCtx(upload, "status"), Constant("Y")))),
        booleanExpressions = Map(
          BooleanExprId("b") -> DateAfter(
            SpreadsheetColumnDateCtx(upload, "dob"),
            DateValueExpr(TodayDateExprValue)
          )
        )
      ) shouldBe Valid
    }

    "reject an unknown column nested inside a date function in an (unused) expression" in {
      run(expressions =
        Map(
          ExpressionId("x") -> CountIf(
            LessThan(DateFunction(DateProjection.Year(SpreadsheetColumnDateCtx(upload, "dobs"))), Constant("1975"))
          )
        )
      ) shouldBe Invalid(
        "expressions.x: column 'dobs' is not defined in the spreadsheet of Bulk Upload upload. Available columns: dob, status"
      )
    }

    "reject an unknown column in an (unused) expression" in {
      run(expressions =
        Map(ExpressionId("x") -> CountIf(Equals(SpreadsheetColumnCtx(upload, "statuses"), Constant("Y"))))
      ) shouldBe Invalid(
        "expressions.x: column 'statuses' is not defined in the spreadsheet of Bulk Upload upload. Available columns: dob, status"
      )
    }

    "reject an unknown date column in an (unused) boolean expression" in {
      run(booleanExpressions =
        Map(
          BooleanExprId("b") -> DateAfter(SpreadsheetColumnDateCtx(upload, "dobs"), DateValueExpr(TodayDateExprValue))
        )
      ) shouldBe Invalid(
        "booleanExpressions.b: column 'dobs' is not defined in the spreadsheet of Bulk Upload upload. Available columns: dob, status"
      )
    }

    "reject a column of a component which is not a bulk upload in an expression" in {
      run(expressions = Map(ExpressionId("x") -> SpreadsheetColumnCtx(FormComponentId("nope"), "status"))) shouldBe
        Invalid("expressions.x: nope is not a Bulk Upload component in the form")
    }

    "reject an unknown column in a destination includeIf" in {
      val destination = Destination.StateTransition(
        DestinationId("transition"),
        Submitted,
        DestinationIncludeIf.IncludeIfValue(
          IncludeIf(
            ScopedBooleanExpr.normal(
              GreaterThan(CountIf(Equals(SpreadsheetColumnCtx(upload, "nope"), Constant("Y"))), Constant("0"))
            )
          )
        ),
        failOnError = true
      )
      val withDestination =
        formTemplate.copy(destinations = ExampleData.destinationList.copy(destinations = NonEmptyList.of(destination)))
      run(formTemplate = withDestination) shouldBe Invalid(
        "destinations.[id=transition].includeIf: column 'nope' is not defined in the spreadsheet of Bulk Upload upload. Available columns: dob, status"
      )
    }
  }

  "validateUniqueSpreadsheetColumnIds" should {
    def bulkUpload(id: String, columnIds: String*): FormComponent =
      mkFormComponent(
        id,
        BulkUpload(
          SubjectForms(toSmartString("a"), toSmartString("as")),
          columnIds.toList.map(columnId =>
            SpreadsheetColumn(ColumnId(columnId), columnId, mandatory = true, None, ColumnType.Text)
          ),
          None,
          true
        ),
        false
      )

    def run(formComponents: FormComponent*): ValidationResult =
      FormTemplateValidator.validateUniqueSpreadsheetColumnIds(
        mkFormTemplate(List(mkSectionNonRepeatingPage(formComponents = formComponents.toList)))
      )

    "accept column ids which are unique across all bulk uploads" in {
      run(bulkUpload("upload1", "name", "dob"), bulkUpload("upload2", "status", "age")) shouldBe Valid
    }

    "reject a column id used by two different bulk uploads" in {
      run(bulkUpload("upload1", "name", "dob"), bulkUpload("upload2", "name", "age")) shouldBe Invalid(
        "Spreadsheet column id 'name' is used 2 times (in Bulk Upload upload1, upload2). Column ids must be unique within the form"
      )
    }

    "reject a column id used twice in the same bulk upload" in {
      run(bulkUpload("upload1", "name", "name")) shouldBe Invalid(
        "Spreadsheet column id 'name' is used 2 times (in Bulk Upload upload1). Column ids must be unique within the form"
      )
    }
  }

  "validate - for lookup column check" when {
    "expression refers to existing Form field" should {
      "return Valid" in {
        val sections = List(mkSectionNonRepeatingPage(formComponents = List(mkFormComponent(id = "someExistingId"))))
        val result =
          FormTemplateValidator.validate(LookupColumn(FormComponentId("someExistingId"), "column"), sections)
        result shouldBe Valid
      }
    }

    "expression refers to non-existing Form field" should {
      "return Invalid" in {
        val sections = List(mkSectionNonRepeatingPage(formComponents = List(mkFormComponent(id = "someExistingId"))))
        val result =
          FormTemplateValidator.validate(LookupColumn(FormComponentId("someNonExistingId"), "column"), sections)
        result shouldBe Invalid("Form field 'someNonExistingId' is not defined in form template.")
      }
    }
  }

  "validateErrorMessageConstraints" should {

    "restrict PII in validator error messages across page locations" in {
      val paths = List(
        "sections.validators.errorMessage",
        "sections.tasks.sections.validators.errorMessage",
        "sections.pages.validators.errorMessage",
        "sections.defaultPage.validators.errorMessage",
        "sections.pages.fields.[id=second].validators.errorMessage"
      )

      List(false, true).foreach { notPII =>
        val formTemplate = mkFormTemplate(
          List(mkSectionNonRepeatingPage(formComponents = List(mkFormComponentWithNotPII("first", notPII))))
        )
        paths.foreach { path =>
          FormTemplateValidator.validateErrorMessageConstraints(
            formTemplate,
            List(ExprWithPath(TemplatePath(path), FormCtx(FormComponentId("first"))))
          ) shouldBe (if (notPII) Valid else Invalid(s"$path contains PII fcId: first"))
        }
      }
    }

    "errorMessage in NonRepeatingPage when noPII is false" in {

      val table = Table(
        ("errorMessage", "expectedResult"),
        (toSmartString("no references"), Valid),
        (
          SmartString(toLocalisedString("{0}"), List(ScopedExpr.normal(FormCtx(FormComponentId("fcId1"))))),
          Invalid("sections.fields.[id=fcId2].errorMessage contains PII fcId: fcId1")
        )
      )

      forAll(table) { (errorMessage, expectedResult) =>
        val formTemplate = mkFormTemplate(
          List(
            mkSectionNonRepeatingPage(
              name = "section1",
              formComponents = List(
                mkFormComponentWithNotPII(id = "fcId1", notPII = false)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "section2",
              formComponents = List(
                mkFormComponentWithErrorMessage(id = "fcId2", errorMessage = Some(errorMessage))
              )
            )
          )
        )
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)

        val result = FormTemplateValidator.validateErrorMessageConstraints(formTemplate, allExpressions)
        result shouldBe expectedResult
      }
    }

    "errorMessage in NonRepeatingPage when noPII is true" in {

      val table = Table(
        ("errorMessage", "expectedResult"),
        (toSmartString("no references"), Valid),
        (SmartString(toLocalisedString("{0}"), List(ScopedExpr.normal(FormCtx(FormComponentId("fcId1"))))), Valid)
      )

      forAll(table) { (errorMessage, expectedResult) =>
        val formTemplate = mkFormTemplate(
          List(
            mkSectionNonRepeatingPage(
              name = "section1",
              formComponents = List(
                mkFormComponentWithNotPII(id = "fcId1", notPII = true)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "section2",
              formComponents = List(
                mkFormComponentWithErrorMessage(id = "fcId2", errorMessage = Some(errorMessage))
              )
            )
          )
        )
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)

        val result = FormTemplateValidator.validateErrorMessageConstraints(formTemplate, allExpressions)
        result shouldBe expectedResult
      }
    }

    "validators in NonRepeatingPage when noPII is false" in {

      val table = Table(
        ("validator", "expectedResult"),
        (FormComponentValidator(ValidIf(ScopedBooleanExpr.normal(IsTrue)), toSmartString("no references")), Valid),
        (
          FormComponentValidator(
            ValidIf(ScopedBooleanExpr.normal(IsTrue)),
            SmartString(
              toLocalisedString("{0}"),
              List(ScopedExpr.normal(IfElse(IsTrue, FormCtx(FormComponentId("fcId1")), Constant("bar"))))
            )
          ),
          Invalid("sections.fields.[id=fcId2].validators.errorMessage contains PII fcId: fcId1")
        )
      )

      forAll(table) { (validator, expectedResult) =>
        val formTemplate = mkFormTemplate(
          List(
            mkSectionNonRepeatingPage(
              name = "section1",
              formComponents = List(
                mkFormComponentWithNotPII(id = "fcId1", notPII = false)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "section2",
              formComponents = List(
                mkFormComponentWithValidators(id = "fcId2", validators = validator :: Nil)
              )
            )
          )
        )
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)

        val result = FormTemplateValidator.validateErrorMessageConstraints(formTemplate, allExpressions)
        result shouldBe expectedResult
      }
    }

    "validators in NonRepeatingPage when noPII is true" in {

      val table = Table(
        ("validator", "expectedResult"),
        (FormComponentValidator(ValidIf(ScopedBooleanExpr.normal(IsTrue)), toSmartString("no references")), Valid),
        (
          FormComponentValidator(
            ValidIf(ScopedBooleanExpr.normal(IsTrue)),
            SmartString(
              toLocalisedString("{0}"),
              List(ScopedExpr.normal(IfElse(IsTrue, FormCtx(FormComponentId("fcId1")), Constant("bar"))))
            )
          ),
          Valid
        )
      )

      forAll(table) { (validator, expectedResult) =>
        val formTemplate = mkFormTemplate(
          List(
            mkSectionNonRepeatingPage(
              name = "section1",
              formComponents = List(
                mkFormComponentWithNotPII(id = "fcId1", notPII = true)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "section2",
              formComponents = List(
                mkFormComponentWithValidators(id = "fcId2", validators = validator :: Nil)
              )
            )
          )
        )
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)

        val result = FormTemplateValidator.validateErrorMessageConstraints(formTemplate, allExpressions)
        result shouldBe expectedResult
      }
    }
  }

  "validate - for HideZeroDecimals" when {
    "expression refers to existing Form field" should {
      "return Valid" in {
        val sections = List(mkSectionNonRepeatingPage(formComponents = List(mkFormComponent(id = "someExistingId"))))
        val result =
          FormTemplateValidator.validate(HideZeroDecimals(FormCtx(FormComponentId("someExistingId"))), sections)
        result shouldBe Valid
      }
    }

    "expression refers to non-existing Form field" should {
      "return Invalid" in {
        val sections = List(mkSectionNonRepeatingPage(formComponents = List(mkFormComponent(id = "someExistingId"))))
        val result = FormTemplateValidator
          .validate(HideZeroDecimals(FormCtx(FormComponentId("someNonExistingId"))), sections)
        result shouldBe Invalid("Form field 'someNonExistingId' is not defined in form template.")
      }
    }
  }

  "validate postcode lookup" should {
    "return a label (or shortName) is required for postcodeLookup to use on summarySection error when a label is empty" in {
      val emptyLabel = toSmartString("")
      val postcodeLookup = mkFormComponent("postcodeLookup1", PostcodeLookup(None, None, None), emptyLabel)
      val pages = List(
        mkSectionNonRepeatingPage(
          name = "section1",
          formComponents = List(postcodeLookup)
        ).page
      )

      val result = FormTemplateValidator.validatePostcodeLookup(pages)

      result shouldBe Invalid(
        "A label (or shortName) is required for postcodeLookup 'postcodeLookup1' to use on summarySection."
      )
    }

    "succeed when shortName label is non-empty" in {
      val emptyLabel = toSmartString("")
      val shortName = toSmartString("en-shortName")
      val postcodeLookup = mkFormComponent("postcodeLookup1", PostcodeLookup(None, None, None), emptyLabel)
        .copy(shortName = Some(shortName))
      val pages = List(
        mkSectionNonRepeatingPage(
          name = "section1",
          formComponents = List(postcodeLookup)
        ).page
      )

      val result = FormTemplateValidator.validatePostcodeLookup(pages)

      result shouldBe Valid
    }

    "succeed when only welsh label is empty" in {
      val emptyWelshLabel = toSmartString("en-label", "")
      val postcodeLookup =
        mkFormComponent("postcodeLookup1", PostcodeLookup(None, None, None), emptyWelshLabel)
      val pages = List(
        mkSectionNonRepeatingPage(
          name = "section1",
          formComponents = List(postcodeLookup)
        ).page
      )

      val result = FormTemplateValidator.validatePostcodeLookup(pages)

      result shouldBe Valid
    }
  }

  "validate choice options" when {
    "String base value includes spaces" should {
      "return invalid" in {
        val sections =
          List(mkSectionNonRepeatingPage(formComponents = List(getChoiceComponentWithStringBasedValues("f o o"))))
        val result = FormTemplateValidator
          .validateChoiceOptions(SectionHelper.pages(sections))
        result shouldBe Invalid(
          "Choice component options non-expr 'value' must only contain letters, numbers and underscores: dutyType."
        )
      }
    }

    "String base value incudes commas" should {
      "return invalid" in {
        val sections =
          List(mkSectionNonRepeatingPage(formComponents = List(getChoiceComponentWithStringBasedValues("f,o,o"))))
        val result = FormTemplateValidator
          .validateChoiceOptions(SectionHelper.pages(sections))
        result shouldBe Invalid(
          "Choice component options non-expr 'value' must only contain letters, numbers and underscores: dutyType."
        )
      }
    }

    "String base value incudes empty string" should {
      "return invalid" in {
        val sections =
          List(mkSectionNonRepeatingPage(formComponents = List(getChoiceComponentWithStringBasedValues(""))))
        val result = FormTemplateValidator
          .validateChoiceOptions(SectionHelper.pages(sections))
        result shouldBe Invalid(
          "Choice component options cannot be empty or include only spaces: dutyType."
        )
      }
    }

    "String base value incudes spaces only" should {
      "return invalid" in {
        val sections =
          List(mkSectionNonRepeatingPage(formComponents = List(getChoiceComponentWithStringBasedValues(" "))))
        val result = FormTemplateValidator
          .validateChoiceOptions(SectionHelper.pages(sections))
        result shouldBe Invalid(
          "Choice component options non-expr 'value' must only contain letters, numbers and underscores: dutyType."
        )
      }
    }

    "String base value incudes no spaces" should {
      "return valid" in {
        val sections =
          List(mkSectionNonRepeatingPage(formComponents = List(getChoiceComponentWithStringBasedValues("foo_bar1"))))
        val result = FormTemplateValidator
          .validateChoiceOptions(SectionHelper.pages(sections))
        result shouldBe Valid
      }
    }

    "String base values are not unique" should {
      "return invalid" in {
        val sections =
          List(mkSectionNonRepeatingPage(formComponents = List(getChoiceComponentWithStringBasedValues("bar"))))
        val result = FormTemplateValidator
          .validateChoiceOptions(SectionHelper.pages(sections))
        result shouldBe Invalid("Choice component options 'value's needs to be unique: dutyType.")
      }
    }

    "Check hide choices selected is not for dynamic options based on a data retrieve" should {
      "return invalid" in {
        val sections =
          List(mkSectionNonRepeatingPage(formComponents = List(mkChoiceWithDynamicDrOptions())))
        val result = FormTemplateValidator
          .validateChoiceOptions(SectionHelper.pages(sections))
        result shouldBe Invalid(
          "'hideChoicesSelected: true' for ATL cannot be used with dynamic choice options from a data retrieve: choiceDrOptions."
        )
      }

      "allow value-based dynamic options when replacement info is configured" in {
        val component = mkChoiceWithDynamicDrOptions()
        val info = mkFormComponent(
          "remainingInfo",
          uk.gov.hmrc.gform.sharedmodel.formtemplate.InformationMessage(
            uk.gov.hmrc.gform.sharedmodel.formtemplate.StandardInfo,
            toSmartString("You need to tell us about the remaining approval")
          ),
          false
        )
        val choice = component.`type`.asInstanceOf[Choice].copy(whenOnlyOneChoiceRemains = Some(info))
        val sections = List(mkSectionNonRepeatingPage(formComponents = List(component.copy(`type` = choice))))
        FormTemplateValidator.validateChoiceOptions(SectionHelper.pages(sections)) shouldBe Valid
      }
    }
  }

  "validate - whenOnlyOneChoiceRemains" should {
    "validate replacement component constraints" in {
      val info = mkFormComponent(
        "remainingInfo",
        InformationMessage(StandardInfo, toSmartString("Remaining approval")),
        false
      )
      val pdfInfo = info.copy(`type` =
        InformationMessage(
          uk.gov.hmrc.gform.sharedmodel.formtemplate.PdfLink,
          toSmartString("Download PDF")
        )
      )
      val htmlInfo = info.copy(`type` =
        InformationMessage(
          uk.gov.hmrc.gform.sharedmodel.formtemplate.HtmlLink,
          toSmartString("Download HTML")
        )
      )
      val table = Table(
        ("replacement", "hideChoicesSelected", "expectedResult"),
        (Option.empty[FormComponent], false, Valid),
        (Option.empty[FormComponent], true, Valid),
        (Some(info), true, Valid),
        (Some(info), false, Invalid("'whenOnlyOneChoiceRemains' requires 'hideChoicesSelected: true'")),
        (Some(mkFormComponent("notInfo")), true, Invalid("'whenOnlyOneChoiceRemains' must be an info component")),
        (
          Some(pdfInfo),
          true,
          Invalid(
            "Field 'remainingInfo' is a PdfLink info field. These are only valid in the form's acknowledgement section."
          )
        ),
        (
          Some(htmlInfo),
          true,
          Invalid(
            "Field 'remainingInfo' is a HtmlLink info field. These are only valid in the form's acknowledgement section."
          )
        )
      )

      forAll(table) { (replacement, hideChoicesSelected, expectedResult) =>
        val choice = mkChoiceWithDynamicDrOptions().`type`
          .asInstanceOf[Choice]
          .copy(
            hideChoicesSelected = hideChoicesSelected,
            whenOnlyOneChoiceRemains = replacement
          )
        FormTemplateValidator.validateComponentType(choice, mkFormTemplate(Nil)) shouldBe expectedResult
      }
    }
  }

  "date construct function" should {
    "validate against using 29th February" in {
      val table = Table(
        ("expression", "expectedResult"),
        ("${yearToDate('0102', endDate)}", Valid),
        (
          "${yearToDate('2902', startDate)}",
          Invalid(
            "sections.fields.[id=infoField].infoText: yearToDate can not be used with February 29th"
          )
        )
      )

      forAll(table) { (expression, expectedResult) =>
        val formTemplate = mkFormTemplate(
          List(
            mkSectionNonRepeatingPage(
              name = "section1",
              formComponents = List(
                mkFormComponent("startDate", Date(AnyDate, Offset(0), None), true),
                mkFormComponent("endDate", Date(AnyDate, Offset(0), None), true)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "section2",
              formComponents = List(
                mkFormComponent(
                  "infoField",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      LocalisedString(Map(LangADT.En -> "{0}")),
                      ValueParser
                        .validateWithParser(expression, ValueParser.expr)
                        .toOption
                        .toSeq
                        .toList
                        .map(ScopedExpr.normal)
                    )
                  ),
                  true
                )
              )
            )
          )
        )
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)

        val result = FormTemplateValidator.validateDateConstructExpressions(allExpressions)
        result shouldBe expectedResult
      }
    }
  }

  "validateLabel" should {
    "validate that labels exist where required" in {
      val emptySmartString: SmartString = SmartString(LocalisedString(Map()), List())
      val table = Table(
        ("formComponent", "expectedResult"),
        (
          mkInfoMessageComponent(
            "id1",
            "Some text",
            Some(toSmartString("Summary text"))
          ),
          Invalid("info component id1 should have a non-blank label if summaryValue is specified")
        ),
        (
          mkInfoMessageComponent(
            "id1",
            "Some text",
            Some(toSmartString("Summary text")),
            toSmartString("")
          ),
          Invalid("info component id1 should have a non-blank label if summaryValue is specified")
        ),
        (
          mkInfoMessageComponent(
            "id1",
            "Some text"
          ),
          Valid
        ),
        (
          mkInfoMessageComponent(
            "id1",
            "Some text",
            Some(toSmartString("Summary text")),
            toSmartString("Some label")
          ),
          Valid
        ),
        (
          getChoiceComponentWithStringBasedValues("Test").copy(label = toSmartString("")),
          Invalid("choice component dutyType should have a non-blank label")
        ),
        (
          getChoiceComponentWithStringBasedValues("Test").copy(label = emptySmartString),
          Invalid("choice component dutyType should have a non-blank label")
        ),
        (
          getChoiceComponentWithStringBasedValues("Test"),
          Valid
        ),
        (
          mkFormComponent("startDate", Date(AnyDate, Offset(0), None), true),
          Valid
        ),
        (
          mkFormComponent("startDate", Date(AnyDate, Offset(0), None), true).copy(label = toSmartString("")),
          Invalid("date component startDate should have a non-blank label")
        ),
        (
          mkFormComponent("startDate", Date(AnyDate, Offset(0), None), true).copy(label = emptySmartString),
          Invalid("date component startDate should have a non-blank label")
        ),
        (
          mkFormComponent("text1").copy(label = emptySmartString),
          Invalid("text component text1 should have a non-blank label, unless submitMode is summaryinfoonly")
        ),
        (
          mkFormComponent("text1").copy(label = emptySmartString, onlyShowOnSummary = true),
          Valid
        ),
        (
          mkFormComponent("text1"),
          Valid
        )
      )

      forAll(table) { (formComponent, expectedResult) =>
        val sections: List[Page] = SectionHelper.pages(List[Section](mkSectionNonRepeatingPage(formComponent)))
        val result = FormTemplateValidator.validateLabel(sections)
        result shouldBe expectedResult
      }
    }
  }

  "validatePagesToRevisit" should {
    "validate that pageIdsToDisplayOnChange exist and are forward references" in {
      val comp1 = mkFormComponent("comp1", Text(ShortText.default, ScopedExpr.normal(Value)), editable = true)
      val page1 = mkSectionNonRepeatingPage("Page 1", List(comp1), pageId = Some(PageId("page1id")))

      val comp3 = mkFormComponent("comp3", Text(ShortText.default, ScopedExpr.normal(Value)), editable = true)
      val page3 = mkSectionNonRepeatingPage("Page 3", List(comp3), pageId = Some(PageId("page3id")))

      val comp4 = mkFormComponent("comp4", Text(ShortText.default, ScopedExpr.normal(Value)), editable = true)
      val page4 = mkSectionNonRepeatingPage("Page 4", List(comp4), pageId = Some(PageId("page4id")))

      val table = Table(
        ("page2Component", "expectedResult"),
        (
          mkFormComponent(
            "comp2",
            Text(ShortText.default, ScopedExpr.normal(Value)),
            pagesToRevisit = List(PageId("pageNotFound"))
          ),
          Invalid("Page with ID 'pageNotFound' not found in form template")
        ),
        (
          mkFormComponent(
            "comp2",
            Text(ShortText.default, ScopedExpr.normal(Value)),
            pagesToRevisit = List(PageId("page1id"))
          ),
          Invalid("Cannot revisit 'page1id' as it's an earlier page in form")
        ),
        (
          mkFormComponent(
            "comp2",
            Text(ShortText.default, ScopedExpr.normal(Value)),
            pagesToRevisit = List(PageId("page2id"))
          ),
          Invalid("Cannot revisit 'page2id' as self")
        ),
        (
          mkFormComponent(
            "comp2",
            Text(ShortText.default, ScopedExpr.normal(Value)),
            pagesToRevisit = List(PageId("page3id"))
          ),
          Valid
        ),
        (
          mkFormComponent(
            "comp2",
            Text(ShortText.default, ScopedExpr.normal(Value)),
            pagesToRevisit = List(PageId("page3id"), PageId("page4id"))
          ),
          Valid
        )
      )

      forAll(table) { (page2Component, expectedResult) =>
        val page2: Section.NonRepeatingPage =
          mkSectionNonRepeatingPage("Page 2", List(page2Component), pageId = Some(PageId("page2id")))
        val sections: List[Section] = List(page1, page2, page3, page4)
        val result: ValidationResult = FormTemplateValidator.validatePagesToRevisit(sections)
        result shouldBe expectedResult
      }
    }
  }

  "validateAddToListAddAnotherQuestion" should {
    "validate ATL add another question choices are valid" in {

      val table = Table(
        ("sections", "expected"),
        (
          List(
            mkAddToList(
              name = "page1",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List.empty,
                  pageId = Some(PageId("page2"))
                ).page
              )
            )
          ),
          Valid
        ),
        (
          List(
            mkAddToList(
              name = "atlPage",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List.empty,
                  pageId = Some(PageId("page2"))
                ).page
              ),
              addAnotherQuestion = mkFormComponent(
                "addAnother",
                Choice(
                  Radio,
                  NonEmptyList
                    .of(toSmartString("No"), toSmartString("Yes"))
                    .map(OptionData.IndexBased(_, None, None, None, None)),
                  Vertical,
                  Nil,
                  None,
                  None,
                  divider,
                  None,
                  None,
                  false,
                  false,
                  None
                ),
                false
              )
            )
          ),
          Invalid("AddToList 'atlPage' addAnotherQuestion must only contain choices of 'Yes' and 'No' in that order.")
        ),
        (
          List(
            mkAddToList(
              name = "atlPage",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List.empty,
                  pageId = Some(PageId("page2"))
                ).page
              ),
              addAnotherQuestion = mkFormComponent(
                "addAnother",
                Choice(
                  Radio,
                  NonEmptyList
                    .of(toSmartString("Yes please"), toSmartString("No thanks"))
                    .map(OptionData.IndexBased(_, None, None, None, None)),
                  Vertical,
                  Nil,
                  None,
                  None,
                  divider,
                  None,
                  None,
                  false,
                  false,
                  None
                ),
                false
              )
            )
          ),
          Invalid("AddToList 'atlPage' addAnotherQuestion must only contain choices of 'Yes' and 'No' in that order.")
        ),
        (
          List(
            mkAddToList(
              name = "atlPage",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List.empty,
                  pageId = Some(PageId("page2"))
                ).page
              ),
              addAnotherQuestion = mkFormComponent(
                "addAnother",
                InformationMessage(
                  StandardInfo,
                  SmartString(toLocalisedString("foo"), List())
                ),
                false
              )
            )
          ),
          Invalid("AddToList 'atlPage' addAnotherQuestion must be a Choice component.")
        ),
        (
          List(
            mkAddToList(
              name = "atlPage",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List.empty,
                  pageId = Some(PageId("page2"))
                ).page
              ),
              addAnotherQuestion = mkFormComponent(
                "addAnother",
                Choice(
                  Radio,
                  yesNoLocalisedStrings,
                  Horizontal,
                  Nil,
                  None,
                  None,
                  divider,
                  None,
                  None,
                  false,
                  false,
                  None
                ),
                false
              )
            )
          ),
          Valid
        ),
        (
          List(
            mkAddToList(
              name = "atlPage",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List.empty,
                  pageId = Some(PageId("page2"))
                ).page
              ),
              addAnotherQuestion = mkFormComponent(
                "addAnother",
                Choice(
                  Radio,
                  yesNoLocalisedStrings,
                  Vertical,
                  Nil,
                  None,
                  None,
                  divider,
                  None,
                  None,
                  false,
                  false,
                  None
                ),
                false
              )
            )
          ),
          Valid
        )
      )
      forAll(table) { (sections, expected) =>
        val formTemplate = mkFormTemplate(sections)
        FormTemplateValidator.validateAddToListAddAnotherQuestion(formTemplate) shouldBe expected
      }
    }
  }

  "validateAddToListRepeatConfig" should {
    "validate that repeatsUntil and repeatsWhile are not based on a choice component with dyanamic options from a data retrieve" in {
      val table = Table(
        ("sections", "expected"),
        (
          List(
            mkAddToList(
              name = "page1",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List.empty,
                  pageId = Some(PageId("page2"))
                ).page
              )
            )
          ),
          Valid
        ),
        (
          List(
            mkAddToList(
              name = "atlPage",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List(mkChoiceWithDynamicDrOptions()),
                  pageId = Some(PageId("page2"))
                ).page
              ),
              repeatsUntil = Option(
                IncludeIf(
                  ScopedBooleanExpr.normal(
                    Equals(
                      ChoicesSelected(FormComponentId("choiceDrOptions")),
                      ChoicesAvailable(FormComponentId("choiceDrOptions"), Some(false))
                    )
                  )
                )
              )
            )
          ),
          Invalid(
            "AddToList 'atlPage' repeatsUntil cannot be determined by a choice component with dynamic options from a data retrieve."
          )
        ),
        (
          List(
            mkAddToList(
              name = "atlPage",
              pages = NonEmptyList.one(
                mkSectionNonRepeatingPage(
                  name = "page2",
                  formComponents = List(mkChoiceWithDynamicDrOptions()),
                  pageId = Some(PageId("page2"))
                ).page
              ),
              repeatsWhile = Option(
                IncludeIf(
                  ScopedBooleanExpr.normal(
                    Not(
                      Equals(
                        ChoicesSelected(FormComponentId("choiceDrOptions")),
                        ChoicesAvailable(FormComponentId("choiceDrOptions"), Some(false))
                      )
                    )
                  )
                )
              )
            )
          ),
          Invalid(
            "AddToList 'atlPage' repeatsWhile cannot be determined by a choice component with dynamic options from a data retrieve."
          )
        )
      )
      forAll(table) { (sections, expected) =>
        val pages: List[Page] = SectionHelper.pages(sections)
        val formTemplate = mkFormTemplate(sections)
        FormTemplateValidator.validateAddToListRepeatConfig(formTemplate, pages) shouldBe expected
      }
    }
  }

  "validateDataRetrieve" should {
    "validate dataRetrieve id duplicates and referencing other pages if callOnNoChange is true" in {
      val drId = DataRetrieveId("personalBankAccountExistence")
      val drCallOnChangeTrue: Option[DataRetrieve] =
        mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None, true)
      val drCallOnChangeFalse: Option[DataRetrieve] = mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None)
      val drCallOnChangeTrueComplex: Option[DataRetrieve] = mkPersonalBankAccountExistenceDataRetrieve(
        drId.value,
        None,
        None,
        true,
        Some(s"""$${if auth.itmpName != '' then auth.itmpName else accountFirstName}""")
      )
      val drDuplicate: Option[DataRetrieve] = mkHmrcTaxRatesDataRetrieve(drId.value)

      val fc: FormComponent = mkFormComponent("forwardFormComponent", Date(AnyDate, Offset(0), None), true)
      val sortCode: FormComponent = mkFormComponent("sortCodePersonal")
      val accountNum: FormComponent = mkFormComponent("accountNumberPersonal")
      val firstName: FormComponent = mkFormComponent("accountFirstName")
      val lastName: FormComponent = mkFormComponent("accountLastName")

      val table = Table(
        ("page1", "page2", "expectedResult"),
        (
          mkSectionNonRepeatingPage(
            name = "Page 1",
            formComponents = List(firstName),
            instruction = None,
            pageId = None,
            dataRetrieve = None
          ),
          mkSectionNonRepeatingPage(
            name = "Page 2",
            formComponents = List(sortCode, accountNum, lastName),
            instruction = None,
            pageId = None,
            dataRetrieve = drCallOnChangeFalse
          ),
          Valid
        ),
        (
          mkSectionNonRepeatingPage(
            name = "Page 1",
            formComponents = List(fc),
            instruction = None,
            pageId = None,
            dataRetrieve = None
          ),
          mkSectionNonRepeatingPage(
            name = "Page 2",
            formComponents = List(sortCode, accountNum, firstName, lastName),
            instruction = None,
            pageId = None,
            dataRetrieve = drCallOnChangeTrue
          ),
          Valid
        ),
        (
          mkSectionNonRepeatingPage(
            name = "Page 1",
            formComponents = List(firstName),
            instruction = None,
            pageId = None,
            dataRetrieve = None
          ),
          mkSectionNonRepeatingPage(
            name = "Page 2",
            formComponents = List(sortCode, accountNum, lastName),
            instruction = None,
            pageId = None,
            dataRetrieve = drCallOnChangeTrue
          ),
          Invalid(
            "Form component 'accountFirstName' must be on the same page as the data retrieve if 'callOnNoChange' is true, or data retrieve has populateAtl parameter."
          )
        ),
        (
          mkSectionNonRepeatingPage(
            name = "Page 1",
            formComponents = List(firstName),
            instruction = None,
            pageId = None,
            dataRetrieve = None
          ),
          mkSectionNonRepeatingPage(
            name = "Page 2",
            formComponents = List(sortCode, accountNum, lastName),
            instruction = None,
            pageId = None,
            dataRetrieve = drCallOnChangeTrueComplex
          ),
          Invalid(
            "Form component 'accountFirstName' must be on the same page as the data retrieve if 'callOnNoChange' is true, or data retrieve has populateAtl parameter."
          )
        ),
        (
          mkSectionNonRepeatingPage(
            name = "Page 1",
            formComponents = List(fc),
            instruction = None,
            pageId = None,
            dataRetrieve = None
          ),
          mkSectionNonRepeatingPage(
            name = "Page 2",
            formComponents = List(sortCode, accountNum, firstName, lastName),
            instruction = None,
            pageId = None,
            dataRetrieve = drCallOnChangeTrueComplex
          ),
          Valid
        ),
        (
          mkSectionNonRepeatingPage(
            name = "Page 1",
            formComponents = List(fc),
            instruction = None,
            pageId = None,
            dataRetrieve = drDuplicate.map(_.copy(id = DataRetrieveId("different")))
          ),
          mkSectionNonRepeatingPage(
            name = "Page 2",
            formComponents = List(sortCode, accountNum, firstName, lastName),
            instruction = None,
            pageId = None,
            dataRetrieve = drCallOnChangeFalse
          ),
          Valid
        ),
        (
          mkSectionNonRepeatingPage(
            name = "Page 1",
            formComponents = List(fc),
            instruction = None,
            pageId = None,
            dataRetrieve = drDuplicate
          ),
          mkSectionNonRepeatingPage(
            name = "Page 2",
            formComponents = List(sortCode, accountNum, firstName, lastName),
            instruction = None,
            pageId = None,
            dataRetrieve = drCallOnChangeFalse
          ),
          Invalid("Some data retrieve ids are defined more than once: List(personalBankAccountExistence)")
        )
      )

      forAll(table) { (page1, page2, expectedResult) =>
        val sections: List[Section] = List(page1, page2)
        val formTemplate: FormTemplate = mkFormTemplate(sections)
        val pages: List[Page] = SectionHelper.pages(sections)

        val result: ValidationResult =
          FormTemplateValidator.validateDataRetrieve(formTemplate, pages)
        result shouldBe expectedResult
      }
    }
  }

  "validateDataRetrieveForwardReferences" should {
    "validate that dataRetrieves do not forward reference other form components or dataRetrieves" in {
      val dr: Option[DataRetrieve] = mkHmrcTaxRatesDataRetrieve("forwardDataRetrieve")
      val fc: FormComponent = mkFormComponent("forwardFormComponent", Date(AnyDate, Offset(0), None), true)
      val fl: FormComponent = mkFormComponent("forwardLookup")
      val page2: Section.NonRepeatingPage = mkSectionNonRepeatingPage(
        name = "Page 2",
        formComponents = List(fc, fl),
        instruction = None,
        pageId = None,
        dataRetrieve = dr
      )

      val table = Table(
        ("formComponent", "dataRetrieve", "expectedResult"),
        (
          mkFormComponent("date", Date(AnyDate, Offset(0), None), true),
          mkHmrcTaxRatesDataRetrieve("dr", None, Some("${date}")),
          Valid
        ),
        (
          mkFormComponent("date", Date(AnyDate, Offset(0), None), true),
          mkHmrcTaxRatesDataRetrieve("dr", None, Some("${forwardFormComponent}")),
          Invalid("Data retrieve with id 'dr' contains forward references to [forwardFormComponent]")
        ),
        (
          mkFormComponent("date", Date(AnyDate, Offset(0), None), true),
          mkHmrcTaxRatesDataRetrieve("dr", None, Some("${dataRetrieve.forwardDataRetrieve.startDate - 1d}")),
          Invalid("Data retrieve with id 'dr' contains forward references to [forwardDataRetrieve]")
        ),
        (
          mkFormComponent("someLookup"),
          mkHmrcTaxRatesDataRetrieve("dr", Some("${someLookup.column.Code}"), None),
          Valid
        ),
        (
          mkFormComponent("someLookup", Date(AnyDate, Offset(0), None), true),
          mkHmrcTaxRatesDataRetrieve("dr", Some("${forwardLookup.column.Code}"), None),
          Invalid("Data retrieve with id 'dr' contains forward references to [forwardLookup]")
        ),
        (
          mkFormComponent("someLookup", Date(AnyDate, Offset(0), None), true),
          mkHmrcTaxRatesDataRetrieve(
            "dr",
            Some("${forwardLookup.column.Code}"),
            Some("${dataRetrieve.forwardDataRetrieve.startDate - 1d}")
          ),
          Invalid("Data retrieve with id 'dr' contains forward references to [forwardLookup,forwardDataRetrieve]")
        )
      )

      forAll(table) { (formComponent, dataRetrieve, expectedResult) =>
        val page1 = mkSectionNonRepeatingPage(
          name = "Page 1",
          formComponents = List(formComponent),
          instruction = None,
          pageId = None,
          dataRetrieve = dataRetrieve
        )

        val sections: List[Section] = List(page1, page2)
        val result: ValidationResult = FormTemplateValidator.validateDataRetrieveForwardReferences(sections)
        result shouldBe expectedResult
      }
    }
  }

  "validateDataRetrieveCtx" should {
    "validate that dataRetrieve contexts only reference valid dataRetrieves and attributes" in {
      val drId = DataRetrieveId("personalBankDetails")

      val table = Table(
        ("formComponent", "dataRetrieve", "expectedResult"),
        (
          mkFormComponent(
            "fcId",
            Text(ShortText.default, ScopedExpr.normal(DataRetrieveCtx(drId, Attribute("accountExists")))),
            toSmartString("label")
          ),
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None),
          Valid
        ),
        (
          mkFormComponent(
            "fcId",
            Text(ShortText.default, ScopedExpr.normal(DataRetrieveCtx(drId, Attribute("failedCount")))),
            toSmartString("label")
          ),
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None),
          Invalid(
            s"Data retrieve expression at path TemplatePath(sections.fields.[id=fcId].value), with id '${drId.value}', refers to special attribute 'failedCount', which may only be used if also specifying 'maxFailedAttempts' and 'failureCountResetMinutes' on the dataRetrieve."
          )
        ),
        (
          mkFormComponent(
            "fcId",
            Text(ShortText.default, ScopedExpr.normal(DataRetrieveCtx(drId, Attribute("failedCount")))),
            toSmartString("label")
          ),
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, Some(3), Some(1440)),
          Valid
        ),
        (
          mkFormComponent(
            "fcId",
            Text(ShortText.default, ScopedExpr.normal(DataRetrieveCtx(drId, Attribute("somethingElse")))),
            toSmartString("label")
          ),
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None),
          Invalid(
            s"Data retrieve expression at path TemplatePath(sections.fields.[id=fcId].value), with id '${drId.value}', refers to non-existent attribute 'somethingElse'. Valid attributes are: accountNumberIsWellFormatted, accountExists, nameMatches, accountName, nonStandardAccountDetailsRequiredForBacs, sortCodeIsPresentOnEISCD, sortCodeSupportsDirectDebit, sortCodeSupportsDirectCredit, sortCodeBankName, iban"
          )
        ),
        (
          mkFormComponent(
            "fcId",
            Text(
              ShortText.default,
              ScopedExpr.normal(DataRetrieveCtx(DataRetrieveId("invalidDrId"), Attribute("somethingElse")))
            ),
            toSmartString("label")
          ),
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None),
          Invalid(
            "Data retrieve expression at path TemplatePath(sections.fields.[id=fcId].value) refers to non-existent id invalidDrId"
          )
        ),
        (
          mkFormComponent(
            "fcId",
            Text(
              ShortText.default,
              ScopedExpr.normal(DateCtx(DataRetrieveDateCtx(DataRetrieveId("invalidDrId"), Attribute("startDate"))))
            ),
            toSmartString("label")
          ),
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None),
          Invalid(
            "Data retrieve expression at path TemplatePath(sections.fields.[id=fcId].value) refers to non-existent id invalidDrId"
          )
        ),
        (
          mkFormComponent(
            "fcId",
            Text(
              ShortText.default,
              ScopedExpr.normal(
                IndexOfDataRetrieveCtx(
                  DataRetrieveCtx(DataRetrieveId("invalidDrId"), Attribute("somethingElse")),
                  Constant("1")
                )
              )
            ),
            toSmartString("label")
          ),
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None),
          Invalid(
            "Data retrieve expression at path TemplatePath(sections.fields.[id=fcId].value) refers to non-existent id invalidDrId"
          )
        ),
        (
          mkFormComponent(
            "fcId",
            Text(
              ShortText.default,
              ScopedExpr.normal(
                IfElse(
                  Equals(
                    DataRetrieveCtx(DataRetrieveId("invalidDrId"), Attribute("somethingElse")),
                    Constant("yes")
                  ),
                  Constant("YES"),
                  Constant("NO")
                )
              )
            ),
            toSmartString("label")
          ),
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None),
          Invalid(
            "Data retrieve expression at path TemplatePath(sections.fields.[id=fcId].value) refers to non-existent id invalidDrId"
          )
        )
      )

      forAll(table) { (formComponent, dataRetrieve, expectedResult) =>
        val section = mkSectionNonRepeatingPage(
          name = "Page 1",
          formComponents = List(formComponent),
          instruction = None,
          pageId = None,
          dataRetrieve = dataRetrieve
        )
        val sections: List[Section] = List(section)
        val formTemplate: FormTemplate = mkFormTemplate(sections)
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)
        val pages: List[Page] = SectionHelper.pages(sections)
        val result: ValidationResult =
          FormTemplateValidator.validateDataRetrieveCtx(formTemplate, pages, allExpressions)
        result shouldBe expectedResult
      }
    }
  }

  "validateDataRetrieveBlockAttributes" should {
    "validate that dataRetrieves include both block attribute or neither" in {
      val drId = DataRetrieveId("personalBankDetails")

      val table = Table(
        ("dataRetrieve", "expectedResult"),
        (
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, None),
          Valid
        ),
        (
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, Some(3), Some(1440)),
          Valid
        ),
        (
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, None, Some(1440)),
          Invalid(
            s"You must define both 'maxFailedAttempts' and 'failureCountResetMinutes', or neither of them in: ${drId.value}"
          )
        ),
        (
          mkPersonalBankAccountExistenceDataRetrieve(drId.value, Some(3), None),
          Invalid(
            s"You must define both 'maxFailedAttempts' and 'failureCountResetMinutes', or neither of them in: ${drId.value}"
          )
        )
      )

      forAll(table) { (dataRetrieve, expectedResult) =>
        val formComponent = mkFormComponent(
          "fcId",
          Text(ShortText.default, ScopedExpr.normal(DataRetrieveCtx(drId, Attribute("accountExists")))),
          toSmartString("label")
        )
        val section = mkSectionNonRepeatingPage(
          name = "Page 1",
          formComponents = List(formComponent),
          instruction = None,
          pageId = None,
          dataRetrieve = dataRetrieve
        )
        val sections: List[Section] = List(section)
        val formTemplate: FormTemplate = mkFormTemplate(sections)
        val pages: List[Page] = SectionHelper.pages(sections)
        val result: ValidationResult =
          FormTemplateValidator.validateDataRetrieveBlockAttributes(formTemplate, pages)
        result shouldBe expectedResult
      }
    }
  }

  "validateNoPIITitleConstraints" should {
    "validate that no PII fields are used in titles" in {
      val pageWithPiiField = mkSectionNonRepeatingPage(
        name = "page1",
        formComponents =
          List(mkFormComponent("name", Text(ShortText.default, ScopedExpr.normal(Value)), editable = true)),
        pageId = Some(PageId("page1"))
      ).page
      val table = Table(
        ("sections", "expected"),
        (
          List(
            mkAddToList(
              name = "atlPage",
              pages = NonEmptyList.of(
                pageWithPiiField,
                Page(
                  SmartString(
                    LocalisedString(Map(LangADT.En -> "{0}")),
                    List(ScopedExpr.normal(FormCtx(FormComponentId("name"))))
                  ),
                  None,
                  None,
                  None,
                  None,
                  None,
                  None,
                  List.empty,
                  None,
                  None,
                  None,
                  None,
                  None,
                  None,
                  None,
                  None,
                  None
                )
              )
            )
          ),
          Invalid(
            "Field id [name] can only be used in title if it does not contain PII or noPIITitle is defined"
          )
        ),
        (
          List(
            mkAddToList(
              name = "atlPage",
              pages = NonEmptyList.of(
                pageWithPiiField
              )
            ),
            Section.NonRepeatingPage(
              Page(
                SmartString(
                  LocalisedString(Map(LangADT.En -> "{0}")),
                  List(ScopedExpr.normal(IndexOf(FormComponentId("name"), 1)))
                ),
                None,
                None,
                None,
                None,
                None,
                None,
                List.empty,
                None,
                None,
                None,
                None,
                None,
                None,
                None,
                None,
                None
              )
            )
          ),
          Invalid(
            "Field id [name] can only be used in title if it does not contain PII or noPIITitle is defined"
          )
        )
      )
      forAll(table) { (sections, expected) =>
        val formTemplate = mkFormTemplate(sections)
        val allExpressions: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)
        FormTemplateValidator.validateNoPIITitleConstraints(formTemplate, allExpressions) shouldBe expected
      }
    }
  }

  "validateDateFunctionReferenceConstraints" should {
    "validate and report non-date references from date functions" in {
      val table = Table(
        ("sections", "expected"),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(DateFunction(DateProjection.TaxYear(DateValueExpr(FormStartDateExprValue))))
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Valid
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "notADateComponent",
                  InformationMessage(
                    StandardInfo,
                    SmartString(toLocalisedString("{0}"), List(ScopedExpr.normal(LinkCtx(PageLink(PageId("page1"))))))
                  ),
                  false
                )
              )
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateFunction(
                            DateProjection.TaxYear(DateFormCtxVar(FormCtx(FormComponentId("notADateComponent"))))
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Invalid(": Form component 'notADateComponent' used in taxYear function should be date like type")
        ),
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "dateComp",
                  Date(
                    AnyDate,
                    Offset(0),
                    None
                  ),
                  false
                )
              )
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateFunction(DateProjection.TaxYear(DateFormCtxVar(FormCtx(FormComponentId("dateComp")))))
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Valid
        )
      )
      forAll(table) { (sections, expected) =>
        val formTemplate = mkFormTemplate(sections)
        val allExprs: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)
        FormTemplateValidator.validateDateFunctionReferenceConstraints(
          formTemplate,
          allExprs
        ) shouldBe expected
      }
    }
  }

  "validateDateExprWithOffsetConstraints" should {
    "validate and report non-date references used with date offsets" in {
      val yearOffset = OffsetYMD(OffsetUnit.Year(-1))
      val monthOffset = OffsetYMD(OffsetUnit.Month(-1))
      val dayOffset = OffsetYMD(OffsetUnit.Day(-1))

      val table = Table(
        ("sections", "expected"),
        // Valid: Date field with year offset
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("dateComp", Date(AnyDate, Offset(0), None), false)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateCtx(
                            DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("dateComp"))), yearOffset)
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Valid
        ),
        // Valid: CalendarDate field with month offset
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("calDateComp", CalendarDate, false)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateCtx(
                            DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("calDateComp"))), monthOffset)
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Valid
        ),
        // Valid: TaxPeriodDate field with month offset
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("taxPeriodComp", TaxPeriodDate, false)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateCtx(
                            DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("taxPeriodComp"))), monthOffset)
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Valid
        ),
        // Valid: TODAY with day offset (no FormCtx involved)
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateCtx(
                            DateExprWithOffset(DateValueExpr(TodayDateExprValue), dayOffset)
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Valid
        ),
        // Valid: form.startDate with year offset (no FormCtx involved)
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateCtx(
                            DateExprWithOffset(DateValueExpr(FormStartDateExprValue), yearOffset)
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Valid
        ),
        // Invalid: Text field with year offset
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("textComp", Text(ShortText.default, ScopedExpr.normal(Value)), false)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateCtx(
                            DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("textComp"))), yearOffset)
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Invalid(
            "sections.fields.[id=infoComp].infoText: Form component 'textComp' used with date offset should be date type"
          )
        ),
        // Invalid: Text field with month offset
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("textComp", Text(ShortText.default, ScopedExpr.normal(Value)), false)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateCtx(
                            DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("textComp"))), monthOffset)
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Invalid(
            "sections.fields.[id=infoComp].infoText: Form component 'textComp' used with date offset should be date type"
          )
        ),
        // Invalid: Text field with day offset
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("textComp", Text(ShortText.default, ScopedExpr.normal(Value)), false)
              )
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateCtx(
                            DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("textComp"))), dayOffset)
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Invalid(
            "sections.fields.[id=infoComp].infoText: Form component 'textComp' used with date offset should be date type"
          )
        ),
        // Invalid: Choice field with year offset (the original motivating case)
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "choiceComp",
                  Choice(
                    Radio,
                    NonEmptyList
                      .of(toSmartString("2001"), toSmartString("2002"))
                      .map(OptionData.IndexBased(_, None, None, None, None)),
                    Horizontal,
                    Nil,
                    None,
                    None,
                    noDivider,
                    None,
                    None,
                    false,
                    false,
                    None
                  ),
                  false
                )
              )
            ),
            mkSectionNonRepeatingPage(
              name = "page2",
              formComponents = List(
                mkFormComponent(
                  "infoComp",
                  InformationMessage(
                    StandardInfo,
                    SmartString(
                      toLocalisedString("{0}"),
                      List(
                        ScopedExpr.normal(
                          DateCtx(
                            DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("choiceComp"))), yearOffset)
                          )
                        )
                      )
                    )
                  ),
                  false
                )
              )
            )
          ),
          Invalid(
            "sections.fields.[id=infoComp].infoText: Form component 'choiceComp' used with date offset should be date type"
          )
        )
      )

      forAll(table) { (sections, expected) =>
        val formTemplate = mkFormTemplate(sections)
        val allExprs: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)
        FormTemplateValidator.validateDateExprWithOffsetConstraints(
          formTemplate,
          allExprs
        ) shouldBe expected
      }
    }

    "validate non-date references used with date offsets in dataRetrieve parameters" in {
      val table = Table(
        ("sections", "expected"),
        // Invalid: Choice field used with offset in dataRetrieve parameter
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "choiceComp",
                  Choice(
                    Radio,
                    NonEmptyList
                      .of(toSmartString("2001"), toSmartString("2002"))
                      .map(OptionData.IndexBased(_, None, None, None, None)),
                    Horizontal,
                    Nil,
                    None,
                    None,
                    noDivider,
                    None,
                    None,
                    false,
                    false,
                    None
                  ),
                  false
                )
              ),
              dataRetrieve = mkHmrcTaxRatesDataRetrieve("dr1", None, Some("${choiceComp-1y}"))
            )
          ),
          Invalid(
            "sections.dataRetrieve.params.expr: Form component 'choiceComp' used with date offset should be date type"
          )
        ),
        // Valid: Date field used with offset in dataRetrieve parameter
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("dateComp", Date(AnyDate, Offset(0), None), false)
              ),
              dataRetrieve = mkHmrcTaxRatesDataRetrieve("dr1", None, Some("${dateComp-1y}"))
            )
          ),
          Valid
        ),
        // Valid: TODAY with offset in dataRetrieve parameter
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("someComp", Text(ShortText.default, ScopedExpr.normal(Value)), false)
              ),
              dataRetrieve = mkHmrcTaxRatesDataRetrieve("dr1", None, Some("${TODAY-1y}"))
            )
          ),
          Valid
        )
      )

      forAll(table) { (sections, expected) =>
        val formTemplate = mkFormTemplate(sections)
        val allExprs: List[ExprWithPath] = LeafExpr(TemplatePath.root, formTemplate)
        FormTemplateValidator.validateDateExprWithOffsetConstraints(
          formTemplate,
          allExprs
        ) shouldBe expected
      }
    }
  }

  "validateDateExprWithOffsetInBooleanExprs" should {
    val yearOffset = OffsetYMD(OffsetUnit.Year(-1))

    "validate non-date references used with date offsets in top-level boolean expressions" in {
      val table = Table(
        ("sections", "booleanExprSubstitutions", "expected"),
        // Invalid: GreaterThan with Choice field + offset in top-level boolean expression
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "choiceComp",
                  Choice(
                    Radio,
                    NonEmptyList
                      .of(toSmartString("2001"), toSmartString("2002"))
                      .map(OptionData.IndexBased(_, None, None, None, None)),
                    Horizontal,
                    Nil,
                    None,
                    None,
                    noDivider,
                    None,
                    None,
                    false,
                    false,
                    None
                  ),
                  false
                )
              )
            )
          ),
          BooleanExprSubstitutions(
            Map(
              BooleanExprId("testBool") -> GreaterThan(
                DateCtx(
                  DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("choiceComp"))), yearOffset)
                ),
                Constant("2024-06-30")
              )
            )
          ),
          Invalid(
            "booleanExpressions.testBool: Form component 'choiceComp' used with date offset should be date type"
          )
        ),
        // Valid: GreaterThan with Date field + offset in top-level boolean expression
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("dateComp", Date(AnyDate, Offset(0), None), false)
              )
            )
          ),
          BooleanExprSubstitutions(
            Map(
              BooleanExprId("testBool") -> GreaterThan(
                DateCtx(
                  DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("dateComp"))), yearOffset)
                ),
                Constant("2024-06-30")
              )
            )
          ),
          Valid
        ),
        // Invalid: DateBefore with Choice field + offset in top-level boolean expression
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "choiceComp",
                  Choice(
                    Radio,
                    NonEmptyList
                      .of(toSmartString("2001"), toSmartString("2002"))
                      .map(OptionData.IndexBased(_, None, None, None, None)),
                    Horizontal,
                    Nil,
                    None,
                    None,
                    noDivider,
                    None,
                    None,
                    false,
                    false,
                    None
                  ),
                  false
                )
              )
            )
          ),
          BooleanExprSubstitutions(
            Map(
              BooleanExprId("testBool") -> DateBefore(
                DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("choiceComp"))), yearOffset),
                DateValueExpr(TodayDateExprValue)
              )
            )
          ),
          Invalid(
            "booleanExpressions.testBool: Form component 'choiceComp' used with date offset should be date type"
          )
        ),
        // Valid: DateAfter with Date field + offset in top-level boolean expression
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("dateComp", Date(AnyDate, Offset(0), None), false)
              )
            )
          ),
          BooleanExprSubstitutions(
            Map(
              BooleanExprId("testBool") -> DateAfter(
                DateExprWithOffset(DateFormCtxVar(FormCtx(FormComponentId("dateComp"))), yearOffset),
                DateValueExpr(TodayDateExprValue)
              )
            )
          ),
          Valid
        ),
        // Valid: No boolean expressions
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("textComp", Text(ShortText.default, ScopedExpr.normal(Value)), false)
              )
            )
          ),
          BooleanExprSubstitutions(Map.empty),
          Valid
        )
      )

      forAll(table) { (sections, booleanExprSubstitutions, expected) =>
        val formTemplate = mkFormTemplate(sections)
        FormTemplateValidator.validateDateExprWithOffsetInBooleanExprs(
          formTemplate,
          booleanExprSubstitutions
        ) shouldBe expected
      }
    }

    "validate non-date references used with date offsets in IncludeIf/ValidIf boolean expressions" in {
      val table = Table(
        ("sections", "expected"),
        // Invalid: DateBefore with Choice field + offset in component includeIf
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "choiceComp",
                  Choice(
                    Radio,
                    NonEmptyList
                      .of(toSmartString("2001"), toSmartString("2002"))
                      .map(OptionData.IndexBased(_, None, None, None, None)),
                    Horizontal,
                    Nil,
                    None,
                    None,
                    noDivider,
                    None,
                    None,
                    false,
                    false,
                    None
                  ),
                  false
                ),
                mkFormComponent("textComp", Text(ShortText.default, ScopedExpr.normal(Value)), false).copy(
                  includeIf = Some(
                    IncludeIf(
                      ScopedBooleanExpr.normal(
                        DateBefore(
                          DateExprWithOffset(
                            DateFormCtxVar(FormCtx(FormComponentId("choiceComp"))),
                            yearOffset
                          ),
                          DateValueExpr(TodayDateExprValue)
                        )
                      )
                    )
                  )
                )
              )
            )
          ),
          Invalid(
            "field textComp includeIf: Form component 'choiceComp' used with date offset should be date type"
          )
        ),
        // Valid: DateBefore with Date field + offset in component includeIf
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent("dateComp", Date(AnyDate, Offset(0), None), false),
                mkFormComponent("textComp", Text(ShortText.default, ScopedExpr.normal(Value)), false).copy(
                  includeIf = Some(
                    IncludeIf(
                      ScopedBooleanExpr.normal(
                        DateBefore(
                          DateExprWithOffset(
                            DateFormCtxVar(FormCtx(FormComponentId("dateComp"))),
                            yearOffset
                          ),
                          DateValueExpr(TodayDateExprValue)
                        )
                      )
                    )
                  )
                )
              )
            )
          ),
          Valid
        ),
        // Invalid: DateAfter with Choice field + offset in component validIf
        (
          List(
            mkSectionNonRepeatingPage(
              name = "page1",
              formComponents = List(
                mkFormComponent(
                  "choiceComp",
                  Choice(
                    Radio,
                    NonEmptyList
                      .of(toSmartString("2001"), toSmartString("2002"))
                      .map(OptionData.IndexBased(_, None, None, None, None)),
                    Horizontal,
                    Nil,
                    None,
                    None,
                    noDivider,
                    None,
                    None,
                    false,
                    false,
                    None
                  ),
                  false
                ),
                mkFormComponent("textComp", Text(ShortText.default, ScopedExpr.normal(Value)), false).copy(
                  validIf = Some(
                    ValidIf(
                      ScopedBooleanExpr.normal(
                        DateAfter(
                          DateExprWithOffset(
                            DateFormCtxVar(FormCtx(FormComponentId("choiceComp"))),
                            yearOffset
                          ),
                          DateValueExpr(TodayDateExprValue)
                        )
                      )
                    )
                  )
                )
              )
            )
          ),
          Invalid(
            "field textComp validIf: Form component 'choiceComp' used with date offset should be date type"
          )
        ),
        // Invalid: DateBefore with Choice field + offset in page includeIf
        (
          List(
            Section.NonRepeatingPage(
              Page(
                toSmartString("page1"),
                None,
                None,
                None,
                None,
                None,
                Some(
                  IncludeIf(
                    ScopedBooleanExpr.normal(
                      DateBefore(
                        DateExprWithOffset(
                          DateFormCtxVar(FormCtx(FormComponentId("choiceComp"))),
                          yearOffset
                        ),
                        DateValueExpr(TodayDateExprValue)
                      )
                    )
                  )
                ),
                List(
                  mkFormComponent(
                    "choiceComp",
                    Choice(
                      Radio,
                      NonEmptyList
                        .of(toSmartString("2001"), toSmartString("2002"))
                        .map(OptionData.IndexBased(_, None, None, None, None)),
                      Horizontal,
                      Nil,
                      None,
                      None,
                      noDivider,
                      None,
                      None,
                      false,
                      false,
                      None
                    ),
                    false
                  )
                ),
                None,
                None,
                None,
                None,
                None,
                None,
                None,
                None,
                None
              )
            )
          ),
          Invalid(
            "page includeIf: Form component 'choiceComp' used with date offset should be date type"
          )
        )
      )

      forAll(table) { (sections, expected) =>
        val formTemplate = mkFormTemplate(sections)
        FormTemplateValidator.validateDateExprWithOffsetInBooleanExprs(
          formTemplate,
          BooleanExprSubstitutions(Map.empty)
        ) shouldBe expected
      }
    }
  }

  "validateTypeAheadChoices" should {
    "validate TypeAhead choice constraints" in {
      val table = Table(
        ("choice", "expectedResult"),
        // Valid TypeAhead with ValueBased options only
        (
          Choice(
            TypeAhead,
            NonEmptyList.of(
              OptionData.ValueBased(
                toSmartString("Option 1"),
                None,
                None,
                None,
                OptionDataValue.StringBased("value1"),
                None,
                None
              )
            ),
            Vertical,
            List.empty,
            None,
            None,
            noDivider,
            None,
            None,
            false,
            false,
            None
          ),
          Valid
        ),
        // Invalid TypeAhead with IndexBased options
        (
          Choice(
            TypeAhead,
            NonEmptyList.of(
              OptionData.IndexBased(toSmartString("Option 1"), None, None, None, None)
            ),
            Vertical,
            List.empty,
            None,
            None,
            noDivider,
            None,
            None,
            false,
            false,
            None
          ),
          Invalid(
            "TypeAhead choice validation failed: dutyType. TypeAhead choices must use ValueBased options only"
          )
        ),
        // Invalid TypeAhead with Dynamic property
        (
          Choice(
            TypeAhead,
            NonEmptyList.of(
              OptionData.ValueBased(
                toSmartString("Option 1"),
                None,
                None,
                Some(Dynamic.ATLBased(FormComponentId("someId"))),
                OptionDataValue.StringBased("value1"),
                None,
                None
              )
            ),
            Vertical,
            List.empty,
            None,
            None,
            noDivider,
            None,
            None,
            false,
            false,
            None
          ),
          Invalid(
            "TypeAhead choice validation failed: dutyType. TypeAhead choices cannot use dynamic options"
          )
        ),
        // Valid non-TypeAhead choice (should pass validation)
        (
          Choice(
            Radio,
            NonEmptyList.of(
              OptionData.IndexBased(toSmartString("Option 1"), None, None, None, None)
            ),
            Vertical,
            List.empty,
            None,
            None,
            noDivider,
            None,
            None,
            false,
            false,
            None
          ),
          Valid
        )
      )

      forAll(table) { (choice, expectedResult) =>
        val formComponent = FormComponent(
          FormComponentId("dutyType"),
          choice,
          toSmartString("Select option"),
          false,
          None,
          None,
          None,
          validIf = None,
          mandatory = Mandatory.True,
          editable = true,
          submissible = true,
          derived = false,
          onlyShowOnSummary = false,
          None,
          None
        )
        val sections = List(mkSectionNonRepeatingPage(formComponents = List(formComponent)))
        val pages = SectionHelper.pages(sections)
        val result = FormTemplateValidator.validateTypeAheadChoices(pages)
        result shouldBe expectedResult
      }
    }
  }

  "validateTypeAheadKeyWordUsage" should {
    "validate keyWord usage constraints" in {
      val table = Table(
        ("choice", "expectedResult"),
        // Valid TypeAhead with keyWord
        (
          Choice(
            TypeAhead,
            NonEmptyList.of(
              OptionData.ValueBased(
                toSmartString("Option 1"),
                None,
                None,
                None,
                OptionDataValue.StringBased("value1"),
                None,
                Some(toSmartString("keyword1"))
              )
            ),
            Vertical,
            List.empty,
            None,
            None,
            noDivider,
            None,
            None,
            false,
            false,
            None
          ),
          Valid
        ),
        // Valid TypeAhead without keyWord
        (
          Choice(
            TypeAhead,
            NonEmptyList.of(
              OptionData.ValueBased(
                toSmartString("Option 1"),
                None,
                None,
                None,
                OptionDataValue.StringBased("value1"),
                None,
                None
              )
            ),
            Vertical,
            List.empty,
            None,
            None,
            noDivider,
            None,
            None,
            false,
            false,
            None
          ),
          Valid
        ),
        // Invalid non-TypeAhead with keyWord
        (
          Choice(
            Radio,
            NonEmptyList.of(
              OptionData.ValueBased(
                toSmartString("Option 1"),
                None,
                None,
                None,
                OptionDataValue.StringBased("value1"),
                None,
                Some(toSmartString("keyword1"))
              )
            ),
            Vertical,
            List.empty,
            None,
            None,
            noDivider,
            None,
            None,
            false,
            false,
            None
          ),
          Invalid(
            "keyWord property can only be used with TypeAhead choices: dutyType. keyWord property can only be used with TypeAhead choices. Found in options: 'Option 1' (keyWord: keyword1)"
          )
        ),
        // Invalid Checkbox with keyWord
        (
          Choice(
            Checkbox,
            NonEmptyList.of(
              OptionData.ValueBased(
                toSmartString("Option 1"),
                None,
                None,
                None,
                OptionDataValue.StringBased("value1"),
                None,
                Some(toSmartString("keyword1"))
              )
            ),
            Vertical,
            List.empty,
            None,
            None,
            noDivider,
            None,
            None,
            false,
            false,
            None
          ),
          Invalid(
            "keyWord property can only be used with TypeAhead choices: dutyType. keyWord property can only be used with TypeAhead choices. Found in options: 'Option 1' (keyWord: keyword1)"
          )
        ),
        // Valid non-TypeAhead without keyWord
        (
          Choice(
            Radio,
            NonEmptyList.of(
              OptionData.ValueBased(
                toSmartString("Option 1"),
                None,
                None,
                None,
                OptionDataValue.StringBased("value1"),
                None,
                None
              )
            ),
            Vertical,
            List.empty,
            None,
            None,
            noDivider,
            None,
            None,
            false,
            false,
            None
          ),
          Valid
        )
      )

      forAll(table) { (choice, expectedResult) =>
        val formComponent = FormComponent(
          FormComponentId("dutyType"),
          choice,
          toSmartString("Select option"),
          false,
          None,
          None,
          None,
          validIf = None,
          mandatory = Mandatory.True,
          editable = true,
          submissible = true,
          derived = false,
          onlyShowOnSummary = false,
          None,
          None
        )
        val sections = List(mkSectionNonRepeatingPage(formComponents = List(formComponent)))
        val pages = SectionHelper.pages(sections)
        val result = FormTemplateValidator.validateTypeAheadKeyWordUsage(pages)
        result shouldBe expectedResult
      }
    }
  }

  "validatePrintSection" should {
    "return Valid for non-DestinationPrint destinations" in {
      val formTemplate = mkFormTemplate(List(mkSectionNonRepeatingPage(formComponents = List(mkFormComponent("fc1")))))
      val result = FormTemplateValidator.validatePrintSection(formTemplate)
      result shouldBe Valid
    }

    "return Valid when DestinationPrint instructions contain no invalid paths" in {
      val formTemplate = mkFormTemplateWithPrintSection(toSmartString("Some clean instructions"))
      val result = FormTemplateValidator.validatePrintSection(formTemplate)
      result shouldBe Valid
    }

    "return Invalid when instructions contain manual printSection notificationPdf path" in {
      val formTemplate = mkFormTemplateWithPrintSection(
        toSmartString("Click here /submissions/printSection/notificationPdf/ to download")
      )
      val result = FormTemplateValidator.validatePrintSection(formTemplate)
      result shouldBe Invalid(
        "`/submissions/printSection/notificationPdf/${form.id}` is invalid. Please use `link.printSectionNotificationPdf` instead"
      )
    }

    "return Invalid when instructions contain manual printSectionPdf path" in {
      val formTemplate = mkFormTemplateWithPrintSection(
        toSmartString("Click here /submissions/printSection/pdf/ to download")
      )
      val result = FormTemplateValidator.validatePrintSection(formTemplate)
      result shouldBe Invalid(
        "`/submissions/printSection/pdf/${form.id}` is invalid. Please use `link.printSectionPdf` instead"
      )
    }

    "return Invalid when instructions contain manual summary path" in {
      val formTemplate = mkFormTemplateWithPrintSection(
        toSmartString("Click here /submissions/summary/ to view")
      )
      val result = FormTemplateValidator.validatePrintSection(formTemplate)
      result shouldBe Invalid(
        "`/submissions/summary/${form.id}` is invalid. Please use `link.summaryPage` instead"
      )
    }

    "return Invalid when instructions contain both manual paths" in {
      val instructions = SmartString(
        LocalisedString(
          Map(
            LangADT.En -> "/submissions/printSection/notificationPdf/ and /submissions/summary/ and /submissions/printSection/pdf/"
          )
        ),
        Nil
      )
      val formTemplate = mkFormTemplateWithPrintSection(instructions)
      val result = FormTemplateValidator.validatePrintSection(formTemplate)
      result shouldBe Invalid(
        "`/submissions/printSection/notificationPdf/${form.id}` is invalid. Please use `link.printSectionNotificationPdf` instead"
      )
    }
  }

  private def mkFormTemplateWithPrintSection(instructions: SmartString): FormTemplate = {
    val printPage = PrintSection.Page(toSmartString("Print Title"), instructions)
    val printPdf = PrintSection.Pdf(toSmartString("Header"), toSmartString("Footer"))
    val destinations = Destinations.DestinationPrint(printPage, printPdf, None)
    mkFormTemplate(List(mkSectionNonRepeatingPage(formComponents = List(mkFormComponent("fc1")))))
      .copy(destinations = destinations)
  }

  def mkHmrcTaxRatesDataRetrieve(
    id: String,
    codeOpt: Option[String] = None,
    dateOpt: Option[String] = None
  ): Option[DataRetrieve] = {
    val code = codeOpt.getOrElse("'FRS20'")
    val date = dateOpt.getOrElse("${TODAY}")
    val dataRetrieve =
      s"""
         |{
         |  "type": "hmrcTaxRates",
         |  "id": "$id",
         |  "parameters": {
         |    "regime": "$${'VATFRS'}",
         |    "code": "$code",
         |    "date": "$date"
         |  }
         |}
         |""".stripMargin

    val dr: Opt[DataRetrieve] = DataRetrieveDefinitions.read(Json.parse(dataRetrieve))
    dr.fold(e => JsError(e.error), r => JsSuccess(r)).asOpt
  }

  def mkPersonalBankAccountExistenceDataRetrieve(
    id: String,
    maybeMaxFailed: Option[Int] = None,
    maybeFailureReset: Option[Int] = None,
    callOnNoChange: Boolean = false,
    maybeFirstNameExpression: Option[String] = None
  ): Option[DataRetrieve] = {
    val maxFailedAttempts = maybeMaxFailed.fold("")(i => s""""maxFailedAttempts": $i,""")
    val failureReset = maybeFailureReset.fold("")(i => s""""failureCountResetMinutes": $i,""")
    val firstNameExpr = maybeFirstNameExpression.fold(""""firstName": "${accountFirstName}",""") { expr =>
      s"""
         |"firstName": "$expr",
         |""".stripMargin
    }
    val dataRetrieve =
      s"""
         |{
         |  "type": "personalBankAccountExistence",
         |  "id": "$id",
         |  $maxFailedAttempts
         |  $failureReset
         |  "callOnNoChange": $callOnNoChange,
         |  "parameters": {
         |    "sortCode": "$${sortCodePersonal}",
         |    "accountNumber": "$${accountNumberPersonal}",
         |    $firstNameExpr
         |    "lastName": "$${accountLastName}"
         |  }
         |}
         |""".stripMargin

    val dr: Opt[DataRetrieve] = DataRetrieveDefinitions.read(Json.parse(dataRetrieve))
    dr.fold(e => JsError(e.error), r => JsSuccess(r)).asOpt
  }

  private def getChoiceComponentWithStringBasedValues(stringValue: String, isCheckbox: Boolean = false): FormComponent =
    FormComponent(
      FormComponentId("dutyType"),
      Choice(
        if (isCheckbox) Checkbox else Radio,
        NonEmptyList.of(
          OptionData
            .ValueBased(
              toSmartString("Yes", "Iawn"),
              None,
              None,
              None,
              OptionDataValue.StringBased(stringValue),
              None,
              None
            ),
          OptionData
            .ValueBased(toSmartString("No", "Na"), None, None, None, OptionDataValue.StringBased("bar"), None, None)
        ),
        if (isCheckbox) Vertical else Horizontal,
        List.empty[Int],
        None,
        None,
        divider,
        None,
        None,
        false,
        false,
        None
      ),
      toSmartString("Select the tax type"),
      false,
      None,
      None,
      None,
      validIf = None,
      mandatory = Mandatory.True,
      editable = true,
      submissible = true,
      derived = false,
      onlyShowOnSummary = false,
      None,
      Some(List(SummariseGroupAsGrid))
    )

  private def mkChoiceWithDynamicDrOptions() =
    FormComponent(
      FormComponentId("choiceDrOptions"),
      Choice(
        Radio,
        mkChoiceOptionsDynamicDr(),
        Vertical,
        List.empty[Int],
        None,
        None,
        divider,
        None,
        None,
        true,
        false,
        None
      ),
      toSmartString("Nothing"),
      false,
      None,
      None,
      None,
      validIf = None,
      mandatory = Mandatory.True,
      editable = true,
      submissible = true,
      derived = false,
      onlyShowOnSummary = false,
      None,
      Some(List(SummariseGroupAsGrid))
    )

  private def mkChoiceOptionsDynamicDr() =
    NonEmptyList.of(
      OptionData.ValueBased(
        label = toSmartString("label"),
        hint = None,
        includeIf = None,
        value = OptionDataValue.StringBased("EMP"),
        dynamic = Option(
          Dynamic.DataRetrieveBased(
            ScopedExpr.normal(
              IndexOfDataRetrieveCtx(
                DataRetrieveCtx(DataRetrieveId("dataRetrieveId"), DataRetrieve.Attribute("employerName")),
                Constant("0")
              )
            )
          )
        ),
        summaryValue = None,
        keyWord = None
      )
    )
}
