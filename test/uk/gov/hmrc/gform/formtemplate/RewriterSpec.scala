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
import munit.FunSuite
import uk.gov.hmrc.gform.Helpers.toSmartString
import uk.gov.hmrc.gform.exceptions.UnexpectedState
import uk.gov.hmrc.gform.sharedmodel.formtemplate.Section.NonRepeatingPage
import uk.gov.hmrc.gform.sharedmodel.formtemplate._
import uk.gov.hmrc.gform.sharedmodel.{ ExampleData, LangADT, LocalisedString, SmartString }

import scala.concurrent.Future

class RewriterSpec extends FunSuite with FormTemplateSupport with RewriterSupport {

  private val divider = toSmartString("or", "neu")

  val rewriter = new Rewriter {}

  test("Rewrite includeIf when Equals refers to Choice component") {

    val choice = Choice(
      YesNo,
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
    )

    val fcChoice = mkFormComponent("a", choice, false)
    val fcText = mkFormComponent("b", Value)

    val fcTextWithIncludeIf =
      fcText.copy(includeIf =
        Some(IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("a")), Constant("1")))))
      )

    val fcTextExpected =
      fcText.copy(includeIf =
        Some(IncludeIf(ScopedBooleanExpr.normal(Contains(FormCtx(FormComponentId("a")), Constant("1")))))
      )

    val sections = List(
      mkSectionNonRepeatingPage(fcChoice),
      mkSectionNonRepeatingPage(fcTextWithIncludeIf)
    )

    val expected = mkSectionNonRepeatingPage(fcTextExpected)

    val formTemplate: FormTemplate = mkFormTemplate(sections)
    val obtainedF: Future[Either[UnexpectedState, FormTemplate]] = rewriter.rewrite(formTemplate).value

    obtainedF.map { obtained =>
      assertEquals(obtained.map(_.formKind.allSections(1)), Right(expected))
    }
  }

  private val fcA = FormCtx(FormComponentId("a"))

  test("Rewrite page validators when Equals refers to a choice component") {
    val choice =
      Choice(YesNo, yesNoLocalisedStrings, Horizontal, Nil, None, None, divider, None, None, false, false, None)
    val section = mkSectionNonRepeatingPage(mkFormComponent("a", choice, false))
    val validator = PageValidator(
      ValidIf(ScopedBooleanExpr.normal(Equals(fcA, Constant("1")))),
      NonEmptyList.of(FormComponentId("a"), FormComponentId("b")),
      toSmartString("Aria label"),
      toSmartString("Check both answers")
    )
    val withValidator = section.copy(page =
      section.page.copy(
        fields = section.page.fields :+ mkFormComponent("b", Value),
        validators = Some(NonEmptyList.one(validator))
      )
    )
    val template = mkFormTemplate(List(withValidator))
    val expected = withValidator.copy(page =
      withValidator.page.copy(validators =
        Some(
          NonEmptyList.one(validator.copy(validIf = ValidIf(ScopedBooleanExpr.normal(Contains(fcA, Constant("1"))))))
        )
      )
    )

    rewriter
      .rewrite(template)
      .value
      .map(obtained => assertEquals(obtained.map(_.formKind.allSections.head), Right(expected)))
  }

  private val invalidIfElseTable: List[(IfElse, String)] = List(
    (
      IfElse(Equals(fcA, Constant("1")), Constant("foo"), Constant("bar")),
      "Operator '=' in combination with a choice component cannot be used in if-then-else expression. Use 'contains' operator instead. This is expression triggering this error: Equals(FormCtx(a),Constant(1))"
    ),
    (
      IfElse(
        Contains(fcA, Constant("0")),
        IfElse(Equals(fcA, Constant("1")), Constant("A"), Constant("B")),
        Constant("C")
      ),
      "Operator '=' in combination with a choice component cannot be used in if-then-else expression. Use 'contains' operator instead. This is expression triggering this error: Equals(FormCtx(a),Constant(1))"
    ),
    (
      IfElse(
        Contains(fcA, Constant("0")),
        IfElse(Contains(fcA, Constant("2")), Constant("A"), Constant("B")),
        Constant("C")
      ),
      "Expression 'a contains 2' has wrong index 2. Choice a has only 2 elements. Use index from 0 to 1"
    )
  )

  invalidIfElseTable.foreach { case (ifElse, expectedError) =>
    test("Detect if-then-else expression which has wrong Equals or Contains usage in " + ifElse) {

      val choice = Choice(
        YesNo,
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
      )

      val fcChoice = mkFormComponent("a", choice, false)
      val fcTextGenesis = mkFormComponent("b", Value)

      val label =
        SmartString(
          LocalisedString(Map(LangADT.En -> "{0}")),
          List(ScopedExpr.normal(ifElse))
        )

      val fcText = fcTextGenesis.copy(label = label)

      val sections = List(
        mkSectionNonRepeatingPage(fcChoice),
        mkSectionNonRepeatingPage(fcText)
      )

      val formTemplate: FormTemplate = mkFormTemplate(sections)
      val obtainedF: Future[Either[UnexpectedState, FormTemplate]] = rewriter.rewrite(formTemplate).value

      obtainedF.map { obtained =>
        assertEquals(
          obtained.map(_.formKind.allSections(1)),
          Left(UnexpectedState(expectedError))
        )
      }
    }
  }

  val captionTable = List(
    (
      Some(SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English task caption")), Nil)),
      None,
      None
    ),
    (
      Some(SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English task caption")), Nil)),
      Some(SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English page caption 1")), Nil)),
      None
    ),
    (
      Some(SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English task caption")), Nil)),
      Some(SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English page caption 1")), Nil)),
      Some(SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English page caption 2")), Nil))
    )
  )

  val taskCaptionTestNamesTable = List(
    "Task captions are propagated through all its sections when none of them have captions",
    "Task captions are propagated through only its sections that do not have captions",
    "Task captions are not propagated when all its sections have captions"
  )

  def generateRewrittenFormTemplate(
    section1: Section,
    section2: Section,
    taskCaption: Option[SmartString]
  ): Future[Either[UnexpectedState, FormTemplate]] = {
    val taskTitle1 = SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English task title 1")), Nil)
    val task1 = Task(
      id = None,
      title = taskTitle1,
      sections = NonEmptyList(section1, List(section2)),
      caption = taskCaption,
      summarySection = None,
      declarationSection = None,
      includeIf = None,
      startIf = None,
      notRequiredIf = None,
      hint = None
    )

    val taskSectionTitle1 =
      SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English task section title 1")), Nil)
    val taskSection1 = TaskSection(
      title = taskSectionTitle1,
      tasks = NonEmptyList(task1, Nil)
    )

    val sections: NonEmptyList[TaskSection] = NonEmptyList(taskSection1, Nil)

    val formTemplate = ExampleData.formTemplate.copy(formKind = FormKind.TaskList(sections), emailParameters = None)

    rewriter.rewrite(formTemplate).value
  }

  captionTable.zip(taskCaptionTestNamesTable).foreach { case ((taskCaption, pageCaption1, pageCaption2), testName) =>
    val pageTitle1 = SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English page title 1")), Nil)
    val page1 = simplePage.copy(title = pageTitle1, caption = pageCaption1)

    val pageTitle2 = SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English page title 2")), Nil)
    val page2 = simplePage.copy(title = pageTitle2, caption = pageCaption2)

    val allTests = List(
      (mkTaskListNonRepeatingPages(page1, page2, taskCaption), "only NonRepeatingPages"),
      (mkTaskListRepeatingPages(page1, page2, taskCaption), "only RepeatingPages"),
      (mkTaskListAddToList(page1, page2), "not for AddToList"),
      (
        mkTaskListNonRepeatingPageAndRepeatingPage(page1, page2, taskCaption),
        "for a mix of NonRepeatingPages and RepeatingPages"
      ),
      (
        mkTaskListNonRepeatingPageAndAddToList(page1, page2, taskCaption),
        "for a NonRepeatingPage but not an AddToList"
      ),
      (mkTaskListRepeatingPageAndAddToList(page1, page2, taskCaption), "for a RepeatingPage but not an AddToList")
    )

    allTests.foreach { case ((section1, section2, expectedSections), testDescription) =>
      test(testName + " - " + testDescription) {
        val obtainedF: Future[Either[UnexpectedState, FormTemplate]] =
          generateRewrittenFormTemplate(section1, section2, taskCaption)

        obtainedF.map { obtained =>
          obtained.map(_.formKind.allSections.zipAll(expectedSections, None, None).foreach {
            case (section, expectedSection) => assertEquals(section, expectedSection)
          })
        }
      }
    }
  }

  val atlCaptionTestNamesTable = List(
    "Add to list captions are propagated through all its pages when none of them have captions, excluding the default page",
    "Add to list captions are propagated through only its pages that do not have captions, excluding the default page",
    "Add to list captions are not propagated when all its pages have captions, excluding the default page"
  )

  captionTable.zip(atlCaptionTestNamesTable).foreach { case ((atlCaption, pageCaption1, pageCaption2), testName) =>
    test(testName) {
      val pageTitle1 = SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English page title 1")), Nil)
      val page1 = simplePage.copy(title = pageTitle1, caption = pageCaption1)

      val pageTitle2 = SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English page title 2")), Nil)
      val page2 = simplePage.copy(title = pageTitle2, caption = pageCaption2)

      val defaultPageTitle = SmartString(localised = LocalisedString(m = Map(LangADT.En -> "Default page title")), Nil)
      val defaultPageCaption =
        SmartString(localised = LocalisedString(m = Map(LangADT.En -> "Default page caption")), Nil)
      val defaultPage = simplePage.copy(title = defaultPageTitle, caption = Some(defaultPageCaption))

      val section1 =
        mkDefaultAtl(NonEmptyList(page1, List(page2))).copy(caption = atlCaption, defaultPage = Some(defaultPage))

      val expectedSections: List[Page] =
        List(
          page1.copy(caption = pageCaption1.orElse(atlCaption)),
          page2.copy(caption = pageCaption2.orElse(atlCaption))
        )
      val expectedAtl = List(
        section1.copy(pages = NonEmptyList.fromListUnsafe(expectedSections), defaultPage = Some(defaultPage))
      )

      val formTemplate =
        ExampleData.formTemplate.copy(formKind = FormKind.Classic(List(section1)), emailParameters = None)

      val obtainedF: Future[Either[UnexpectedState, FormTemplate]] = rewriter.rewrite(formTemplate).value

      obtainedF.map { obtained =>
        obtained.map(_.formKind.allSections.zipAll(expectedAtl, None, None).foreach { case (section, expectedSection) =>
          assertEquals(section, expectedSection)
        })
      }
    }
  }

  test("Rewrite includeIfs, validIfs, continueIfs, fileUploads & redirects when overrides set") {
    val overrides = Some(
      Overrides(
        disableUploads = Some(true),
        disableValidIfs = Some(true),
        disableIncludeIfs = Some(true),
        disableContinueIfs = Some(true),
        disableRedirects = Some(true)
      )
    )

    val falseExpr = Equals(Constant("0"), Constant("1"))
    val falseIncludeIf = Some(IncludeIf(ScopedBooleanExpr.normal(falseExpr)))
    val falseValidIf = Some(ValidIf(ScopedBooleanExpr.normal(falseExpr)))
    val redirects = Some(
      NonEmptyList(
        RedirectCtx(
          IncludeIf(ScopedBooleanExpr.normal(IsTrue)),
          SmartString(localised = LocalisedString(m = Map(LangADT.En -> "http://so.me/url")), Nil)
        ),
        Nil
      )
    )

    val pageTitle1 = SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English page title 1")), Nil)
    val page1 = simplePage.copy(
      title = pageTitle1,
      fields = List(mkFormComponent("fc1", FileUpload(None, None), editable = true).copy(mandatory = Mandatory.True)),
      includeIf = falseIncludeIf,
      continueIf = Some(ContinueIf(ScopedBooleanExpr.normal(IsFalse))),
      redirects = redirects
    )

    val pageValidator = PageValidator(
      ValidIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fc2")), Constant("1")))),
      NonEmptyList.of(FormComponentId("fc2"), FormComponentId("fc2")),
      toSmartString("Aria label"),
      toSmartString("Check both answers")
    )
    val pageTitle2 = SmartString(localised = LocalisedString(m = Map(LangADT.En -> "English page title 2")), Nil)
    val page2 = simplePage.copy(
      title = pageTitle2,
      fields = List(
        mkFormComponent("fc2", Value).copy(
          includeIf = falseIncludeIf,
          validIf = falseValidIf,
          validators = List(
            FormComponentValidator(
              falseValidIf.value,
              SmartString(localised = LocalisedString(m = Map(LangADT.En -> "Invalid reason 1")), Nil)
            ),
            FormComponentValidator(
              falseValidIf.value,
              SmartString(localised = LocalisedString(m = Map(LangADT.En -> "Invalid reason 2")), Nil)
            )
          )
        )
      ),
      validators = Some(NonEmptyList.one(pageValidator))
    )

    val formTemplate = mkFormTemplate(
      List(
        NonRepeatingPage(page1),
        NonRepeatingPage(page2)
      )
    ).copy(overrides = overrides)

    val obtainedF: Future[Either[UnexpectedState, FormTemplate]] = rewriter.rewrite(formTemplate).value

    obtainedF.map(_.map { formTemplate =>
      val firstPage = formTemplate.formKind.allSections.head.page()
      val secondPage = formTemplate.formKind.allSections(1).page()

      assertEquals(firstPage.includeIf, None)
      assertEquals(firstPage.continueIf, None)
      assertEquals(firstPage.redirects, None)
      assertEquals(firstPage.fields.head.mandatory, Mandatory.False)
      assertEquals(secondPage.fields.head.includeIf, None)
      assertEquals(secondPage.fields.head.validIf, None)
      secondPage.validators.map(validators =>
        validators.map(validator => assertEquals(validator.validIf, ValidIf(ScopedBooleanExpr.normal(IsTrue))))
      )
      secondPage.fields.head.validators.map(validator =>
        assertEquals(validator.validIf, ValidIf(ScopedBooleanExpr.normal(IsTrue)))
      )
    })
  }
}
