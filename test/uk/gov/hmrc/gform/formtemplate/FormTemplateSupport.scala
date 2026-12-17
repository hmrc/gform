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
import uk.gov.hmrc.gform.Helpers.toSmartString
import uk.gov.hmrc.gform.sharedmodel.{ DataRetrieve, ExampleData, LocalisedString, SmartString }
import uk.gov.hmrc.gform.sharedmodel.formtemplate._

trait FormTemplateSupport {

  val yesNoLocalisedStrings =
    NonEmptyList.of(toSmartString("Yes"), toSmartString("No")).map(OptionData.IndexBased(_, None, None, None, None))

  private val divider = toSmartString("or", "neu")

  val addAnotherQuestion =
    mkFormComponent(
      "addAnother",
      Choice(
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
      ),
      false
    )

  def mkFormTemplate(
    sections: List[Section],
    emailParameters: Option[NonEmptyList[EmailParameter]] = None
  ): FormTemplate = {
    val formTemplate =
      ExampleData.formTemplate.copy(formKind = FormKind.Classic(sections), emailParameters = emailParameters)
    formTemplate
  }

  def mkSectionNonRepeatingPage(formComponent: FormComponent): Section.NonRepeatingPage =
    mkSectionNonRepeatingPage(formComponents = List(formComponent))

  def mkSectionNonRepeatingPage(
    name: String = "Some Page",
    formComponents: List[FormComponent],
    instruction: Option[Instruction] = None,
    pageId: Option[PageId] = None,
    dataRetrieve: Option[DataRetrieve] = None,
    confirmation: Option[Confirmation] = None
  ) = {
    val dataRetrieves = dataRetrieve.map(dr => NonEmptyList.of(dr))
    Section.NonRepeatingPage(
      Page(
        toSmartString(name),
        pageId,
        None,
        None,
        None,
        None,
        None,
        formComponents,
        None,
        None,
        instruction,
        None,
        dataRetrieves,
        confirmation,
        None,
        None,
        None
      )
    )
  }

  def mkFormComponent(id: String, expr: Expr) =
    FormComponent(
      FormComponentId(id),
      Text(ShortText.default, ScopedExpr.normal(expr)),
      toSmartString(id),
      false,
      None,
      None,
      None,
      None,
      Mandatory.True,
      false,
      true,
      false,
      false,
      None,
      None
    )

  def mkFormComponent(id: String, ct: ComponentType, editable: Boolean) =
    FormComponent(
      FormComponentId(id),
      ct,
      toSmartString(id),
      false,
      None,
      None,
      None,
      None,
      Mandatory.True,
      editable,
      true,
      false,
      false,
      None,
      None
    )

  def mkFormComponent(id: String, ct: ComponentType, pagesToRevisit: List[PageId]) =
    FormComponent(
      FormComponentId(id),
      ct,
      toSmartString(id),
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
      pageIdsToDisplayOnChange = Some(pagesToRevisit)
    )

  def mkFormComponent(id: String, ct: ComponentType, label: SmartString) =
    FormComponent(
      FormComponentId(id),
      ct,
      label,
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
      None
    )

  def mkFormComponent(id: String, instruction: Option[Instruction] = None) =
    FormComponent(
      FormComponentId(id),
      Text(ShortText.default, ScopedExpr.normal(Value)),
      toSmartString(id),
      false,
      None,
      None,
      None,
      None,
      Mandatory.True,
      false,
      true,
      false,
      false,
      None,
      None,
      Nil,
      instruction
    )

  def mkFormComponentWithLabelSize(id: String, ct: ComponentType, labelSize: Option[LabelSize]) =
    FormComponent(
      FormComponentId(id),
      ct,
      toSmartString(id),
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
      Nil,
      None,
      labelSize
    )

  def mkFormComponentWithErrorMessage(id: String, errorMessage: Option[SmartString] = None) =
    FormComponent(
      FormComponentId(id),
      Text(ShortText.default, ScopedExpr.normal(Value)),
      toSmartString(id),
      false,
      None,
      None,
      None,
      None,
      Mandatory.True,
      false,
      true,
      false,
      false,
      errorMessage,
      None,
      Nil,
      None
    )

  def mkFormComponentWithNotPII(id: String, notPII: Boolean = false) =
    FormComponent(
      FormComponentId(id),
      Text(ShortText.default, ScopedExpr.normal(Value)),
      toSmartString(id),
      false,
      None,
      None,
      None,
      None,
      Mandatory.True,
      false,
      true,
      false,
      false,
      None,
      None,
      Nil,
      None,
      None,
      None,
      None,
      None,
      notPII
    )

  def mkFormComponentWithValidators(id: String, validators: List[FormComponentValidator] = Nil) =
    FormComponent(
      FormComponentId(id),
      Text(ShortText.default, ScopedExpr.normal(Value)),
      toSmartString(id),
      false,
      None,
      None,
      None,
      None,
      Mandatory.True,
      false,
      true,
      false,
      false,
      None,
      None,
      validators,
      None,
      None
    )

  def mkSection(name: String, formComponents: List[FormComponent], instruction: Option[Instruction]) =
    Section.NonRepeatingPage(
      Page(
        toSmartString(name),
        None,
        None,
        None,
        None,
        None,
        None,
        formComponents,
        None,
        None,
        instruction,
        None,
        None,
        None,
        None,
        None,
        None
      )
    )

  def mkSectionRepeatingPage(
    name: String = "Some Repeating Page",
    formComponents: List[FormComponent],
    pageId: Option[PageId] = None
  ) =
    Section.RepeatingPage(
      Page(
        toSmartString(name),
        pageId,
        None,
        None,
        None,
        None,
        None,
        formComponents,
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        None
      ),
      ScopedExpr.normal(Constant("2"))
    )

  def mkAddToList(
    name: String,
    pages: NonEmptyList[Page],
    defaultPage: Option[Page] = None,
    addAnotherQuestion: FormComponent = addAnotherQuestion,
    pageIdToDisplayAfterRemove: Option[PageId] = None,
    repeatsUntil: Option[IncludeIf] = None,
    repeatsWhile: Option[IncludeIf] = None
  ) =
    Section.AddToList(
      toSmartString(name),
      None,
      Some(toSmartString(name)),
      AtlDescription.SmartStringBased(toSmartString(name)),
      toSmartString(name),
      toSmartString(name),
      toSmartString(name),
      None,
      pages,
      repeatsUntil,
      repeatsWhile,
      None,
      None,
      addAnotherQuestion,
      None,
      None,
      None,
      None,
      None,
      defaultPage,
      pageIdToDisplayAfterRemove = pageIdToDisplayAfterRemove,
      displayWidth = None,
      removePageContent = None
    )

  def mkInfoMessageComponent(
    id: String,
    infoText: String,
    summaryValue: Option[SmartString] = None,
    label: SmartString = SmartString(LocalisedString(Map()), List()),
    infoType: Option[InfoType] = None
  ): FormComponent =
    FormComponent(
      FormComponentId(id),
      InformationMessage(
        infoType.getOrElse(NoFormat),
        toSmartString(infoText),
        summaryValue
      ),
      label,
      false,
      None,
      None,
      None,
      None,
      Mandatory.True,
      false,
      false,
      false,
      false,
      None,
      None
    )

  def mkTableComponent(id: String): FormComponent =
    FormComponent(
      FormComponentId(id),
      TableComp(
        header = List(TableHeaderCell(toSmartString("Header"), None)),
        rows = Nil,
        summaryValue = toSmartString("Summary"),
        caption = None,
        captionClasses = "",
        classes = "",
        firstCellIsHeader = false
      ),
      toSmartString(id),
      false,
      None,
      None,
      None,
      None,
      Mandatory.True,
      false,
      false,
      false,
      false,
      None,
      None
    )

  def mkMiniSummaryListComponent(id: String): FormComponent =
    FormComponent(
      FormComponentId(id),
      MiniSummaryList(
        rows = Nil,
        displayInSummary = DisplayInSummary(ScopedBooleanExpr.normal(IsTrue)),
        keyDisplayWidth = None
      ),
      toSmartString(id),
      false,
      None,
      None,
      None,
      None,
      Mandatory.True,
      false,
      false,
      false,
      false,
      None,
      None
    )

}
