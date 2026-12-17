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
import uk.gov.hmrc.gform.sharedmodel.{ DataRetrieve, SmartString }
import uk.gov.hmrc.gform.sharedmodel.formtemplate._

/** Marks every Scoped expression inside of Section.AddToList with ExprScope.InAddToList(addAnotherQuestion.id).
  * All other expressions are left untouched (they are ExprScope.Normal since parsing).
  */
object ExprScopeMarker {

  def mark(formTemplate: FormTemplate): FormTemplate =
    formTemplate.copy(
      formKind = formTemplate.formKind.fold[FormKind](classic =>
        classic.copy(sections = classic.sections.map(markSection))
      )(taskList =>
        taskList.copy(
          sections = taskList.sections.map(taskSection =>
            taskSection.copy(
              tasks = taskSection.tasks.map(task => task.copy(sections = task.sections.map(markSection)))
            )
          )
        )
      )
    )

  private def markSection(section: Section): Section =
    section match {
      case atl: Section.AddToList => new Marker(ExprScope.InAddToList(AddToListId(atl.addAnotherQuestion.id))).atl(atl)
      case otherwise              => otherwise
    }

  private class Marker(scope: ExprScope) {

    private def ss(s: SmartString): SmartString = s.updateScope(scope)
    private def ssO(s: Option[SmartString]): Option[SmartString] = s.map(ss)
    private def expr(e: ScopedExpr): ScopedExpr = e.withScope(scope)
    private def exprO(e: Option[ScopedExpr]): Option[ScopedExpr] = e.map(expr)

    private def includeIf(i: IncludeIf): IncludeIf = i.copy(booleanExpr = i.booleanExpr.withScope(scope))
    private def includeIfO(i: Option[IncludeIf]): Option[IncludeIf] = i.map(includeIf)
    private def validIf(v: ValidIf): ValidIf = v.copy(booleanExpr = v.booleanExpr.withScope(scope))
    private def mandatory(m: Mandatory): Mandatory = m.copy(booleanExpr = m.booleanExpr.withScope(scope))
    private def removeItemIfO(r: Option[RemoveItemIf]): Option[RemoveItemIf] =
      r.map(i => i.copy(booleanExpr = i.booleanExpr.withScope(scope)))
    private def continueIfO(c: Option[ContinueIf]): Option[ContinueIf] =
      c.map(i => i.copy(booleanExpression = i.booleanExpression.withScope(scope)))
    private def displayInSummary(d: DisplayInSummary): DisplayInSummary =
      d.copy(booleanExpression = d.booleanExpression.withScope(scope))

    private def instructionO(i: Option[Instruction]): Option[Instruction] = i.map(x => x.copy(name = ssO(x.name)))

    private def dynamicO(d: Option[Dynamic]): Option[Dynamic] = d.map {
      case Dynamic.DataRetrieveBased(e) => Dynamic.DataRetrieveBased(expr(e))
      case other                        => other
    }

    private def selectionCriteria(sc: SelectionCriteria): SelectionCriteria = sc.copy(value = sc.value match {
      case v: SelectionCriteriaValue.SelectionCriteriaExpr      => v.copy(expr = expr(v.expr))
      case v: SelectionCriteriaValue.SelectionCriteriaReference => v.copy(expr = expr(v.expr))
      case other                                                => other
    })

    private def optionData(o: OptionData): OptionData = o match {
      case i: OptionData.IndexBased =>
        i.copy(
          label = ss(i.label),
          hint = ssO(i.hint),
          includeIf = includeIfO(i.includeIf),
          dynamic = dynamicO(i.dynamic),
          summaryValue = ssO(i.summaryValue)
        )
      case v: OptionData.ValueBased =>
        v.copy(
          label = ss(v.label),
          hint = ssO(v.hint),
          includeIf = includeIfO(v.includeIf),
          dynamic = dynamicO(v.dynamic),
          value = v.value match {
            case e: OptionDataValue.ExprBased => e.copy(expr = expr(e.expr))
            case other                        => other
          },
          summaryValue = ssO(v.summaryValue),
          keyWord = ssO(v.keyWord)
        )
    }

    private def miniSummaryRow(row: MiniSummaryRow): MiniSummaryRow = row match {
      case r: MiniSummaryRow.ValueRow =>
        r.copy(
          key = ssO(r.key),
          value = r.value match {
            case e: MiniSummaryListValue.AnyExpr   => e.copy(expr = expr(e.expr))
            case r: MiniSummaryListValue.Reference => r
          },
          includeIf = includeIfO(r.includeIf)
        )
      case r: MiniSummaryRow.SmartStringRow =>
        r.copy(key = ssO(r.key), value = ss(r.value), includeIf = includeIfO(r.includeIf))
      case r: MiniSummaryRow.HeaderRow => r.copy(header = ss(r.header))
      case r: MiniSummaryRow.ATLRow    => r.copy(includeIf = includeIfO(r.includeIf), rows = r.rows.map(miniSummaryRow))
    }

    private def componentType(ct: ComponentType): ComponentType = ct match {
      case t: Text     => t.copy(value = expr(t.value), prefix = ssO(t.prefix), suffix = ssO(t.suffix))
      case t: TextArea => t.copy(value = expr(t.value))
      case t: Address  => t.copy(value = exprO(t.value))
      case t: OverseasAddress =>
        t.copy(value = exprO(t.value), selectionCriteria = t.selectionCriteria.map(_.map(selectionCriteria)))
      case t: PostcodeLookup =>
        t.copy(
          chooseAddressLabel = ssO(t.chooseAddressLabel),
          confirmAddressLabel = ssO(t.confirmAddressLabel),
          enterAddressLabel = ssO(t.enterAddressLabel)
        )
      case t: Choice =>
        t.copy(
          options = t.options.map(optionData),
          optionHelpText = t.optionHelpText.map(_.map(ss)),
          dividerText = ss(t.dividerText),
          whenOnlyOneChoiceRemains = t.whenOnlyOneChoiceRemains.map(formComponent)
        )
      case t: RevealingChoice =>
        t.copy(options =
          t.options.map(o =>
            o.copy(choice = optionData(o.choice), revealingFields = o.revealingFields.map(formComponent))
          )
        )
      case t: HmrcTaxPeriod => t.copy(idNumber = expr(t.idNumber))
      case t: Group =>
        t.copy(
          fields = t.fields.map(formComponent),
          repeatLabel = ssO(t.repeatLabel),
          repeatAddAnotherText = ssO(t.repeatAddAnotherText)
        )
      case t: InformationMessage => t.copy(infoText = ss(t.infoText), summaryValue = ssO(t.summaryValue))
      case t: MultiFileUpload =>
        t.copy(
          hint = ssO(t.hint),
          uploadAnotherLabel = ssO(t.uploadAnotherLabel),
          continueText = ssO(t.continueText),
          minFiles = exprO(t.minFiles),
          maxFiles = exprO(t.maxFiles)
        )
      case t: MiniSummaryList =>
        t.copy(rows = t.rows.map(miniSummaryRow), displayInSummary = displayInSummary(t.displayInSummary))
      case t: TableComp =>
        t.copy(
          header = t.header.map(h => h.copy(label = ss(h.label))),
          rows = t.rows.map(r =>
            r.copy(
              values = r.values.map(v => v.copy(value = ss(v.value))),
              includeIf = includeIfO(r.includeIf)
            )
          ),
          summaryValue = ss(t.summaryValue)
        )
      case t: Button     => t.copy(reference = expr(t.reference), amountInPence = expr(t.amountInPence))
      case t: BulkUpload => t.copy(subjectForms = SubjectForms(ss(t.subjectForms.singular), ss(t.subjectForms.plural)))
      case otherwise     => otherwise
    }

    private def formComponent(fc: FormComponent): FormComponent =
      fc.copy(
        `type` = componentType(fc.`type`),
        label = ss(fc.label),
        helpText = ssO(fc.helpText),
        shortName = ssO(fc.shortName),
        includeIf = includeIfO(fc.includeIf),
        validIf = fc.validIf.map(validIf),
        mandatory = mandatory(fc.mandatory),
        errorMessage = ssO(fc.errorMessage),
        validators = fc.validators.map(v => v.copy(validIf = validIf(v.validIf), errorMessage = ss(v.errorMessage))),
        instruction = instructionO(fc.instruction),
        errorShortName = ssO(fc.errorShortName),
        errorShortNameStart = ssO(fc.errorShortNameStart),
        errorExample = ssO(fc.errorExample),
        displayInSummary = fc.displayInSummary.map(displayInSummary)
      )

    private def formComponentsNelO(
      fields: Option[NonEmptyList[FormComponent]]
    ): Option[NonEmptyList[FormComponent]] = fields.map(_.map(formComponent))

    private def dataRetrieve(dr: DataRetrieve): DataRetrieve =
      dr.copy(
        params = dr.params.map(p => p.copy(expr = expr(p.expr))),
        `if` = includeIfO(dr.`if`),
        populateATL = dr.populateATL.map(p => p.copy(mapping = p.mapping.map { case (k, v) => k -> expr(v) }))
      )

    private def confirmation(c: Confirmation): Confirmation =
      c.copy(
        question = formComponent(c.question),
        redirects = c.redirects.map(_.map(r => r.copy(`if` = includeIf(r.`if`)))),
        expressionsConfirmed = c.expressionsConfirmed.map(_.map(expr))
      )

    private def page(p: Page): Page =
      p.copy(
        title = ss(p.title),
        noPIITitle = ssO(p.noPIITitle),
        description = ssO(p.description),
        shortName = ssO(p.shortName),
        caption = ssO(p.caption),
        includeIf = includeIfO(p.includeIf),
        fields = p.fields.map(formComponent),
        continueLabel = ssO(p.continueLabel),
        continueIf = continueIfO(p.continueIf),
        instruction = instructionO(p.instruction),
        dataRetrieve = p.dataRetrieve.map(_.map(dataRetrieve)),
        confirmation = p.confirmation.map(confirmation),
        redirects = p.redirects.map(_.map(r => r.copy(`if` = includeIf(r.`if`), redirectUrl = ss(r.redirectUrl)))),
        removeItemIf = removeItemIfO(p.removeItemIf),
        validators = p.validators.map(
          _.map(v =>
            v.copy(validIf = validIf(v.validIf), ariaLabel = ss(v.ariaLabel), errorMessage = ss(v.errorMessage))
          )
        )
      )

    private def atlDescription(d: AtlDescription): AtlDescription = d match {
      case s: AtlDescription.SmartStringBased => s.copy(value = ss(s.value))
      case k: AtlDescription.KeyValueBased    => k.copy(key = ss(k.key), value = ss(k.value))
    }

    private def cyaPage(c: CheckYourAnswersPage): CheckYourAnswersPage =
      c.copy(
        title = ssO(c.title),
        caption = ssO(c.caption),
        updateTitle = ss(c.updateTitle),
        noPIITitle = ssO(c.noPIITitle),
        noPIIUpdateTitle = ssO(c.noPIIUpdateTitle),
        header = ssO(c.header),
        footer = ssO(c.footer),
        continueLabel = ssO(c.continueLabel),
        removeItemIf = removeItemIfO(c.removeItemIf),
        fields = formComponentsNelO(c.fields)
      )

    private def declarationSection(d: DeclarationSection): DeclarationSection =
      d.copy(
        title = ss(d.title),
        caption = ssO(d.caption),
        noPIITitle = ssO(d.noPIITitle),
        description = ssO(d.description),
        shortName = ssO(d.shortName),
        continueLabel = ssO(d.continueLabel),
        fields = d.fields.map(formComponent),
        includeIf = includeIfO(d.includeIf)
      )

    def atl(s: Section.AddToList): Section.AddToList =
      s.copy(
        title = ss(s.title),
        caption = ssO(s.caption),
        noPIITitle = ssO(s.noPIITitle),
        description = atlDescription(s.description),
        summaryDescription = ss(s.summaryDescription),
        shortName = ss(s.shortName),
        summaryName = ss(s.summaryName),
        includeIf = includeIfO(s.includeIf),
        pages = s.pages.map(page),
        repeatsUntil = includeIfO(s.repeatsUntil),
        repeatsWhile = includeIfO(s.repeatsWhile),
        repeatsWhileError = ssO(s.repeatsWhileError),
        repeaterContinueLabel = ssO(s.repeaterContinueLabel),
        addAnotherQuestion = formComponent(s.addAnotherQuestion),
        instruction = instructionO(s.instruction),
        infoMessage = ssO(s.infoMessage),
        errorMessage = ssO(s.errorMessage),
        descriptionTotal = s.descriptionTotal.map(d => d.copy(key = ss(d.key), value = ss(d.value))),
        defaultPage = s.defaultPage.map(page),
        cyaPage = s.cyaPage.map(cyaPage),
        fields = formComponentsNelO(s.fields),
        declarationSection = s.declarationSection.map(declarationSection),
        removePageContent = ssO(s.removePageContent)
      )
  }
}
