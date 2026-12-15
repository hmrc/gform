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

package uk.gov.hmrc.gform.formtemplate

import cats.data.NonEmptyList
import munit.FunSuite
import play.api.libs.json.Json
import uk.gov.hmrc.gform.sharedmodel.{ LocalisedString, SmartString, SmartStringInternal }
import uk.gov.hmrc.gform.sharedmodel.formtemplate._

class ExprScopeMarkerSuite extends FunSuite with FormTemplateSupport with RewriterSupport {

  private val atlScope: ExprScope = ExprScope.InAddToList(AddToListId(FormComponentId("addAnother")))
  private val expr: Expr = FormCtx(FormComponentId("a"))
  private val boolExpr: BooleanExpr = IsTrue

  private def scopedSmartString: SmartString =
    SmartString.SmartStringBase(
      SmartStringInternal(LocalisedString(Map.empty), List(ScopedExpr.normal(expr)))
    )

  private def interpolationScopes(s: SmartString): List[ExprScope] =
    s.fold[List[ScopedExpr]](_.internal.interpolations)(_.elseCondition.interpolations).map(_.scope)

  private def textField(id: String): FormComponent = mkFormComponent(id, expr)

  private def pageWith(fields: List[FormComponent], includeIf: Option[IncludeIf] = None): Page =
    simplePage.copy(
      title = scopedSmartString,
      fields = fields,
      includeIf = includeIf,
      removeItemIf = Some(RemoveItemIf(ScopedBooleanExpr.normal(boolExpr)))
    )

  private def sectionsOf(ft: FormTemplate): List[Section] =
    ft.formKind.fold[List[Section]](_.sections)(_.sections.toList.flatMap(_.tasks.toList.flatMap(_.sections.toList)))

  private def atlsOf(ft: FormTemplate): List[Section.AddToList] =
    sectionsOf(ft).collect { case atl: Section.AddToList => atl }

  private def textValue(fc: FormComponent): ScopedExpr = fc.`type` match {
    case t: Text => t.value
    case other   => fail(s"Unexpected component $other")
  }

  test("expressions inside AddToList are marked with InAddToList of addAnotherQuestion id") {
    val page = pageWith(List(textField("f")), includeIf = Some(IncludeIf(ScopedBooleanExpr.normal(boolExpr))))
    val atl = mkAddToList("atl", NonEmptyList.one(page))
    val marked = atlsOf(ExprScopeMarker.mark(mkFormTemplate(List(atl)))).head

    val markedPage = marked.pages.head
    assertEquals(markedPage.includeIf.get.booleanExpr.scope, atlScope)
    assertEquals(markedPage.removeItemIf.get.booleanExpr.scope, atlScope)
    assertEquals(interpolationScopes(markedPage.title), List(atlScope))
    assertEquals(textValue(markedPage.fields.head), ScopedExpr(expr, atlScope))
  }

  test("only scope changes, expressions are preserved") {
    val atl = mkAddToList("atl", NonEmptyList.one(pageWith(List(textField("f")))))
    val marked = atlsOf(ExprScopeMarker.mark(mkFormTemplate(List(atl)))).head
    assertEquals(marked.pages.head.removeItemIf.get.booleanExpr.expr, boolExpr)
    assertEquals(textValue(marked.pages.head.fields.head).expr, expr)
  }

  test("sections outside of AddToList stay untouched") {
    val normal = Section.NonRepeatingPage(pageWith(List(textField("n"))))
    val atl = mkAddToList("atl", NonEmptyList.one(pageWith(List(textField("f")))))
    val ft = ExprScopeMarker.mark(mkFormTemplate(List(normal, atl)))
    assertEquals(sectionsOf(ft).head, normal: Section)
  }

  test("each AddToList gets its own scope") {
    def atlWith(id: String) =
      mkAddToList(
        id,
        NonEmptyList.one(pageWith(List(textField(s"f$id")))),
        addAnotherQuestion = mkFormComponent(id, expr)
      )
    val ft = ExprScopeMarker.mark(mkFormTemplate(List(atlWith("one"), atlWith("two"))))
    val scopes = atlsOf(ft).map(x => textValue(x.pages.head.fields.head).scope)
    assertEquals(
      scopes,
      List[ExprScope](
        ExprScope.InAddToList(AddToListId(FormComponentId("one"))),
        ExprScope.InAddToList(AddToListId(FormComponentId("two")))
      )
    )
  }

  test("marking is idempotent") {
    val atl = mkAddToList("atl", NonEmptyList.one(pageWith(List(textField("f")))))
    val once = ExprScopeMarker.mark(mkFormTemplate(List(atl)))
    assertEquals(ExprScopeMarker.mark(once), once)
  }

  test("serialised marked AddToList contains no Normal scope") {
    val atl = mkAddToList("atl", NonEmptyList.one(pageWith(List(textField("f")))))
    val marked = atlsOf(ExprScopeMarker.mark(mkFormTemplate(List(atl)))).head
    val json = Json.stringify(Json.toJson[Section](marked))
    assert(!json.contains("\"scope\":{\"Normal\""), json)
    assert(json.contains("\"scope\":{\"InAddToList\""))
  }
}
