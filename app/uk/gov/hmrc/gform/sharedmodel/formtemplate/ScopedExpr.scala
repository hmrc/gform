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

import julienrf.json.derived
import play.api.libs.json.OFormat
import uk.gov.hmrc.gform.formtemplate.AddToListId

sealed trait ExprScope extends Product with Serializable

object ExprScope {
  case object Normal extends ExprScope
  final case class InAddToList(id: AddToListId) extends ExprScope

  implicit val format: OFormat[ExprScope] = derived.oformat()
}

/** Expression together with the scope (normal or add-to-list) it lives in. */
final case class ScopedExpr(expr: Expr, scope: ExprScope) {
  def map(f: Expr => Expr): ScopedExpr = copy(expr = f(expr))
  def withScope(newScope: ExprScope): ScopedExpr = copy(scope = newScope)
}

object ScopedExpr {
  def normal(expr: Expr): ScopedExpr = ScopedExpr(expr, ExprScope.Normal)

  implicit val format: OFormat[ScopedExpr] = derived.oformat()

  implicit val leafExpr: LeafExpr[ScopedExpr] =
    (path: TemplatePath, c: ScopedExpr) => LeafExpr(path, c.expr)
}

/** BooleanExpr together with the scope (normal or add-to-list) it lives in. */
final case class ScopedBooleanExpr(expr: BooleanExpr, scope: ExprScope) {
  def map(f: BooleanExpr => BooleanExpr): ScopedBooleanExpr = copy(expr = f(expr))
  def withScope(newScope: ExprScope): ScopedBooleanExpr = copy(scope = newScope)
}

object ScopedBooleanExpr {
  def normal(expr: BooleanExpr): ScopedBooleanExpr = ScopedBooleanExpr(expr, ExprScope.Normal)

  implicit val format: OFormat[ScopedBooleanExpr] = derived.oformat()

  implicit val leafExpr: LeafExpr[ScopedBooleanExpr] =
    (path: TemplatePath, c: ScopedBooleanExpr) => LeafExpr(path, c.expr)
}
