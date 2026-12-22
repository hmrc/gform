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
import uk.gov.hmrc.gform.models.constraints.ReferenceInfo
import uk.gov.hmrc.gform.sharedmodel.{ DataRetrieve, DataRetrieveId }

sealed trait DateExpr {

  def leafExprs: List[Expr] = this match {
    case DateValueExpr(_)                => DateCtx(this) :: Nil
    case SpreadsheetColumnDateCtx(id, c) => SpreadsheetColumnCtx(id, c) :: Nil
    case DateFormCtxVar(formCtx)         => formCtx :: Nil
    case DateExprWithOffset(dExpr, _)    => dExpr.leafExprs
    case HmrcTaxPeriodCtx(formCtx, _)    => formCtx :: Nil
    case DataRetrieveDateCtx(_, _)       => DateCtx(this) :: Nil
    case DateIfElse(_, field1, field2)   => field1.leafExprs ++ field2.leafExprs
    case DateOrElse(field1, field2)      => field1.leafExprs ++ field2.leafExprs
    case DateConstructExpr(dm, year)     => dm.leafExprs :+ year
    case EarliestOf(exprs)               => exprs.flatMap(_.leafExprs)
    case LatestOf(exprs)                 => exprs.flatMap(_.leafExprs)
  }

  def referenceInfos: List[ReferenceInfo] = this match {
    case DateValueExpr(_) => Nil
    case SpreadsheetColumnDateCtx(id, c) =>
      ExprWithPath(TemplatePath.leaf, SpreadsheetColumnCtx(id, c)).referenceInfos
    case DateFormCtxVar(formCtx)      => ReferenceInfo.FormCtxExpr(TemplatePath.leaf, formCtx) :: Nil
    case DateExprWithOffset(dExpr, _) => dExpr.referenceInfos
    case HmrcTaxPeriodCtx(formCtx, _) => ReferenceInfo.FormCtxExpr(TemplatePath.leaf, formCtx) :: Nil
    case DataRetrieveDateCtx(_, _)    => Nil
    case DateIfElse(cond, field1, field2) =>
      LeafExpr(TemplatePath.leaf, cond).flatMap(_.referenceInfos) ++ field1.referenceInfos ++ field2.referenceInfos
    case DateOrElse(field1, field2)  => field1.referenceInfos ++ field2.referenceInfos
    case DateConstructExpr(dm, year) => dm.referenceInfos ++ ExprWithPath(TemplatePath.leaf, year).referenceInfos
    case EarliestOf(exprs)           => exprs.flatMap(_.referenceInfos)
    case LatestOf(exprs)             => exprs.flatMap(_.referenceInfos)
  }

  // Boolean conditions nested inside this date expression (from date if-else)
  def conditions: List[BooleanExpr] = this match {
    case DateIfElse(cond, field1, field2) => cond :: field1.conditions ++ field2.conditions
    case DateExprWithOffset(dExpr, _)     => dExpr.conditions
    case DateOrElse(field1, field2)       => field1.conditions ++ field2.conditions
    case DateConstructExpr(dm, _)         => dm.conditions
    case EarliestOf(exprs)                => exprs.flatMap(_.conditions)
    case LatestOf(exprs)                  => exprs.flatMap(_.conditions)
    case DateValueExpr(_)                 => Nil
    case SpreadsheetColumnDateCtx(_, _)   => Nil
    case DateFormCtxVar(_)                => Nil
    case HmrcTaxPeriodCtx(_, _)           => Nil
    case DataRetrieveDateCtx(_, _)        => Nil
  }

  def maybeFormCtx: List[FormCtx] = this match {
    case DateValueExpr(_)               => Nil
    case SpreadsheetColumnDateCtx(_, _) => Nil
    case DateFormCtxVar(formCtx)        => List(formCtx)
    case DateExprWithOffset(dExpr, _)   => dExpr.maybeFormCtx
    case HmrcTaxPeriodCtx(formCtx, _)   => List(formCtx)
    case DataRetrieveDateCtx(_, _)      => Nil
    case DateIfElse(_, field1, field2)  => field1.maybeFormCtx ++ field2.maybeFormCtx
    case DateOrElse(field1, field2)     => field1.maybeFormCtx ++ field2.maybeFormCtx
    case DateConstructExpr(_, _)        => Nil
    case EarliestOf(exprs)              => exprs.flatMap(_.maybeFormCtx)
    case LatestOf(exprs)                => exprs.flatMap(_.maybeFormCtx)
  }
}

sealed trait OffsetUnit
object OffsetUnit {
  case class Day(n: Int) extends OffsetUnit
  case class Year(n: Int) extends OffsetUnit
  case class Month(n: Int) extends OffsetUnit

  implicit val format: OFormat[OffsetUnit] = derived.oformat()
}

case class OffsetYMD(offsets: List[OffsetUnit]) { // Order matters, since OffsetUnit is not commutative
  def +(that: OffsetYMD) = OffsetYMD(offsets ++ that.offsets)
}

object OffsetYMD {
  def apply(offsets: OffsetUnit*): OffsetYMD =
    OffsetYMD(offsets.toList)

  implicit val format: OFormat[OffsetYMD] = derived.oformat()
}

sealed trait DateExprValue
case object TodayDateExprValue extends DateExprValue
case object FormStartDateExprValue extends DateExprValue
case class ExactDateExprValue(year: Int, month: Int, day: Int) extends DateExprValue

object DateExprValue {
  implicit val format: OFormat[DateExprValue] = derived.oformat()
}

case class DateValueExpr(value: DateExprValue) extends DateExpr
case class SpreadsheetColumnDateCtx(formComponentId: FormComponentId, column: String) extends DateExpr
case class DateFormCtxVar(formCtx: FormCtx) extends DateExpr
case class DateExprWithOffset(dExpr: DateExpr, offset: OffsetYMD) extends DateExpr
case class HmrcTaxPeriodCtx(formCtx: FormCtx, hmrcTaxPeriodInfo: HmrcTaxPeriodInfo) extends DateExpr
case class DataRetrieveDateCtx(id: DataRetrieveId, attribute: DataRetrieve.Attribute) extends DateExpr
case class DateIfElse(ifElse: BooleanExpr, field1: DateExpr, field2: DateExpr) extends DateExpr
case class DateOrElse(field1: DateExpr, field2: DateExpr) extends DateExpr
case class DateConstructExpr(dayMonth: DateExpr, year: Expr) extends DateExpr
case class EarliestOf(exprs: List[DateExpr]) extends DateExpr
case class LatestOf(exprs: List[DateExpr]) extends DateExpr

object DateExpr {
  implicit val format: OFormat[DateExpr] = derived.oformat()
}

object Expr2DateExpr {
  def unapply(expr: Expr): Option[DateExpr] = expr match {
    case DateCtx(dExpr)                               => Some(dExpr)
    case e @ FormCtx(_)                               => Some(DateFormCtxVar(e))
    case SpreadsheetColumnCtx(id, column)             => Some(SpreadsheetColumnDateCtx(id, column))
    case Else(Expr2DateExpr(lhs), Expr2DateExpr(rhs)) => Some(DateOrElse(lhs, rhs))
    case _                                            => None
  }
}
