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

package uk.gov.hmrc.gform.sharedmodel.formtemplate

import play.api.libs.json.{ JsError, JsString, JsSuccess, OFormat, Reads }
import uk.gov.hmrc.gform.core.parsers.ValueParser

final case class CustomSubmissionRef(expr: ScopedExpr) extends AnyVal

object CustomSubmissionRef {

  private val templateReads: Reads[CustomSubmissionRef] = Reads {
    case JsString(expression) =>
      ValueParser.validateWithParser(expression, ValueParser.expr) match {
        case Left(unexpectedState) => JsError("Invalid 'CustomSubmissionRef'.: " + unexpectedState.error)
        case Right(expr)           => JsSuccess(CustomSubmissionRef(ScopedExpr.normal(expr)))
      }
    case invalid => JsError("Invalid 'CustomSubmissionRef'. Expected json string, got: " + invalid)
  }
  implicit val format: OFormat[CustomSubmissionRef] = OFormatWithTemplateReadFallback(templateReads)

  implicit val leafExprs: LeafExpr[CustomSubmissionRef] = (path: TemplatePath, t: CustomSubmissionRef) =>
    t match {
      case r: CustomSubmissionRef => LeafExpr(path, r.expr.expr)
    }
}
