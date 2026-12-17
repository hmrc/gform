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

import cats.data.NonEmptyList
import julienrf.json.derived
import play.api.libs.json.OFormat
import uk.gov.hmrc.gform.sharedmodel.SmartString

case class FormComponentValidator(validIf: ValidIf, errorMessage: SmartString)

object FormComponentValidator {

  implicit val format: OFormat[FormComponentValidator] = derived.oformat()

  implicit val leafExprs: LeafExpr[FormComponentValidator] = (path: TemplatePath, t: FormComponentValidator) =>
    LeafExpr(path + "validIf", t.validIf) ++ LeafExpr(path + "errorMessage", t.errorMessage)

}

case class PageValidator(
  validIf: ValidIf,
  fieldIds: NonEmptyList[FormComponentId],
  ariaLabel: SmartString,
  errorMessage: SmartString
)

object PageValidator {

  import JsonUtils._

  implicit val format: OFormat[PageValidator] = derived.oformat()

  implicit val leafExprs: LeafExpr[PageValidator] = (path: TemplatePath, t: PageValidator) =>
    LeafExpr(path + "validIf", t.validIf) ++
      LeafExpr(path + "ariaLabel", t.ariaLabel) ++
      LeafExpr(path + "errorMessage", t.errorMessage)

}
