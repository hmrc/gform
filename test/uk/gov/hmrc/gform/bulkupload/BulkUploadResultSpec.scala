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

package uk.gov.hmrc.gform.bulkupload

import munit.FunSuite
import play.api.libs.json.Json
import uk.gov.hmrc.gform.sharedmodel.formtemplate.ColumnId

class BulkUploadResultSpec extends FunSuite {

  private val result: BulkUploadResult =
    BulkUploadResult.Ok(List(Map(ColumnId("empName") -> "Alice", ColumnId("empAge") -> "45")))

  private val json = Json.parse("""{"Ok":{"data":[{"empName":"Alice","empAge":"45"}]}}""")

  test("BulkUploadResult.Ok serialises column ids as plain string keys") {
    assertEquals(Json.toJson(result), json)
  }

  test("BulkUploadResult.Ok deserialises plain string keys into column ids") {
    assertEquals(json.as[BulkUploadResult], result)
  }
}
