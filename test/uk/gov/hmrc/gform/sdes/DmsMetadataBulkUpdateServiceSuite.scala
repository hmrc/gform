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

package uk.gov.hmrc.gform.sdes

import munit.FunSuite
import play.api.libs.json.Json

class DmsMetadataBulkUpdateServiceSuite extends FunSuite {
  import DmsMetadataBulkUpdateService._

  private val xml =
    """<?xml version="1.0" encoding="UTF-8" standalone="no"?>
      |<documents xmlns="http://govtalk.gov.uk/hmrc/gis/content/1"><document><metadata>
      |<attribute><attribute_name>form_id</attribute_name><attribute_type>string</attribute_type><attribute_values><attribute_value>CTF</attribute_value></attribute_values></attribute>
      |<attribute>
      |  <attribute_name>classification_type</attribute_name>
      |  <attribute_type>string</attribute_type>
      |  <attribute_values>
      |    <attribute_value>WRONG-QUEUE</attribute_value>
      |  </attribute_values>
      |</attribute>
      |<attribute><attribute_name>business_area</attribute_name><attribute_type>string</attribute_type><attribute_values><attribute_value>PSA</attribute_value></attribute_values></attribute>
      |</metadata></document></documents>""".stripMargin

  test("readAttribute reads form_id and classification_type") {
    assertEquals(readAttribute(xml, formIdAttribute), Some("CTF"))
    assertEquals(readAttribute(xml, classificationTypeAttribute), Some("WRONG-QUEUE"))
    assertEquals(readAttribute(xml, "missing"), None)
  }

  test("replaceAttributes replaces both attributes and leaves the rest untouched") {
    val result = replaceAttributes(xml, Some("NEW-FORM"), Some("NEW-QUEUE")).get
    assertEquals(readAttribute(result, formIdAttribute), Some("NEW-FORM"))
    assertEquals(readAttribute(result, classificationTypeAttribute), Some("NEW-QUEUE"))
    assertEquals(readAttribute(result, "business_area"), Some("PSA"))
    assert(result.startsWith("""<?xml version="1.0" encoding="UTF-8" standalone="no"?>"""))
  }

  test("replaceAttributes only replaces the provided values") {
    val result = replaceAttributes(xml, None, Some("NEW-QUEUE")).get
    assertEquals(readAttribute(result, formIdAttribute), Some("CTF"))
    assertEquals(readAttribute(result, classificationTypeAttribute), Some("NEW-QUEUE"))
  }

  test("replaceAttributes escapes xml characters") {
    val result = replaceAttributes(xml, Some("A&B$1"), None).get
    assert(result.contains("<attribute_value>A&amp;B$1</attribute_value>"))
    assertEquals(readAttribute(result, formIdAttribute), Some("A&B$1"))
  }

  test("replaceAttributes returns None when attributes are absent") {
    val caseflowXml =
      "<metadata><attribute><attribute_name>hm_po_box</attribute_name><attribute_type>string</attribute_type><attribute_values><attribute_value>gForm</attribute_value></attribute_values></attribute></metadata>"
    assertEquals(replaceAttributes(caseflowXml, Some("X"), Some("Y")), None)
    assertEquals(replaceAttributes(xml, None, Some("  ")), None)
  }

  test("request reads selectedFiles, defaulting to empty when absent") {
    val withoutFiles = Json.obj(
      "envelopeIds"                  -> List("e1"),
      "incorrectFormIds"             -> List("CTF"),
      "incorrectClassificationTypes" -> List.empty[String]
    )
    assertEquals(withoutFiles.as[DmsMetadataBulkUpdateRequest].selectedFiles, Nil)

    val selection = DmsMetadataFileSelection("e1", "abc-metadata.xml", Some("prefix"))
    val withFiles = withoutFiles + ("selectedFiles" -> Json.toJson(List(selection)))
    assertEquals(withFiles.as[DmsMetadataBulkUpdateRequest].selectedFiles, List(selection))
  }
}
