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

package uk.gov.hmrc.gform.sharedmodel

import cats.implicits._
import julienrf.json.derived
import play.api.libs.json._
import uk.gov.hmrc.gform.core.Opt
import uk.gov.hmrc.gform.core.parsers.ValueParser
import uk.gov.hmrc.gform.exceptions.UnexpectedState
import uk.gov.hmrc.gform.formtemplate.AddToListId
import uk.gov.hmrc.gform.sharedmodel.DataRetrieve.AttrType
import uk.gov.hmrc.gform.sharedmodel.formtemplate.{ ADTFormat, Expr, FormComponentId, IncludeIf }

final case class DataRetrieveDefinitions(
  definitions: List[DataRetrieveDefinition]
)

sealed trait UrlDestination extends Product with Serializable

object UrlDestination {
  case object GForm extends UrlDestination
  case object MDTP extends UrlDestination
  case object DES extends UrlDestination
  case object HIP extends UrlDestination
  case object IF extends UrlDestination
  case object CompaniesHouse extends UrlDestination

  implicit val format: Format[UrlDestination] =
    ADTFormat.formatEnumeration(
      "GForm"           -> GForm,
      "MDTP"            -> MDTP,
      "DES"             -> DES,
      "HIP"             -> HIP,
      "IF"              -> IF,
      "Companies House" -> CompaniesHouse
    )
}

final case class UrlDescriptor(
  urlPath: String,
  destination: UrlDestination
) {
  def fill(values: Map[String, String]): String =
    values.foldLeft(urlPath) { case (acc, (param, value)) => acc.replaceAll("\\{\\{" + param + "\\}\\}", value) }
}

object UrlDescriptor {
  implicit val format: OFormat[UrlDescriptor] = derived.oformat()
}

final case class DataRetrieveDefinition(
  tpe: DataRetrieve.Type,
  attributes: Attr,
  parameters: List[DataRetrieve.Parameter],
  attrTypeMapping: Map[DataRetrieve.Attribute, DataRetrieve.AttrType],
  documentationUrl: Option[String],
  urlFrontend: UrlDescriptor,
  urlBackend: Option[UrlDescriptor]
) {
  def getFilledPath(values: Map[String, String]): String =
    urlBackend
      .map(_.fill(values))
      .getOrElse(
        throw new IllegalArgumentException(
          s"Data retrieve '${tpe.name}' backend URL not defined"
        )
      )
}

object DataRetrieveDefinitions {
  import DataRetrieve.{ ParamExpr, Parameter, Type }
  val validateBankDetails = DataRetrieveDefinition(
    Type("validateBankDetails"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("isValid"),
          ConstructAttribute.AsIs(Fetch(List("accountNumberIsWellFormatted"))),
          Some(AllowedValues(List("yes", "no", "indeterminate"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeIsPresentOnEISCD"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeIsPresentOnEISCD"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeBankName"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeBankName"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("nonStandardAccountDetailsRequiredForBacs"),
          ConstructAttribute.AsIs(Fetch(List("nonStandardAccountDetailsRequiredForBacs"))),
          Some(AllowedValues(List("yes", "no", "inapplicable"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeSupportsDirectDebit"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeSupportsDirectDebit"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeSupportsDirectCredit"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeSupportsDirectCredit"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("iban"),
          ConstructAttribute.AsIs(Fetch(List("iban"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        )
      )
    ),
    List(
      Parameter("sortCode", List("account")),
      Parameter("accountNumber", List("account"))
    ),
    Map.empty,
    Some("https://github.com/hmrc/bank-account-reputation/blob/main/docs/eiscd/v3/validateBankDetails.md"),
    UrlDescriptor(
      urlPath = "/validate/bank-details",
      destination = UrlDestination.MDTP
    ),
    None
  )

  val businessBankAccountExistence = DataRetrieveDefinition(
    DataRetrieve.Type("businessBankAccountExistence"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("accountNumberIsWellFormatted"),
          ConstructAttribute.AsIs(Fetch(List("accountNumberIsWellFormatted"))),
          Some(AllowedValues(List("yes", "no", "indeterminate"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeIsPresentOnEISCD"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeIsPresentOnEISCD"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeBankName"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeBankName"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("nonStandardAccountDetailsRequiredForBacs"),
          ConstructAttribute.AsIs(Fetch(List("nonStandardAccountDetailsRequiredForBacs"))),
          Some(AllowedValues(List("yes", "no", "inapplicable"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("accountExists"),
          ConstructAttribute.AsIs(Fetch(List("accountExists"))),
          Some(
            AllowedValues(
              List("yes", "no", "inapplicable", "indeterminate", "error"),
              AllowedValueType.JsStringType,
              isRequired = true
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("nameMatches"),
          ConstructAttribute.AsIs(Fetch(List("nameMatches"))),
          Some(
            AllowedValues(
              List("yes", "partial", "no", "inapplicable", "indeterminate", "error"),
              AllowedValueType.JsStringType,
              isRequired = true
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeSupportsDirectDebit"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeSupportsDirectDebit"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeSupportsDirectCredit"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeSupportsDirectCredit"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("accountName"),
          ConstructAttribute.AsIs(Fetch(List("accountName"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("iban"),
          ConstructAttribute.AsIs(Fetch(List("iban"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        )
      )
    ),
    List(
      Parameter("sortCode", List("account")),
      Parameter("accountNumber", List("account")),
      Parameter("companyName", List("business"))
    ),
    Map.empty,
    Some("https://github.com/hmrc/bank-account-reputation/blob/main/public/api/conf/1.0/docs/business/verify.md"),
    UrlDescriptor(
      urlPath = "/verify/business",
      destination = UrlDestination.MDTP
    ),
    None
  )

  private val personalBankAccountExistenceWithName = DataRetrieveDefinition(
    DataRetrieve.Type("personalBankAccountExistenceWithName"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("accountNumberIsWellFormatted"),
          ConstructAttribute.AsIs(Fetch(List("accountNumberIsWellFormatted"))),
          Some(AllowedValues(List("yes", "no", "indeterminate"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("accountExists"),
          ConstructAttribute.AsIs(Fetch(List("accountExists"))),
          Some(
            AllowedValues(
              List("yes", "no", "inapplicable", "indeterminate", "error"),
              AllowedValueType.JsStringType,
              isRequired = true
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("nameMatches"),
          ConstructAttribute.AsIs(Fetch(List("nameMatches"))),
          Some(
            AllowedValues(
              List("yes", "partial", "no", "inapplicable", "indeterminate", "error"),
              AllowedValueType.JsStringType,
              isRequired = true
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("accountName"),
          ConstructAttribute.AsIs(Fetch(List("accountName"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("nonStandardAccountDetailsRequiredForBacs"),
          ConstructAttribute.AsIs(Fetch(List("nonStandardAccountDetailsRequiredForBacs"))),
          Some(AllowedValues(List("yes", "no", "inapplicable"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeIsPresentOnEISCD"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeIsPresentOnEISCD"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeSupportsDirectDebit"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeSupportsDirectDebit"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeSupportsDirectCredit"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeSupportsDirectCredit"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeBankName"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeBankName"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("iban"),
          ConstructAttribute.AsIs(Fetch(List("iban"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        )
      )
    ),
    List(
      Parameter("sortCode", List("account")),
      Parameter("accountNumber", List("account")),
      Parameter("name", List("subject"))
    ),
    Map.empty,
    Some("https://github.com/hmrc/bank-account-reputation/blob/main/public/api/conf/1.0/docs/personal/verify.md"),
    UrlDescriptor(
      urlPath = "/verify/personal",
      destination = UrlDestination.MDTP
    ),
    None
  )

  val personalBankAccountExistence = DataRetrieveDefinition(
    DataRetrieve.Type("personalBankAccountExistence"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("accountNumberIsWellFormatted"),
          ConstructAttribute.AsIs(Fetch(List("accountNumberIsWellFormatted"))),
          Some(AllowedValues(List("yes", "no", "indeterminate"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("accountExists"),
          ConstructAttribute.AsIs(Fetch(List("accountExists"))),
          Some(
            AllowedValues(
              List("yes", "no", "inapplicable", "indeterminate", "error"),
              AllowedValueType.JsStringType,
              isRequired = true
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("nameMatches"),
          ConstructAttribute.AsIs(Fetch(List("nameMatches"))),
          Some(
            AllowedValues(
              List("yes", "partial", "no", "inapplicable", "indeterminate", "error"),
              AllowedValueType.JsStringType,
              isRequired = true
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("accountName"),
          ConstructAttribute.AsIs(Fetch(List("accountName"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("nonStandardAccountDetailsRequiredForBacs"),
          ConstructAttribute.AsIs(Fetch(List("nonStandardAccountDetailsRequiredForBacs"))),
          Some(AllowedValues(List("yes", "no", "inapplicable"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeIsPresentOnEISCD"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeIsPresentOnEISCD"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = true))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeSupportsDirectDebit"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeSupportsDirectDebit"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeSupportsDirectCredit"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeSupportsDirectCredit"))),
          Some(AllowedValues(List("yes", "no", "error"), AllowedValueType.JsStringType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sortCodeBankName"),
          ConstructAttribute.AsIs(Fetch(List("sortCodeBankName"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("iban"),
          ConstructAttribute.AsIs(Fetch(List("iban"))),
          Some(AllowedValues(List("*"), AllowedValueType.AnyValueType, isRequired = false))
        )
      )
    ),
    List(
      Parameter("sortCode", List("account")),
      Parameter("accountNumber", List("account")),
      Parameter("firstName", List("subject")),
      Parameter("lastName", List("subject"))
    ),
    Map.empty,
    Some("https://github.com/hmrc/bank-account-reputation/blob/main/public/api/conf/1.0/docs/personal/verify.md"),
    UrlDescriptor(
      urlPath = "/verify/personal",
      destination = UrlDestination.MDTP
    ),
    None
  )

  val companyHouseProfile =
    DataRetrieveDefinition(
      DataRetrieve.Type("companyHouseProfile"),
      Attr.FromObject(
        List(
          AttributeInstruction(
            DataRetrieve.Attribute("companyName"),
            ConstructAttribute.AsIs(Fetch(List("company_name")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("companyStatus"),
            ConstructAttribute.AsIs(Fetch(List("company_status")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("address_line_1"),
            ConstructAttribute.AsIs(Fetch(List("registered_office_address", "address_line_1")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("address_line_2"),
            ConstructAttribute.AsIs(Fetch(List("registered_office_address", "address_line_2")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("po_box"),
            ConstructAttribute.AsIs(Fetch(List("registered_office_address", "po_box")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("locality"),
            ConstructAttribute.AsIs(Fetch(List("registered_office_address", "locality")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("region"),
            ConstructAttribute.AsIs(Fetch(List("registered_office_address", "region")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("postal_code"),
            ConstructAttribute.AsIs(Fetch(List("registered_office_address", "postal_code")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("country"),
            ConstructAttribute.AsIs(Fetch(List("registered_office_address", "country")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("registeredOfficeAddress"),
            ConstructAttribute.Combine(
              List(
                DataRetrieve.Attribute("address_line_1") -> Fetch(List("registered_office_address", "address_line_1")),
                DataRetrieve.Attribute("address_line_2") -> Fetch(List("registered_office_address", "address_line_2")),
                DataRetrieve.Attribute("po_box")         -> Fetch(List("registered_office_address", "po_box")),
                DataRetrieve.Attribute("locality")       -> Fetch(List("registered_office_address", "locality")),
                DataRetrieve.Attribute("region")         -> Fetch(List("registered_office_address", "region")),
                DataRetrieve.Attribute("postal_code")    -> Fetch(List("registered_office_address", "postal_code")),
                DataRetrieve.Attribute("country")        -> Fetch(List("registered_office_address", "country"))
              )
            )
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("dateOfCreation"),
            ConstructAttribute.AsIs(Fetch(List("date_of_creation")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("sicCode1"),
            ConstructAttribute.ExtractAtIndex(Fetch(List("sic_codes")), 0)
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("sicCode2"),
            ConstructAttribute.ExtractAtIndex(Fetch(List("sic_codes")), 1)
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("sicCode3"),
            ConstructAttribute.ExtractAtIndex(Fetch(List("sic_codes")), 2)
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("sicCode4"),
            ConstructAttribute.ExtractAtIndex(Fetch(List("sic_codes")), 3)
          )
        )
      ),
      List(
        Parameter("companyNumber")
      ),
      Map(
        DataRetrieve.Attribute("dateOfCreation") -> DataRetrieve.AttrType.Date
      ),
      Some(
        "https://developer-specs.company-information.service.gov.uk/companies-house-public-data-api/reference/company-profile/company-profile"
      ),
      UrlDescriptor(
        urlPath = "/companieshouse/company/{{companyNumber}}",
        destination = UrlDestination.GForm
      ),
      Some(
        UrlDescriptor(
          urlPath = "/company/{{companyNumber}}",
          destination = UrlDestination.CompaniesHouse
        )
      )
    )

  val companyHouseActiveOfficers =
    DataRetrieveDefinition(
      DataRetrieve.Type("companyHouseActiveOfficers"),
      Attr.FromObject(
        List(
          AttributeInstruction(
            DataRetrieve.Attribute("activeDirectors"),
            ConstructAttribute.AsIs(Fetch(List("active_directors")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("activeSecretaries"),
            ConstructAttribute.AsIs(Fetch(List("active_secretaries")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("activeLlpMembers"),
            ConstructAttribute.AsIs(Fetch(List("active_llp_members")))
          )
        )
      ),
      List(
        Parameter("companyNumber")
      ),
      Map(
        DataRetrieve.Attribute("activeDirectors")   -> DataRetrieve.AttrType.Number,
        DataRetrieve.Attribute("activeSecretaries") -> DataRetrieve.AttrType.Number,
        DataRetrieve.Attribute("activeLlpMembers")  -> DataRetrieve.AttrType.Number
      ),
      Some(
        "https://developer-specs.company-information.service.gov.uk/companies-house-public-data-api/reference/officers/list"
      ),
      UrlDescriptor(
        urlPath = "/companieshouse/company/{{companyNumber}}/officers",
        destination = UrlDestination.GForm
      ),
      Some(
        UrlDescriptor(
          urlPath = "/company/{{companyNumber}}/officers",
          destination = UrlDestination.CompaniesHouse
        )
      )
    )

  val companyHouseInsolvency =
    DataRetrieveDefinition(
      DataRetrieve.Type("companyHouseInsolvency"),
      Attr.FromArray(
        List(
          AttributeInstruction(
            DataRetrieve.Attribute("caseType"),
            ConstructAttribute.AsIs(Fetch(List("caseType")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("caseNumber"),
            ConstructAttribute.AsIs(Fetch(List("caseNumber")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("name"),
            ConstructAttribute.AsIs(Fetch(List("name")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("role"),
            ConstructAttribute.AsIs(Fetch(List("role")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("address_line_1"),
            ConstructAttribute.AsIs(Fetch(List("address", "address_line_1")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("address_line_2"),
            ConstructAttribute.AsIs(Fetch(List("address", "address_line_2")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("locality"),
            ConstructAttribute.AsIs(Fetch(List("address", "locality")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("region"),
            ConstructAttribute.AsIs(Fetch(List("address", "region")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("postal_code"),
            ConstructAttribute.AsIs(Fetch(List("address", "postal_code")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("country"),
            ConstructAttribute.AsIs(Fetch(List("address", "country")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("primaryAddress"),
            ConstructAttribute.Combine(
              List(
                DataRetrieve.Attribute("address_line_1") -> Fetch(List("address", "address_line_1")),
                DataRetrieve.Attribute("address_line_2") -> Fetch(List("address", "address_line_2")),
                DataRetrieve.Attribute("locality")       -> Fetch(List("address", "locality")),
                DataRetrieve.Attribute("region")         -> Fetch(List("address", "region")),
                DataRetrieve.Attribute("postal_code")    -> Fetch(List("address", "postal_code")),
                DataRetrieve.Attribute("country")        -> Fetch(List("address", "country"))
              )
            )
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("appointedOn"),
            ConstructAttribute.AsIs(Fetch(List("appointedOn")))
          )
        )
      ),
      List(
        Parameter("companyNumber")
      ),
      Map(
        DataRetrieve.Attribute("caseType")       -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("caseNumber")     -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("name")           -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("role")           -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("address_line_1") -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("address_line_1") -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("locality")       -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("region")         -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("postal_code")    -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("country")        -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("appointedOn")    -> DataRetrieve.AttrType.Date
      ),
      Some(
        "https://developer-specs.company-information.service.gov.uk/companies-house-public-data-api/reference/insolvency/get"
      ),
      UrlDescriptor(
        urlPath = "/companieshouse/company/{{companyNumber}}/insolvency",
        destination = UrlDestination.GForm
      ),
      Some(
        UrlDescriptor(
          urlPath = "/company/{{companyNumber}}/insolvency",
          destination = UrlDestination.CompaniesHouse
        )
      )
    )

  val companyHouseInsolvency =
    DataRetrieveDefinition(
      DataRetrieve.Type("companyHouseInsolvency"),
      Attr.FromArray(
        List(
          AttributeInstruction(
            DataRetrieve.Attribute("caseType"),
            ConstructAttribute.AsIs(Fetch(List("caseType")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("caseNumber"),
            ConstructAttribute.AsIs(Fetch(List("caseNumber")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("name"),
            ConstructAttribute.AsIs(Fetch(List("name")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("role"),
            ConstructAttribute.AsIs(Fetch(List("role")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("address_line_1"),
            ConstructAttribute.AsIs(Fetch(List("address", "address_line_1")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("address_line_2"),
            ConstructAttribute.AsIs(Fetch(List("address", "address_line_2")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("locality"),
            ConstructAttribute.AsIs(Fetch(List("address", "locality")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("region"),
            ConstructAttribute.AsIs(Fetch(List("address", "region")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("postal_code"),
            ConstructAttribute.AsIs(Fetch(List("address", "postal_code")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("country"),
            ConstructAttribute.AsIs(Fetch(List("address", "country")))
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("primaryAddress"),
            ConstructAttribute.Combine(
              List(
                DataRetrieve.Attribute("address_line_1") -> Fetch(List("address", "address_line_1")),
                DataRetrieve.Attribute("address_line_2") -> Fetch(List("address", "address_line_2")),
                DataRetrieve.Attribute("locality")       -> Fetch(List("address", "locality")),
                DataRetrieve.Attribute("region")         -> Fetch(List("address", "region")),
                DataRetrieve.Attribute("postal_code")    -> Fetch(List("address", "postal_code")),
                DataRetrieve.Attribute("country")        -> Fetch(List("address", "country"))
              )
            )
          ),
          AttributeInstruction(
            DataRetrieve.Attribute("appointedOn"),
            ConstructAttribute.AsIs(Fetch(List("appointedOn")))
          )
        )
      ),
      List(
        Parameter("companyNumber")
      ),
      Map(
        DataRetrieve.Attribute("caseType")       -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("caseNumber")     -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("name")           -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("role")           -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("address_line_1") -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("address_line_1") -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("locality")       -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("region")         -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("postal_code")    -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("country")        -> DataRetrieve.AttrType.String,
        DataRetrieve.Attribute("appointedOn")    -> DataRetrieve.AttrType.Date
      )
    )

  val ninoInsights = DataRetrieveDefinition(
    DataRetrieve.Type("ninoInsights"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("riskScore"),
          ConstructAttribute.AsIs(Fetch(List("riskScore")))
        ),
        AttributeInstruction(DataRetrieve.Attribute("reason"), ConstructAttribute.AsIs(Fetch(List("reason"))))
      )
    ),
    List(
      Parameter("nino")
    ),
    Map(DataRetrieve.Attribute("riskScore") -> DataRetrieve.AttrType.Number),
    Some("https://github.com/hmrc/nino-gateway/blob/main/public/api/conf/1.0/docs/insights.md"),
    UrlDescriptor(
      urlPath = "/check/insights",
      destination = UrlDestination.MDTP
    ),
    None
  )

  val hmrcTaxRates = DataRetrieveDefinition(
    DataRetrieve.Type("hmrcTaxRates"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("regime"),
          ConstructAttribute.AsIs(Fetch(List("regime")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("code"),
          ConstructAttribute.AsIs(Fetch(List("code")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("rate"),
          ConstructAttribute.AsIs(Fetch(List("rate")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("startDate"),
          ConstructAttribute.AsIs(Fetch(List("startDate")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("endDate"),
          ConstructAttribute.AsIs(Fetch(List("endDate")))
        )
      )
    ),
    List(
      Parameter("regime"),
      Parameter("code"),
      Parameter("date", List.empty[String], DataRetrieve.ParamType.Date)
    ),
    Map(
      DataRetrieve.Attribute("regime")    -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("code")      -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("rate")      -> DataRetrieve.AttrType.Number,
      DataRetrieve.Attribute("startDate") -> DataRetrieve.AttrType.Date,
      DataRetrieve.Attribute("endDate")   -> DataRetrieve.AttrType.Date
    ),
    Some("https://github.com/hmrc/gform-frontend/blob/main/conf/lookup/HMRCTaxRates.csv"),
    UrlDescriptor(
      urlPath = "HMRCTaxRates.csv",
      destination = UrlDestination.GForm
    ),
    None
  )

  val delegatedAgentAuthVat = DataRetrieveDefinition(
    DataRetrieve.Type("delegatedAgentAuthVat"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("authorised"),
          ConstructAttribute.AsIs(Fetch(List("authorised"))),
          Some(
            AllowedValues(
              List("true", "false"),
              AllowedValueType.JsStringType,
              isRequired = true
            )
          )
        )
      )
    ),
    List(
      Parameter("vatRegistrationNumber")
    ),
    Map(
      DataRetrieve.Attribute("authorised") -> DataRetrieve.AttrType.String
    ),
    Some(
      "https://github.com/hmrc/agent-access-control?tab=readme-ov-file#get-agent-access-controlmtd-vat-authagentagentcodeclientvrn"
    ),
    UrlDescriptor(
      urlPath = "/auth/authorise",
      destination = UrlDestination.MDTP
    ),
    None
  )

  val delegatedAgentAuthPaye = DataRetrieveDefinition(
    DataRetrieve.Type("delegatedAgentAuthPaye"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("authorised"),
          ConstructAttribute.AsIs(Fetch(List("authorised"))),
          Some(
            AllowedValues(
              List("true", "false"),
              AllowedValueType.JsStringType,
              isRequired = true
            )
          )
        )
      )
    ),
    List(
      Parameter("payeReference")
    ),
    Map(
      DataRetrieve.Attribute("authorised") -> DataRetrieve.AttrType.String
    ),
    Some(
      "https://github.com/hmrc/agent-access-control?tab=readme-ov-file#get-agent-access-controlepaye-authagentagentcodeclientempref"
    ),
    UrlDescriptor(
      urlPath = "/auth/authorise",
      destination = UrlDestination.MDTP
    ),
    None
  )

  val bankAccountInsights = DataRetrieveDefinition(
    DataRetrieve.Type("bankAccountInsights"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("riskScore"),
          ConstructAttribute.AsIs(Fetch(List("riskScore")))
        ),
        AttributeInstruction(DataRetrieve.Attribute("reason"), ConstructAttribute.AsIs(Fetch(List("reason"))))
      )
    ),
    List(
      Parameter("sortCode"),
      Parameter("accountNumber")
    ),
    Map(DataRetrieve.Attribute("riskScore") -> DataRetrieve.AttrType.Number),
    Some("https://github.com/hmrc/bank-account-gateway/blob/main/public/api/conf/1.0/docs/insights/insights.md"),
    UrlDescriptor(
      urlPath = "/check/insights",
      destination = UrlDestination.MDTP
    ),
    None
  )

  val employments = DataRetrieveDefinition(
    DataRetrieve.Type("employments"),
    Attr.FromArray(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("employerName"),
          ConstructAttribute.AsIs(Fetch(List("employerName")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("sequenceNumber"),
          ConstructAttribute.AsIs(Fetch(List("sequenceNumber")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("worksNumber"),
          ConstructAttribute.AsIs(Fetch(List("worksNumber")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("taxDistrictNumber"),
          ConstructAttribute.AsIs(Fetch(List("taxDistrictNumber")))
        ),
        AttributeInstruction(DataRetrieve.Attribute("payeNumber"), ConstructAttribute.AsIs(Fetch(List("payeNumber")))),
        AttributeInstruction(DataRetrieve.Attribute("director"), ConstructAttribute.AsIs(Fetch(List("director"))))
      )
    ),
    List(
      Parameter("nino"),
      Parameter("taxYear", List.empty[String], DataRetrieve.ParamType.String)
    ),
    Map(DataRetrieve.Attribute("sequenceNumber") -> DataRetrieve.AttrType.Number),
    Some("https://admin.tax.service.gov.uk/integration-hub/apis/details/17eeaf42-11ba-44a9-92bb-8ceaf68d260d#details"),
    UrlDescriptor(
      urlPath = "/hip/ni-employments/{{nino}}/{{taxYear}}",
      destination = UrlDestination.GForm
    ),
    Some(
      UrlDescriptor(
        urlPath = "/paye/employment/employee/{{nino}}/tax-year/{{taxYear}}/employment-details",
        destination = UrlDestination.HIP
      )
    )
  )

  val hmrcRosmRegistrationCheck = DataRetrieveDefinition(
    DataRetrieve.Type("hmrcRosmRegistrationCheck"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("postalCode"),
          ConstructAttribute.Concat(
            List(
              Fetch(List("det", "address", "InternationalAddress", "postalCode")),
              Fetch(List("det", "address", "UkAddress", "postalCode"))
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("safeId"),
          ConstructAttribute.AsIs(Fetch(List("det", "safeId")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("organisationName"),
          ConstructAttribute.AsIs(Fetch(List("det", "orgOrInd", "Organisation", "organisationName")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("organisationType"),
          ConstructAttribute.AsIs(Fetch(List("det", "orgOrInd", "Organisation", "organisationType")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("isAGroup"),
          ConstructAttribute.AsIs(Fetch(List("det", "orgOrInd", "Organisation", "isAGroup")))
        )
      )
    ),
    List(
      Parameter("regime"),
      Parameter("utr")
    ),
    Map.empty,
    None,
    UrlDescriptor(
      urlPath = "/des/organisation/{{utr}}",
      destination = UrlDestination.GForm
    ),
    Some(
      UrlDescriptor(
        urlPath = "/registration/organisation/utr/{{utr}}",
        destination = UrlDestination.DES
      )
    )
  )

  val agentDetails = DataRetrieveDefinition(
    DataRetrieve.Type("agentDetails"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("agencyName"),
          ConstructAttribute.AsIs(Fetch(List("det", "success", "name")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("address_line_1"),
          ConstructAttribute.AsIs(Fetch(List("det", "success", "addr1")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("address_line_2"),
          ConstructAttribute.AsIs(Fetch(List("det", "success", "addr2")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("locality"),
          ConstructAttribute.AsIs(Fetch(List("det", "success", "addr3")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("region"),
          ConstructAttribute.AsIs(Fetch(List("det", "success", "addr4")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("postal_code"),
          ConstructAttribute.AsIs(Fetch(List("det", "success", "postcode")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("country"),
          ConstructAttribute.AsIs(Fetch(List("det", "success", "country")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("agencyAddress"),
          ConstructAttribute.Concat(
            List(
              Fetch(List("det", "success", "addr1")),
              Fetch(List("det", "success", "addr2")),
              Fetch(List("det", "success", "addr3")),
              Fetch(List("det", "success", "addr4")),
              Fetch(List("det", "success", "postcode")),
              Fetch(List("det", "success", "country"))
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("agencyEmail"),
          ConstructAttribute.AsIs(Fetch(List("det", "success", "email")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("agencyPhone"),
          ConstructAttribute.AsIs(Fetch(List("det", "success", "phone")))
        )
      )
    ),
    List(
      Parameter("agentReferenceNumber")
    ),
    Map.empty,
    Some("https://admin.tax.service.gov.uk/integration-hub/apis/details/ed3bdeb8-6db7-4c20-91c9-8b144aa1736b"),
    UrlDescriptor(
      urlPath = "/hip/agent-details/{{agentReferenceNumber}}",
      destination = UrlDestination.GForm
    ),
    Some(
      UrlDescriptor(
        urlPath = "/etmp/RESTAdapter/generic/agent/subscription/{{agentReferenceNumber}}",
        destination = UrlDestination.HIP
      )
    )
  )

  val niRefundClaim = DataRetrieveDefinition(
    DataRetrieve.Type("niRefundClaim"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("refundType"),
          ConstructAttribute.AsIs(Fetch(List("RefundDetails", "refundType")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("taxYear"),
          ConstructAttribute.AsIs(Fetch(List("RefundDetails", "taxYear")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("class2ContributionWeeks"),
          ConstructAttribute.AsIs(Fetch(List("RefundDetails", "class2ContributionWeeks")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("class3ContributionWeeks"),
          ConstructAttribute.AsIs(Fetch(List("RefundDetails", "class3ContributionWeeks")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("weeksOfCredits"),
          ConstructAttribute.AsIs(Fetch(List("RefundDetails", "weeksOfCredits")))
        )
      )
    ),
    List(
      Parameter("nino"),
      Parameter("claimReference")
    ),
    Map(
      DataRetrieve.Attribute("refundType")              -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("taxYear")                 -> DataRetrieve.AttrType.Number,
      DataRetrieve.Attribute("class2ContributionWeeks") -> DataRetrieve.AttrType.Number,
      DataRetrieve.Attribute("class3ContributionWeeks") -> DataRetrieve.AttrType.Number,
      DataRetrieve.Attribute("weeksOfCredits")          -> DataRetrieve.AttrType.Number
    ),
    Some("https://admin.tax.service.gov.uk/integration-hub/apis/details/bb28bb26-29cb-47a1-80f6-026435fd4b43"),
    UrlDescriptor(
      urlPath = "/hip/ni-claim-validation/{{nino}}/{{claimReference}}",
      destination = UrlDestination.GForm
    ),
    Some(
      UrlDescriptor(
        urlPath = "/ni/contributions/{{nino}}/claim/refund/{{claimReference}}",
        destination = UrlDestination.HIP
      )
    )
  )

  private val pegaCaseStatuses = List(
    "Resolved-Completed",
    "Resolved-Archived",
    "Resolved-Rejected",
    "New",
    "Open",
    "Open-OnHold",
    "Resolved-NotApplicable",
    "Closed-Completed",
    "Closed-ReturnDeselected",
    "New-Stock",
    "New-Distribute",
    "New-Build",
    "Return-Distribute",
    "Resolved-DueForDeletion",
    "Closed-Rejected",
    "Closed-Complete",
    "Pre-Open",
    "Returned-NewBuild",
    "Resolved-DueForPD1Deletion",
    "ResolvedDueForPD1Deletion",
    "Closed-Archived",
    "Closed-Deselected"
  )

  val caseflowCaseDetails = DataRetrieveDefinition(
    DataRetrieve.Type("caseflowCaseDetails"),
    Attr.FromObject(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("pyHTTPResponseCode"),
          ConstructAttribute.AsIs(Fetch(List("pyHTTPResponseCode"))),
          Some(
            AllowedValues(
              List("1"),
              AllowedValueType.JsNumberType,
              isRequired = false
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("caseStatus"),
          ConstructAttribute.AsIs(Fetch(List("caseStatus"))),
          Some(
            AllowedValues(
              "*" :: pegaCaseStatuses,
              AllowedValueType.JsStringType,
              isRequired = false
            )
          )
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("oudnStatus"),
          ConstructAttribute.AsIs(Fetch(List("oudnStatus")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("resolvedTimestamp"),
          ConstructAttribute.AsIs(Fetch(List("resolvedTimestamp")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("error"),
          ConstructAttribute.AsIs(Fetch(List("error"))),
          Some(
            AllowedValues(
              List("CASE_ID_VALIDATION_ERROR"),
              AllowedValueType.JsStringType,
              isRequired = false
            )
          )
        )
      )
    ),
    List(
      Parameter("caseId")
    ),
    Map(
      DataRetrieve.Attribute("pyHTTPResponseCode") -> DataRetrieve.AttrType.Number,
      DataRetrieve.Attribute("caseStatus")         -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("oudnStatus")         -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("resolvedTimestamp")  -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("error")              -> DataRetrieve.AttrType.String //gform-frontend exceptional response value
    ),
    Some(
      "https://admin.tax.service.gov.uk/integration-hub/apis/view-specification/61cffebd-1f98-4424-b048-f974e77a64f1/test"
    ),
    UrlDescriptor(
      urlPath = "/hip/caseflow-case-details/{{caseId}}",
      destination = UrlDestination.GForm
    ),
    Some(
      UrlDescriptor(
        urlPath = "/compliance/civil-investigation-and-avoidance/api/CFSSuite/v1/CaseDetails/{{caseId}}",
        destination = UrlDestination.HIP
      )
    )
  )

  val ftaManageEmails = DataRetrieveDefinition(
    DataRetrieve.Type("ftaManageEmails"),
    Attr.FromArray(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("primaryEmail"),
          ConstructAttribute.AsIs(Fetch(List("primaryEmail")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("secondaryEmail"),
          ConstructAttribute.AsIs(Fetch(List("secondaryEmail")))
        )
      )
    ),
    List(
      Parameter("eori")
    ),
    Map(
      DataRetrieve.Attribute("primaryEmail")   -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("secondaryEmail") -> DataRetrieve.AttrType.String
    ),
    Some(
      "https://admin.tax.service.gov.uk/integration-hub/apis/view-specification/a62f3c98-ec18-458a-a1a9-f959e6f1051e#section/Service-Description"
    ),
    UrlDescriptor(
      urlPath = "/if/fta/manageemails/v1?eori={{eori}}",
      destination = UrlDestination.GForm
    ),
    Some(
      UrlDescriptor(
        urlPath = "/fta/manageemails/v1?eori={{eori}}&authtype=INFT",
        destination = UrlDestination.IF
      )
    )
  )

  val ftaVerifyPodStatus = DataRetrieveDefinition(
    DataRetrieve.Type("ftaVerifyPodStatus"),
    Attr.FromArray(
      List(
        AttributeInstruction(
          DataRetrieve.Attribute("matchFound"),
          ConstructAttribute.AsIs(Fetch(List("matchFound")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("matchNotFoundReason"),
          ConstructAttribute.AsIs(Fetch(List("matchNotFoundReason")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("exporterCompanyName"),
          ConstructAttribute.AsIs(Fetch(List("exporterCompanyName")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("podReference"),
          ConstructAttribute.AsIs(Fetch(List("podReference")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("currentRegistrationStatus"),
          ConstructAttribute.AsIs(Fetch(List("currentRegistrationStatus")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("periodStatus"),
          ConstructAttribute.AsIs(Fetch(List("periodStatus")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("periodValidFrom"),
          ConstructAttribute.AsIs(Fetch(List("periodValidFrom")))
        ),
        AttributeInstruction(
          DataRetrieve.Attribute("periodValidTo"),
          ConstructAttribute.AsIs(Fetch(List("periodValidTo")))
        )
      )
    ),
    List(
      Parameter("podReference")
    ),
    Map(
      DataRetrieve.Attribute("matchFound")                -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("matchNotFoundReason")       -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("exporterCompanyName")       -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("podReference")              -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("currentRegistrationStatus") -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("periodStatus")              -> DataRetrieve.AttrType.String,
      DataRetrieve.Attribute("periodValidFrom")           -> DataRetrieve.AttrType.Date,
      DataRetrieve.Attribute("periodValidTo")             -> DataRetrieve.AttrType.Date
    ),
    Some(
      // TODO: Update with the correct link when available
      "https://jira.tools.tax.service.gov.uk/browse/GFORMS-5107"
    ),
    UrlDescriptor(
      urlPath = "/if/fta/verifypodstatus/{{podReference}}/v1",
      destination = UrlDestination.GForm
    ),
    Some(
      UrlDescriptor(
        urlPath = "/fta/verifystatus/{{podReference}}/v1",
        destination = UrlDestination.IF
      )
    )
  )

  private val ftaPodAuthorisationDetailsAttributes: List[(String, DataRetrieve.AttrType)] = List(
    "emailConsent"               -> DataRetrieve.AttrType.String,
    "exporterEori"               -> DataRetrieve.AttrType.String,
    "exporterFullName"           -> DataRetrieve.AttrType.String,
    "exporterAddressName"        -> DataRetrieve.AttrType.String,
    "exporterStreetAndNumber"    -> DataRetrieve.AttrType.String,
    "exporterPostCode"           -> DataRetrieve.AttrType.String,
    "exporterCity"               -> DataRetrieve.AttrType.String,
    "exporterCountryCode"        -> DataRetrieve.AttrType.String,
    "yourDetailsFullName"        -> DataRetrieve.AttrType.String,
    "yourDetailsAddressLine1"    -> DataRetrieve.AttrType.String,
    "yourDetailsAddressLine2"    -> DataRetrieve.AttrType.String,
    "yourDetailsPostCode"        -> DataRetrieve.AttrType.String,
    "yourDetailsCity"            -> DataRetrieve.AttrType.String,
    "yourDetailsCountry"         -> DataRetrieve.AttrType.String,
    "yourDetailsTelephoneNumber" -> DataRetrieve.AttrType.String,
    "yourDetailsEmailAddress"    -> DataRetrieve.AttrType.String,
    "exporterActivity"           -> DataRetrieve.AttrType.String,
    "version"                    -> DataRetrieve.AttrType.Number,
    // ISO-8601 date-time with nanoseconds (e.g. 2026-10-05T22:28:58.303182443Z), not a LocalDate, so kept as String.
    // Must be passed back unchanged in the FTAPOD2 POST, where PDS uses it for its stale data check (409 on mismatch).
    "lastPodAuthModifiedDate" -> DataRetrieve.AttrType.String,
    "hs4Code"                 -> DataRetrieve.AttrType.String,
    "goodsDescription"        -> DataRetrieve.AttrType.String,
    // Only populated by gform-frontend exceptional responses for 400 business failures, with a fixed value per
    // known PDS validationMessage. PDS failure codes have not been decided yet, so failureCode is not exposed.
    "businessFailure" -> DataRetrieve.AttrType.String
  )

  val ftaPodAuthorisationDetails = DataRetrieveDefinition(
    DataRetrieve.Type("ftaPodAuthorisationDetails"),
    Attr.FromArray(
      ftaPodAuthorisationDetailsAttributes.map { case (name, _) =>
        AttributeInstruction(
          DataRetrieve.Attribute(name),
          ConstructAttribute.AsIs(Fetch(List(name)))
        )
      }
    ),
    List(
      Parameter("podReference")
    ),
    ftaPodAuthorisationDetailsAttributes.map { case (name, attrType) =>
      DataRetrieve.Attribute(name) -> attrType
    }.toMap,
    Some(
      // TODO: Update with the correct link when available
      "https://jira.tools.tax.service.gov.uk/browse/GFORMS-5108"
    ),
    UrlDescriptor(
      urlPath = "/if/fta/maintainpodauthorisationdetails/{{podReference}}/v1",
      destination = UrlDestination.GForm
    ),
    Some(
      // TODO: Placeholder until the IF endpoint for FTAPOD2 (maintainPodAuthorisationDetails) is available
      UrlDescriptor(
        urlPath = "/fta/maintainPodAuthorisationDetails/{{podReference}}/v1",
        destination = UrlDestination.IF
      )
    )
  )

  val staticDefinitions = DataRetrieveDefinitions(
    List(
      validateBankDetails,
      businessBankAccountExistence,
      personalBankAccountExistenceWithName,
      personalBankAccountExistence,
      companyHouseProfile,
      companyHouseActiveOfficers,
      companyHouseInsolvency,
      ninoInsights,
      bankAccountInsights,
      employments,
      hmrcRosmRegistrationCheck,
      agentDetails,
      hmrcTaxRates,
      delegatedAgentAuthVat,
      delegatedAgentAuthPaye,
      niRefundClaim,
      caseflowCaseDetails,
      ftaManageEmails,
      ftaVerifyPodStatus,
      ftaPodAuthorisationDetails
    )
  )

  private def findDefinition(tpe: DataRetrieve.Type): Option[DataRetrieveDefinition] =
    staticDefinitions.definitions.find(_.tpe == tpe)

  def dataRetrieveDateAttrs(): List[String] =
    staticDefinitions.definitions.flatMap {
      _.attrTypeMapping.collect { case (attr, AttrType.Date) =>
        attr.name
      }
    }

  private case class PopulateAtlJson(id: String, mapping: Map[String, String])

  private object PopulateAtlJson {
    implicit val populateAtlJsonFormat: Format[PopulateAtlJson] = Json.format
  }

  def read(json: JsValue): Opt[DataRetrieve] = {

    def getPopulateAtl(jsonOpt: Option[PopulateAtlJson]): Opt[Option[PopulateATL]] = {

      def getMappings(json: PopulateAtlJson): Either[UnexpectedState, Map[FormComponentId, Expr]] = {
        val seqOfOptExpressions = json.mapping.toSeq.map { case (key, value) =>
          FormComponentId(key) -> ValueParser.validateWithParser(value, ValueParser.expr)
        }

        val (errors, exprs) =
          seqOfOptExpressions.foldLeft(
            (Seq(): Seq[(FormComponentId, UnexpectedState)], Seq(): Seq[(FormComponentId, Expr)])
          ) {
            case ((errorsAcc, acc), (key, Left(unexpectedState))) =>
              (errorsAcc :+ (key -> unexpectedState)) -> acc
            case ((errorsAcc, acc), (key, Right(expr))) =>
              errorsAcc -> (acc :+ (key -> expr))
          }

        errors match {
          case Seq() => Right(exprs.toMap)
          case errors =>
            val errorStr =
              UnexpectedState(
                errors
                  .map { case (key, error) =>
                    s"""Error at key: $key
                       |${error.error}
                       |""".stripMargin
                  }
                  .mkString("\n")
              )
            Left(
              UnexpectedState(
                s"""
              |populateAtl data retrieve parameter parsing error.
              |$errorStr
              |""".strip
              )
            )
        }
      }

      def getPopulateAtlOpt(json: PopulateAtlJson) =
        getMappings(json).map { mappings =>
          PopulateATL(
            AddToListId(FormComponentId(json.id)),
            mappings
          )
        }

      jsonOpt match {
        case Some(populateAtlJson) => getPopulateAtlOpt(populateAtlJson).map(Some(_))
        case None                  => Right(None)
      }

    }

    for {
      typeValue <- DataRetrieve.opt[String](json, "type").map(DataRetrieve.Type(_))
      idValue   <- DataRetrieve.opt[String](json, "id").map(DataRetrieveId(_))
      definition = findDefinition(typeValue).get
      parameters <- DataRetrieve.opt[JsObject](json, "parameters")
      params <-
        definition.parameters.traverse[Opt, DataRetrieve.ParamExpr] { parameter =>
          DataRetrieve
            .opt[String](parameters, parameter.name)
            .flatMap { paramStrExpr =>
              ValueParser.validateWithParser(paramStrExpr, ValueParser.expr)
            }
            .map(expr => ParamExpr(parameter, expr))
        }
      `if`                <- DataRetrieve.optOption[IncludeIf](json, "if")
      maxFailedAttempts   <- DataRetrieve.optOption[Int](json, "maxFailedAttempts")
      failureResetMinutes <- DataRetrieve.optOption[Int](json, "failureCountResetMinutes")
      callOnNoChange      <- DataRetrieve.optOption[Boolean](json, "callOnNoChange").map(_.getOrElse(false))
      populateAtlJson     <- DataRetrieve.optOption[PopulateAtlJson](json, "populateATL")
      populateAtl         <- getPopulateAtl(populateAtlJson)
    } yield DataRetrieve(
      tpe = typeValue,
      id = idValue,
      attributes = definition.attributes,
      attrTypeMapping = definition.attrTypeMapping,
      params = params,
      `if` = `if`,
      maxFailedAttempts = maxFailedAttempts,
      failureCountResetMinutes = failureResetMinutes,
      callOnNoChange = callOnNoChange,
      populateATL = populateAtl,
      urlFrontend = definition.urlFrontend,
      urlBackend = definition.urlBackend
    )

  }

}
