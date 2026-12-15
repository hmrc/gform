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

package uk.gov.hmrc.gform.sharedmodel.formtemplate.generators
import uk.gov.hmrc.gform.sharedmodel.formtemplate.{ ScopedExpr }
import org.scalacheck.Gen
import uk.gov.hmrc.gform.sharedmodel.EmailVerifierService
import uk.gov.hmrc.gform.sharedmodel.form.{ FormId, FormStatus }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.Expr
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.DestinationIncludeIf.HandlebarValue
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.{ DataOutputFormat, Destination, DestinationId, DestinationIncludeIf, ProjectId, TemplateType }
import uk.gov.hmrc.gform.sharedmodel.notifier.{ NotifierPersonalisationFieldId, NotifierTemplateId }
import uk.gov.hmrc.gform.sharedmodel.sdes.SdesDestination
import uk.gov.hmrc.gform.sharedmodel.sdes.SdesDestination.{ Caseflow, DataStore, DataStoreLegacy, Dms, HmrcIlluminate, InfoArchive, Pega }

trait DestinationGen {
  def destinationIdGen: Gen[DestinationId] =
    for {
      f <- Gen.alphaChar
      r <- Gen.alphaNumStr
    } yield DestinationId(f.toString + r)

  def dmsFormIdGen: Gen[String] = PrimitiveGen.nonEmptyAlphaNumStrGen.map(_.take(12))
  def classificationTypeGen: Gen[String] = PrimitiveGen.nonEmptyAlphaNumStrGen
  def customerIdGen: Gen[Expr] = ExprGen.exprGen()
  def businessAreaGen: Gen[String] = PrimitiveGen.nonEmptyAlphaNumStrGen
  def signatureGen: Gen[String] = PrimitiveGen.nonEmptyAsciiPrintableString
  def projectIdGen: Gen[ProjectId] = PrimitiveGen.nonEmptyAlphaNumStrGen.map(ProjectId(_))
  def dmsSdesDestinationGen: Gen[SdesDestination] = Gen.frequency(8 -> Dms, 1 -> Caseflow, 1 -> Pega)

  def hmrcDmsGen: Gen[Destination.HmrcDms] =
    for {
      id                   <- destinationIdGen
      routing              <- dmsSdesDestinationGen
      dmsFormId            <- dmsFormIdGen
      customerId           <- customerIdGen
      classificationType   <- classificationTypeGen
      businessArea         <- businessAreaGen
      includeIf            <- includeIfGen()
      failOnError          <- PrimitiveGen.booleanGen
      formdataXml          <- PrimitiveGen.booleanGen
      backscan             <- Gen.option(PrimitiveGen.booleanGen)
      instructionPdfFields <- Gen.option(InstructionPdfFieldsGen.instructionPdfFieldsGen)
    } yield Destination
      .HmrcDms(
        id,
        routing,
        dmsFormId,
        ScopedExpr.normal(customerId),
        classificationType,
        businessArea,
        includeIf,
        failOnError,
        Some(DataOutputFormat.XML),
        formdataXml,
        backscan,
        instructionPdfFields,
        None,
        None,
        TemplateType.XML,
        None,
        None,
        None,
        None
      )

  def submissionConsolidatorGen: Gen[Destination.SubmissionConsolidator] =
    for {
      id          <- destinationIdGen
      projectId   <- projectIdGen
      customerId  <- customerIdGen
      includeIf   <- includeIfGen()
      failOnError <- PrimitiveGen.booleanGen
      formData <- Gen.option(for {
                    id    <- Gen.alphaStr.suchThat(_.nonEmpty)
                    value <- Gen.alphaNumStr.suchThat(_.nonEmpty)
                  } yield s"""[{"id": "$id", "value": "$value"}]""")
    } yield Destination
      .SubmissionConsolidator(id, projectId, ScopedExpr.normal(customerId), formData, includeIf, failOnError)

  def hmrcDmsGen(
    includeIf: Option[DestinationIncludeIf] = None,
    failOnError: Option[Boolean] = None
  ): Gen[Destination.HmrcDms] =
    hmrcDmsGen.map { g =>
      g.copy(
        includeIf = includeIf.getOrElse(HandlebarValue("true")),
        failOnError = failOnError.getOrElse(g.failOnError)
      )
    }

  def handlebarsHttpApiGen: Gen[Destination.HandlebarsHttpApi] =
    for {
      id                  <- destinationIdGen
      profile             <- ProfileNameGen.profileGen
      uri                 <- PrimitiveGen.urlContextPathGen
      method              <- HttpMethodGen.httpMethodGen
      payload             <- Gen.option(PrimitiveGen.nonEmptyAlphaNumStrGen).map(_.map(s => s""""$s""""))
      payloadType         <- TemplateTypeGen.templateTypeGen
      includeIf           <- includeIfGen()
      failOnError         <- PrimitiveGen.booleanGen
      multiRequestPayload <- PrimitiveGen.booleanGen
    } yield Destination.HandlebarsHttpApi(
      id,
      profile,
      uri,
      method,
      payload,
      payloadType,
      includeIf,
      failOnError,
      multiRequestPayload,
      None,
      None,
      Map.empty,
      false,
      None,
      None
    )

  def sdesDestinationGen = Gen.oneOf(List(Dms, HmrcIlluminate, DataStoreLegacy, DataStore, InfoArchive, Caseflow, Pega))
  def taxpayerIdGen: Gen[Expr] = ExprGen.exprGen()

  def dataStoreGen: Gen[Destination.DataStore] =
    for {
      id                       <- destinationIdGen
      destination              <- sdesDestinationGen
      includeIf                <- includeIfGen()
      failOnError              <- PrimitiveGen.booleanGen
      formId                   <- dmsFormIdGen
      taxpayerId               <- taxpayerIdGen
      includeSessionInfo       <- PrimitiveGen.booleanGen
      handlebarPayload         <- PrimitiveGen.booleanGen
      formDataPayload          <- PrimitiveGen.booleanGen
      validateHandlebarPayload <- PrimitiveGen.booleanGen
    } yield Destination
      .DataStore(
        id,
        destination,
        includeIf,
        failOnError,
        FormId(formId),
        "1",
        ScopedExpr.normal(taxpayerId),
        "regime",
        includeSessionInfo,
        handlebarPayload,
        formDataPayload,
        None,
        None,
        validateHandlebarPayload,
        None,
        None,
        None
      )

  def infoArchiveGen: Gen[Destination.InfoArchive] =
    for {
      id               <- destinationIdGen
      includeIf        <- includeIfGen()
      failOnError      <- PrimitiveGen.booleanGen
      formId           <- dmsFormIdGen
      paymentReference <- ExprGen.exprGen()
      nino             <- Gen.option(ExprGen.exprGen())
      utr              <- Gen.option(ExprGen.exprGen())
      postalCode       <- Gen.option(ExprGen.exprGen())
    } yield Destination
      .InfoArchive(
        id,
        includeIf,
        failOnError,
        FormId(formId),
        ScopedExpr.normal(paymentReference),
        nino.map(ScopedExpr.normal),
        utr.map(ScopedExpr.normal),
        postalCode.map(ScopedExpr.normal)
      )

  def handlebarsHttpApiGen(
    includeIf: Option[DestinationIncludeIf] = None,
    failOnError: Option[Boolean] = None
  ): Gen[Destination.HandlebarsHttpApi] =
    handlebarsHttpApiGen.map { g =>
      g.copy(
        includeIf = includeIf.getOrElse(HandlebarValue("true")),
        failOnError = failOnError.getOrElse(g.failOnError)
      )
    }

  def stateTransitionGen: Gen[Destination.StateTransition] =
    for {
      id            <- destinationIdGen
      includeIf     <- includeIfGen()
      failOnError   <- PrimitiveGen.booleanGen
      requiredState <- FormGen.formStatusGen
    } yield Destination.StateTransition(id, requiredState, includeIf, failOnError)

  def stateTransitionGen(
    includeIf: Option[DestinationIncludeIf] = None,
    failOnError: Option[Boolean] = None,
    requiredState: Option[FormStatus] = None
  ): Gen[Destination.StateTransition] =
    stateTransitionGen.map { st =>
      st.copy(
        requiredState = requiredState.getOrElse(st.requiredState),
        includeIf = includeIf.getOrElse(HandlebarValue("true")),
        failOnError = failOnError.getOrElse(st.failOnError)
      )
    }

  def logGen: Gen[Destination.Log] =
    for {
      id <- destinationIdGen
    } yield Destination.Log(id)

  def emailGen: Gen[Destination.Email] =
    for {
      id              <- destinationIdGen
      emailTemplateId <- PrimitiveGen.nonEmptyAlphaNumStrGen.map(NotifierTemplateId(_))
      includeIf       <- includeIfGen()
      to              <- FormComponentGen.formComponentIdGen
      personalisation <- PrimitiveGen.possiblyEmptyMapGen(
                           PrimitiveGen.nonEmptyAlphaNumStrGen.map(NotifierPersonalisationFieldId(_)),
                           FormComponentGen.formComponentIdGen
                         )
      failOnError <- PrimitiveGen.booleanGen
    } yield Destination.Email(
      id,
      EmailVerifierService.Notify(emailTemplateId, None),
      includeIf,
      failOnError,
      to,
      personalisation
    )

  def pegaGen: Gen[Destination.PegaApi] =
    for {
      id          <- destinationIdGen
      includeIf   <- includeIfGen()
      failOnError <- PrimitiveGen.booleanGen
      caseId      <- ExprGen.exprGen()
    } yield Destination.PegaApi(
      id,
      includeIf,
      failOnError,
      ScopedExpr.normal(caseId)
    )

  def niRefundGen: Gen[Destination.NiRefundClaimApi] =
    for {
      id                   <- destinationIdGen
      includeIf            <- includeIfGen()
      failOnError          <- PrimitiveGen.booleanGen
      bankAccountName      <- ExprGen.exprGen()
      sortCode             <- ExprGen.exprGen()
      accountNumber        <- ExprGen.exprGen()
      rollNumber           <- Gen.option(ExprGen.exprGen())
      refundClaimReference <- ExprGen.exprGen()
      nino                 <- ExprGen.exprGen()
    } yield Destination.NiRefundClaimApi(
      id,
      includeIf,
      failOnError,
      ScopedExpr.normal(bankAccountName),
      ScopedExpr.normal(sortCode),
      ScopedExpr.normal(accountNumber),
      rollNumber.map(ScopedExpr.normal),
      ScopedExpr.normal(refundClaimReference),
      ScopedExpr.normal(nino)
    )

  def destinationGen: Gen[Destination] =
    Gen.oneOf(
      hmrcDmsGen,
      handlebarsHttpApiGen,
      stateTransitionGen,
      logGen,
      emailGen,
      submissionConsolidatorGen,
      pegaGen,
      niRefundGen
    )

  def destinationWithFixedIdGen(id: DestinationId): Gen[Destination] = hmrcDmsGen.map(_.copy(id = id))

  def includeIfGen(): Gen[DestinationIncludeIf] =
    Gen.oneOf(Gen.alphaNumStr, Gen.const("true"), Gen.const("false")).map(HandlebarValue)
}

object DestinationGen extends DestinationGen
