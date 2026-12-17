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

import uk.gov.hmrc.gform.sharedmodel.formtemplate.{ ScopedBooleanExpr, ScopedExpr }
import cats.data.NonEmptyList
import cats.syntax.eq._
import org.scalatest.prop.Tables.Table
import org.scalatestplus.scalacheck.ScalaCheckDrivenPropertyChecks
import uk.gov.hmrc.gform.Spec
import uk.gov.hmrc.gform.core.{ Invalid, Valid }
import uk.gov.hmrc.gform.nrs.BusinessId
import uk.gov.hmrc.gform.sharedmodel.HandlebarsSchemaId
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.DestinationIncludeIf.{ HandlebarValue, IncludeIfValue }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations._
import uk.gov.hmrc.gform.sharedmodel.formtemplate.generators.PrimitiveGen._
import uk.gov.hmrc.gform.sharedmodel.formtemplate.{ Constant, Equals, FormComponentId, FormCtx, IncludeIf }
import uk.gov.hmrc.gform.sharedmodel.sdes.SdesDestination
import uk.gov.hmrc.gform.sharedmodel.sdes.SdesDestination.{ Caseflow, Pega }

class DestinationsValidatorSpec extends Spec with ScalaCheckDrivenPropertyChecks {

  private val nrsOrchestrator = Destination.NRSOrchestrator(
    DestinationId("nrsOrchestrator"),
    HandlebarValue("true"),
    failOnError = true,
    BusinessId("vap"),
    "notableEvent",
    Map.empty
  )

  "validateUniqueDestinationIds" should "return an error when there are duplicate ids" in {
    forAll(destinationIdGen, destinationIdGen) { (id1, id2) =>
      whenever(id1 =!= id2) {
        forAll(
          oneOrMoreGen(destinationWithFixedIdGen(id1)),
          oneOrMoreGen(destinationWithFixedIdGen(id1)),
          oneOrMoreGen(destinationWithFixedIdGen(id2)),
          oneOrMoreGen(destinationWithFixedIdGen(id2)),
          destinationGen.filter { d =>
            val allIds = DestinationsValidator.extractIds(d).toList
            allIds.toSet.size == allIds.size && // Guard against duplicate ids in composite destination
            allIds.toSet.intersect(Set(id1, id2)).isEmpty
          }
        ) { (d1WithId1, d2WithId1, d1WithId2, d2WithId2, uniqueD) =>
          val destinations =
            Destinations
              .DestinationList(
                uniqueD :: d1WithId1 ::: d2WithId1 ::: d1WithId2 ::: d2WithId2,
                ackSection,
                Some(decSection)
              )

          DestinationsValidator.validateUniqueDestinationIds(destinations) should be(
            Invalid(DestinationsValidator.someDestinationIdsAreUsedMoreThanOnce(Set(id1, id2)))
          )
        }
      }
    }
  }

  it should "not return an error when there are no duplicate ids" in {
    forAll(destinationGen, destinationGen) { (d1, d2) =>
      val d1Ids = DestinationsValidator.extractIds(d1).toList
      val d2Ids = DestinationsValidator.extractIds(d2).toList

      val d1IdsSet = d1Ids.toSet
      val d2IdsSet = d2Ids.toSet

      whenever(d1Ids.size == d1IdsSet.size && d2Ids.size == d2IdsSet.size && d1IdsSet.intersect(d2IdsSet).isEmpty) {
        DestinationsValidator.validateUniqueDestinationIds(
          Destinations.DestinationList(NonEmptyList.of(d1, d2), ackSection, Some(decSection))
        ) should be(Valid)
      }
    }
  }

  "validateSuccessfulSubmissionDestinations" should "return an error when only log and nrsOrchestrator destinations are defined" in {
    val destinations = NonEmptyList.of(Destination.Log(DestinationId("log")), nrsOrchestrator)

    DestinationsValidator.validateSuccessfulSubmissionDestinations(
      destinationList.copy(destinations = destinations)
    ) shouldBe Invalid(DestinationsValidator.noDestinationCountsTowardsSuccessfulSubmission)
  }

  it should "pass validation when a destination which counts towards a successful submission is defined" in {
    val destinations = NonEmptyList.of(Destination.Log(DestinationId("log")), nrsOrchestrator, hmrcDms)

    DestinationsValidator.validateSuccessfulSubmissionDestinations(
      destinationList.copy(destinations = destinations)
    ) shouldBe Valid
  }

  "validateNoGroupInDeclaration" should "return an error when there is a Group component in Declaration section" in {
    val groupComponentId = DestinationsValidator.extractGroupComponentId(
      destinationListWithGroupComponentInDecSection.declarationSection.toList.flatMap(_.fields)
    )

    DestinationsValidator.validateNoGroupInDeclaration(destinationListWithGroupComponentInDecSection) should be(
      groupComponentId match {
        case Some(id) => Invalid(DestinationsValidator.groupComponentInDeclaration(id))
        case None     => Valid
      }
    )
  }

  it should "pass validation when there is not a Group component in Declaration section" in {
    DestinationsValidator.validateNoGroupInDeclaration(destinationList) should be(Valid)
  }

  "validateDestinationIncludeIfs" should "return an error when destinations have the different type of includeIf statements" in {
    val destinations = NonEmptyList.of(
      hmrcDms.copy(includeIf =
        IncludeIfValue(IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldA")), Constant("1")))))
      ),
      hmrcDms.copy(includeIf = HandlebarValue("${empName = ''}"))
    )

    DestinationsValidator.validateDestinationIncludeIfs(
      destinationList.copy(destinations = destinations)
    ) shouldBe Invalid(
      "IncludeIf statements in hmrcDms destinations are not valid. Destinations 'includeIf' must be either all 'gform expressions' ie. ${...} or all 'handlebar expressions' ie. {{...}}. It cannot be mix of both."
    )
  }

  "validateDestinationIncludeIfs" should "pass validation when both are includeIf statement" in {
    val destinations = NonEmptyList.of(
      hmrcDms.copy(includeIf =
        IncludeIfValue(IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldA")), Constant("1")))))
      ),
      hmrcDms.copy(includeIf =
        IncludeIfValue(IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldA")), Constant("2")))))
      )
    )

    DestinationsValidator.validateDestinationIncludeIfs(destinationList.copy(destinations = destinations)) should be(
      Valid
    )
  }

  "validateDestinationIncludeIfs" should "pass validation when both are handlebar statement" in {
    val destinations = NonEmptyList.of(
      hmrcDms.copy(includeIf = HandlebarValue("{{isNotNull empName}}")),
      hmrcDms.copy(includeIf = HandlebarValue("{{isNull empName}}"))
    )

    DestinationsValidator.validateDestinationIncludeIfs(destinationList.copy(destinations = destinations)) should be(
      Valid
    )
  }

  "validateDestinationIncludeIfs" should "pass validation when both are handlebar statement in the same destination type" in {
    val destinations = NonEmptyList.of(
      hmrcDms.copy(includeIf = HandlebarValue("{{isNotNull empName}}")),
      hmrcDms.copy(includeIf = HandlebarValue("{{isNull empName}}")),
      dataStore.copy(includeIf =
        IncludeIfValue(IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldA")), Constant("1")))))
      )
    )

    DestinationsValidator.validateDestinationIncludeIfs(destinationList.copy(destinations = destinations)) should be(
      Valid
    )
  }

  "validateSubmissionPrefix" should "validate submission prefixes correctly" in {
    val table = Table(
      ("destinations", "expected"),
      (
        NonEmptyList.of(
          hmrcDms.copy(submissionPrefix = Some("P1")),
          hmrcDms,
          hmrcDms.copy(submissionPrefix = Some("P2"))
        ),
        Invalid(
          "hmrcDms destinations must all have submissionPrefix or all not have submissionPrefix. It cannot be mix of both."
        )
      ),
      (
        NonEmptyList.of(
          hmrcDms.copy(submissionPrefix = Some("P1")),
          hmrcDms.copy(submissionPrefix = Some("P2")),
          hmrcDms.copy(submissionPrefix = Some("P1"))
        ),
        Invalid("hmrcDms destinations must all have a unique submissionPrefix.")
      ),
      (
        NonEmptyList.of(
          hmrcDms.copy(submissionPrefix = Some("P1")),
          hmrcDms.copy(submissionPrefix = Some("P2")),
          hmrcDms.copy(submissionPrefix = Some("P3"))
        ),
        Valid
      ),
      (
        NonEmptyList.of(
          hmrcDms,
          hmrcDms
        ),
        Invalid("Multiple hmrcDms destinations with default includeIf expression must also include a submissionPrefix.")
      ),
      (
        NonEmptyList.of(
          hmrcDms,
          hmrcDms.copy(routing = Caseflow, caseId = Some(ScopedExpr.normal(Constant("expr"))))
        ),
        Invalid(
          "hmrcDms destinations must all have submissionPrefix if there is a mixture of Caseflow, Pega and DMS routings."
        )
      ),
      (
        NonEmptyList.of(
          hmrcDms.copy(routing = Pega),
          hmrcDms.copy(routing = Caseflow, caseId = Some(ScopedExpr.normal(Constant("expr"))))
        ),
        Invalid(
          "hmrcDms destinations must all have submissionPrefix if there is a mixture of Caseflow, Pega and DMS routings."
        )
      ),
      (
        NonEmptyList.of(
          hmrcDms,
          hmrcDms.copy(routing = Pega)
        ),
        Invalid(
          "hmrcDms destinations must all have submissionPrefix if there is a mixture of Caseflow, Pega and DMS routings."
        )
      ),
      (
        NonEmptyList.of(
          hmrcDms.copy(routing = Pega, submissionPrefix = Some("P1")),
          hmrcDms.copy(routing = Caseflow, caseId = Some(ScopedExpr.normal(Constant("expr"))))
        ),
        Invalid(
          "hmrcDms destinations must all have submissionPrefix if there is a mixture of Caseflow, Pega and DMS routings."
        )
      ),
      (
        NonEmptyList.of(
          hmrcDms.copy(submissionPrefix = Some("P1")),
          hmrcDms.copy(routing = Pega, submissionPrefix = Some("P2")),
          hmrcDms
            .copy(routing = Caseflow, caseId = Some(ScopedExpr.normal(Constant("expr"))), submissionPrefix = Some("P3"))
        ),
        Valid
      ),
      (
        NonEmptyList.of(
          hmrcDms.copy(includeIf = HandlebarValue("{{isNotNull empName}}")),
          hmrcDms.copy(includeIf = HandlebarValue("{{isNull empName}}"))
        ),
        Valid
      )
    ) // TODO

    org.scalatest.prop.TableDrivenPropertyChecks.forAll(table) { (destinations, expected) =>
      val result = DestinationsValidator.validateSubmissionPrefix(destinationList.copy(destinations = destinations))
      result should be(expected)
    }
  }

  "validateCaseflow" should "validate hmrcDms destinations with Caseflow routing correctly" in {
    val table = Table(
      ("destinations", "expected"),
      (
        NonEmptyList.of(
          hmrcDms.copy(routing = Caseflow, caseId = Some(ScopedExpr.normal(Constant("expr"))))
        ),
        Valid
      ),
      (
        NonEmptyList.of(
          hmrcDms.copy(routing = Caseflow, caseId = Some(ScopedExpr.normal(Constant("expr")))),
          hmrcDms
        ),
        Valid
      ),
      (
        NonEmptyList.of(
          hmrcDms.copy(routing = Caseflow, caseId = Some(ScopedExpr.normal(Constant("expr")))),
          hmrcDms.copy(routing = Caseflow, caseId = Some(ScopedExpr.normal(Constant("expr"))))
        ),
        Valid
      ),
      (
        NonEmptyList.of(
          hmrcDms.copy(routing = Caseflow)
        ),
        Invalid(
          "Caseflow destination 'TestHmrcDmsId' must have caseId expression defined."
        )
      )
    )

    org.scalatest.prop.TableDrivenPropertyChecks.forAll(table) { (destinations, expected) =>
      val result = DestinationsValidator.validateCaseflow(destinationList.copy(destinations = destinations))
      result should be(expected)
    }
  }

  "validateDataStore" should "validate DataStore destinations with DataStore and DataStoreScr routing correctly" in {
    val table = Table(
      ("destinations", "expected"),
      (
        NonEmptyList.of(
          dataStore.copy(routing = SdesDestination.DataStore)
        ),
        Valid
      ),
      (
        NonEmptyList.of(
          dataStore.copy(routing = SdesDestination.DataStoreScr)
        ),
        Valid
      ),
      (
        NonEmptyList.of(
          dataStore.copy(routing = SdesDestination.DataStore),
          dataStore.copy(routing = SdesDestination.DataStore)
        ),
        Invalid(
          "Only one DataStore destination can be routed to; multiple definitions must have exclusive includeIf expressions."
        )
      ),
      (
        NonEmptyList.of(
          dataStore.copy(routing = SdesDestination.DataStoreScr),
          dataStore.copy(routing = SdesDestination.DataStoreScr)
        ),
        Invalid(
          "Only one DataStore destination can be routed to; multiple definitions must have exclusive includeIf expressions."
        )
      ),
      (
        NonEmptyList.of(
          dataStore.copy(routing = SdesDestination.DataStore),
          dataStore.copy(routing = SdesDestination.DataStoreScr)
        ),
        Invalid(
          "Can only send to standard DataStore routing or DataStoreSCR routing, not both."
        )
      ),
      (
        NonEmptyList.of(
          dataStore.copy(routing = SdesDestination.DataStore),
          dataStore.copy(
            routing = SdesDestination.DataStore,
            includeIf = IncludeIfValue(
              IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldA")), Constant("1"))))
            )
          )
        ),
        Invalid(
          "Only one DataStore destination can be routed to; multiple definitions must have exclusive includeIf expressions."
        )
      ),
      (
        NonEmptyList.of(
          dataStore.copy(routing = SdesDestination.DataStoreScr),
          dataStore.copy(
            routing = SdesDestination.DataStoreScr,
            includeIf = IncludeIfValue(
              IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldA")), Constant("1"))))
            )
          )
        ),
        Invalid(
          "Only one DataStore destination can be routed to; multiple definitions must have exclusive includeIf expressions."
        )
      ),
      (
        NonEmptyList.of(
          dataStore.copy(
            routing = SdesDestination.DataStore,
            includeIf = IncludeIfValue(
              IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldA")), Constant("1"))))
            )
          ),
          dataStore.copy(
            routing = SdesDestination.DataStore,
            includeIf = IncludeIfValue(
              IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldB")), Constant("2"))))
            )
          )
        ),
        Valid
      ),
      (
        NonEmptyList.of(
          dataStore.copy(
            routing = SdesDestination.DataStoreScr,
            includeIf = IncludeIfValue(
              IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldA")), Constant("1"))))
            )
          ),
          dataStore.copy(
            routing = SdesDestination.DataStoreScr,
            includeIf = IncludeIfValue(
              IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldB")), Constant("2"))))
            )
          )
        ),
        Valid
      ),
      (
        NonEmptyList.of(
          dataStore.copy(
            routing = SdesDestination.DataStore,
            includeIf = IncludeIfValue(
              IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldA")), Constant("1"))))
            )
          ),
          dataStore.copy(
            routing = SdesDestination.DataStoreScr,
            includeIf = IncludeIfValue(
              IncludeIf(ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("fieldB")), Constant("2"))))
            )
          )
        ),
        Invalid(
          "Can only send to standard DataStore routing or DataStoreSCR routing, not both."
        )
      )
    )

    org.scalatest.prop.TableDrivenPropertyChecks.forAll(table) { (destinations, expected) =>
      val result = DestinationsValidator.validateDataStore(destinationList.copy(destinations = destinations))
      result should be(expected)
    }
  }

  "validateHandlebarSchemaCheck" should "use formTemplateId as fallback schema name when jsonSchemaName is missing" in {
    val formTemplateId = uk.gov.hmrc.gform.sharedmodel.formtemplate.FormTemplateId("fallback-form")
    val destination = Destination.HandlebarsHttpApi(
      id = destinationIdGen.sample.get,
      profile = ProfileName("hip"),
      uri = "/some-uri",
      method = HttpMethod.POST,
      payload = Some("{}"),
      payloadType = TemplateType.JSON,
      includeIf = HandlebarValue("true"),
      failOnError = true,
      multiRequestPayload = false,
      convertSingleQuotes = None,
      credential = None,
      httpHeaders = Map.empty,
      validateHandlebarPayload = true,
      jsonSchemaName = None,
      jsonSchema = None
    )

    val result = DestinationsValidator.validateHandlebarSchemaCheck(
      formTemplateId,
      destinationList.copy(destinations = NonEmptyList.of(destination)),
      List(HandlebarsSchemaId(formTemplateId.value))
    )

    result should be(Valid)
  }

  it should "use jsonSchemaName override when provided" in {
    val formTemplateId = uk.gov.hmrc.gform.sharedmodel.formtemplate.FormTemplateId("fallback-form")
    val schemaName = "custom-schema-name"
    val destination = Destination.AsyncHandlebarsHttpApi(
      id = destinationIdGen.sample.get,
      profile = ProfileName("hip"),
      uri = "/some-uri",
      method = HttpMethod.POST,
      payload = Some("{}"),
      payloadType = TemplateType.JSON,
      includeIf = HandlebarValue("true"),
      failOnError = true,
      convertSingleQuotes = None,
      credential = None,
      httpHeaders = Map.empty,
      validateHandlebarPayload = true,
      jsonSchemaName = Some(schemaName),
      jsonSchema = None
    )

    val validResult = DestinationsValidator.validateHandlebarSchemaCheck(
      formTemplateId,
      destinationList.copy(destinations = NonEmptyList.of(destination)),
      List(HandlebarsSchemaId(schemaName))
    )
    validResult should be(Valid)

    val invalidResult = DestinationsValidator.validateHandlebarSchemaCheck(
      formTemplateId,
      destinationList.copy(destinations = NonEmptyList.of(destination)),
      List(HandlebarsSchemaId(formTemplateId.value))
    )
    invalidResult should be(
      Invalid(s"The destination '${destination.id.id}' is not valid. The schema '$schemaName' does not exist.")
    )
  }

}
