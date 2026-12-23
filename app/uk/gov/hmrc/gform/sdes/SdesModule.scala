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

package uk.gov.hmrc.gform.sdes

import com.mongodb.client.result.UpdateResult
import org.bson.types.ObjectId
import org.mongodb.scala.model.{ IndexModel, IndexOptions, Indexes }
import uk.gov.hmrc.crypto.{ Decrypter, Encrypter }
import uk.gov.hmrc.gform.akka.AkkaModule
import uk.gov.hmrc.gform.config.ConfigModule
import uk.gov.hmrc.gform.core.{ FOpt, fromFutureA }
import uk.gov.hmrc.gform.email.EmailModule
import uk.gov.hmrc.gform.envelope.EnvelopeModule
import uk.gov.hmrc.gform.formtemplate.FormTemplateAlgebra
import uk.gov.hmrc.gform.mongo.MongoModule
import uk.gov.hmrc.gform.objectstore.ObjectStoreModule
import uk.gov.hmrc.gform.repo.Repo
import uk.gov.hmrc.gform.scheduler.TraceableWorkItem
import uk.gov.hmrc.gform.scheduler.asynchandlebars.{ AsyncHandlebarsWorkItem, AsyncHandlebarsWorkItemRepo }
import uk.gov.hmrc.gform.scheduler.datalakehouse.DataLakehouseWorkItemRepo
import uk.gov.hmrc.gform.scheduler.datastore.DataStoreWorkItemRepo
import uk.gov.hmrc.gform.scheduler.dms.DmsWorkItemRepo
import uk.gov.hmrc.gform.scheduler.infoarchive.InfoArchiveWorkItemRepo
import uk.gov.hmrc.gform.scheduler.nrsOrchestrator.{ NrsOrchestratorAttachmentWorkItemRepo, NrsOrchestratorWorkItemRepo }
import uk.gov.hmrc.gform.sdes.alert.{ SdesSubmissionAlertService, SdesWorkItemAlertService }
import uk.gov.hmrc.gform.sdes.renotify.SdesRenotifyQScheduledService
import uk.gov.hmrc.gform.sdes.workitem.{ DestinationWorkItemAlgebra, DestinationWorkItemController, DestinationWorkItemService }
import uk.gov.hmrc.gform.sharedmodel.SubmissionRef
import uk.gov.hmrc.gform.sharedmodel.email.EmailTemplateId
import uk.gov.hmrc.gform.sharedmodel.form.EnvelopeId
import uk.gov.hmrc.gform.sharedmodel.formtemplate.FormTemplateId
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.DestinationResponse
import uk.gov.hmrc.gform.sharedmodel.notifier.NotifierEmailAddress
import uk.gov.hmrc.gform.sharedmodel.sdes._
import uk.gov.hmrc.mongo.CurrentTimestampSupport
import uk.gov.hmrc.mongo.lock.MongoLockRepository
import uk.gov.hmrc.mongo.workitem.{ ProcessingStatus, WorkItem }

import scala.concurrent.{ ExecutionContext, Future }

class SdesModule(
  configModule: ConfigModule,
  mongoModule: MongoModule,
  objectStoreModule: ObjectStoreModule,
  akkaModule: AkkaModule,
  envelopeModule: EnvelopeModule,
  emailModule: EmailModule,
  nrsOrchestratorWorkItemRepo: NrsOrchestratorWorkItemRepo,
  nrsOrchestratorAttachmentWorkItemRepo: NrsOrchestratorAttachmentWorkItemRepo,
  formTemplateService: FormTemplateAlgebra[Future],
  jsonCrypto: Encrypter with Decrypter
)(implicit ex: ExecutionContext) {

  private val fileLocationUrl = configModule.sdesConfig.fileLocationUrl

  private val repoSdesSubmission: Repo[SdesSubmission] =
    new Repo[SdesSubmission](
      "sdesSubmission",
      mongoModule.mongoComponent,
      _._id.value,
      indexes = Seq(
        IndexModel(
          Indexes.ascending("confirmedAt"),
          IndexOptions()
            .background(false)
            .name("confirmedAtIndex")
        ),
        IndexModel(
          Indexes.ascending("isProcessed"),
          IndexOptions()
            .background(false)
            .name("isProcessed")
        )
      )
    )

  private val repoSdesHistory: Repo[SdesHistory] =
    new Repo[SdesHistory](
      "sdesHistory",
      mongoModule.mongoComponent,
      _._id.toString,
      indexes = Seq(
        IndexModel(
          Indexes.ascending("correlationId"),
          IndexOptions()
            .background(false)
            .name("correlationId")
        )
      )
    )

  val dmsWorkItemRepo = new DmsWorkItemRepo(mongoModule.mongoComponent)

  val dataStoreWorkItemRepo = new DataStoreWorkItemRepo(mongoModule.mongoComponent)
  val infoArchiveWorkItemRepo = new InfoArchiveWorkItemRepo(mongoModule.mongoComponent)
  val dataLakehouseWorkItemRepo = new DataLakehouseWorkItemRepo(mongoModule.mongoComponent)
  val asyncHandlebarsWorkItemRepo = new AsyncHandlebarsWorkItemRepo(mongoModule.mongoComponent)(ex, jsonCrypto)

  val destinationWorkItemService: DestinationWorkItemAlgebra[Future] =
    new DestinationWorkItemService(
      dmsWorkItemRepo,
      dataStoreWorkItemRepo,
      infoArchiveWorkItemRepo,
      dataLakehouseWorkItemRepo,
      nrsOrchestratorWorkItemRepo,
      nrsOrchestratorAttachmentWorkItemRepo,
      asyncHandlebarsWorkItemRepo,
      formTemplateService
    )

  val destinationWorkItemController: DestinationWorkItemController =
    new DestinationWorkItemController(configModule.controllerComponents, destinationWorkItemService)

  val sdesHistoryService: SdesHistoryService =
    new SdesHistoryService(repoSdesHistory)

  private val lockRepo: MongoLockRepository = new MongoLockRepository(
    mongoModule.mongoComponent,
    new CurrentTimestampSupport()
  )

  val sdesService: SdesAlgebra[Future] =
    new SdesService(
      objectStoreModule.sdesConnector,
      repoSdesSubmission,
      destinationWorkItemService,
      envelopeModule.envelopeService,
      configModule.sdesConfig,
      sdesHistoryService,
      objectStoreModule.objectStoreService,
      fileLocationUrl,
      lockRepo
    )(ex, akkaModule.materializer)

  val sdesSubmissionAlertService = new SdesSubmissionAlertService(
    configModule.sdesAlertConfig.destination.map(_.map(SdesDestination.fromString)),
    NotifierEmailAddress(configModule.sdesAlertConfig.notifierEmailAddress),
    EmailTemplateId(configModule.sdesAlertConfig.emailTemplateId),
    emailModule.emailLogic,
    repoSdesSubmission,
    lockRepo,
    configModule.sdesAlertConfig.lockDuration
  )

  val sdesWorkItemAlertService = new SdesWorkItemAlertService(
    NotifierEmailAddress(configModule.workItemAlertConfig.notifierEmailAddress),
    EmailTemplateId(configModule.workItemAlertConfig.emailTemplateId),
    emailModule.emailLogic,
    dmsWorkItemRepo,
    dataStoreWorkItemRepo,
    dataLakehouseWorkItemRepo,
    lockRepo,
    configModule.workItemAlertConfig.lockDuration
  )

  val sdesCallbackController: SdesCallbackController =
    new SdesCallbackController(
      configModule.controllerComponents,
      sdesService
    )(ex, akkaModule.actorSystem.scheduler)

  val sdesRenotifyService = new SdesRenotifyService(
    sdesService,
    objectStoreModule.objectStoreService
  )(ex, akkaModule.materializer)

  private val dmsMetadataBulkUpdateService: DmsMetadataBulkUpdateAlgebra[Future] =
    new DmsMetadataBulkUpdateService(
      envelopeModule.envelopeService,
      objectStoreModule.objectStoreService,
      sdesService,
      destinationWorkItemService,
      lockRepo
    )(ex, akkaModule.materializer)

  private val dmsMetadataBulkUpdateSessionRepo = new DmsMetadataBulkUpdateSessionRepo(mongoModule.mongoComponent)

  val dmsMetadataBulkUpdateSessionController: DmsMetadataBulkUpdateSessionController =
    new DmsMetadataBulkUpdateSessionController(
      configModule.controllerComponents,
      dmsMetadataBulkUpdateSessionRepo,
      new DmsMetadataBulkUpdateJob(dmsMetadataBulkUpdateService, dmsMetadataBulkUpdateSessionRepo)
    )

  val sdesController: SdesController =
    new SdesController(
      configModule.controllerComponents,
      sdesService,
      sdesRenotifyService,
      sdesHistoryService,
      destinationWorkItemService
    )(ex)

  val sdesRenotifyQScheduledService = new SdesRenotifyQScheduledService(
    configModule.sdesRenotifyConfig.destinations.map(SdesDestination.fromString),
    sdesRenotifyService,
    sdesService,
    lockRepo,
    configModule.sdesRenotifyConfig.lockDuration,
    Some(configModule.sdesRenotifyConfig.showBeforeSubmittedAt)
  )

  val foptDestinationWorkItemService: DestinationWorkItemAlgebra[FOpt] = new DestinationWorkItemAlgebra[FOpt] {
    override def pushWorkItem(
      envelopeId: EnvelopeId,
      formTemplateId: FormTemplateId,
      submissionRef: SubmissionRef,
      destination: SdesDestination,
      filePrefix: Option[String],
      submissionPrefix: Option[String],
      readyImmediately: Boolean
    ): FOpt[ObjectId] =
      fromFutureA(
        destinationWorkItemService
          .pushWorkItem(
            envelopeId,
            formTemplateId,
            submissionRef,
            destination,
            filePrefix,
            submissionPrefix,
            readyImmediately
          )
      )

    override def search(
      page: Int,
      pageSize: Int,
      sdesDestination: SdesDestination,
      formTemplateId: Option[FormTemplateId],
      status: Option[ProcessingStatus]
    ): FOpt[SdesWorkItemPageData] =
      fromFutureA(destinationWorkItemService.search(page, pageSize, sdesDestination, formTemplateId, status))

    override def enqueue(id: String, sdesDestination: SdesDestination): FOpt[Unit] =
      fromFutureA(destinationWorkItemService.enqueue(id, sdesDestination))

    override def regenerate(id: String): FOpt[Unit] =
      fromFutureA(destinationWorkItemService.regenerate(id))

    override def find(id: String, sdesDestination: SdesDestination): FOpt[Option[WorkItem[SdesWorkItem]]] =
      fromFutureA(destinationWorkItemService.find(id, sdesDestination))

    override def findTraceableWorkItem(
      id: String,
      sdesDestination: SdesDestination
    ): FOpt[Option[WorkItem[TraceableWorkItem[_]]]] =
      fromFutureA(destinationWorkItemService.findTraceableWorkItem(id, sdesDestination))

    override def findByEnvelopeId(
      envelopeId: EnvelopeId,
      sdesDestination: SdesDestination
    ): FOpt[List[WorkItem[SdesWorkItem]]] =
      fromFutureA(destinationWorkItemService.findByEnvelopeId(envelopeId, sdesDestination))

    override def deleteSdes(id: String, sdesDestination: SdesDestination): FOpt[Unit] =
      fromFutureA(destinationWorkItemService.deleteSdes(id, sdesDestination))

    override def readySdes(workItems: List[(SdesDestination, ObjectId)]): FOpt[Unit] =
      fromFutureA(destinationWorkItemService.readySdes(workItems))

    override def readyGeneric(responses: List[DestinationResponse]): FOpt[Unit] =
      fromFutureA(destinationWorkItemService.readyGeneric(responses))

    override def deleteGeneric(response: DestinationResponse): FOpt[Unit] =
      fromFutureA(destinationWorkItemService.deleteGeneric(response))

    override def findTraceableWorkItemByEnvelopeId(
      envelopeId: EnvelopeId,
      sdesDestination: SdesDestination
    ): FOpt[List[WorkItem[TraceableWorkItem[_]]]] =
      fromFutureA(destinationWorkItemService.findTraceableWorkItemByEnvelopeId(envelopeId, sdesDestination))

    override def dmsWorkItemDestinationMigration(from: String, to: String): FOpt[UpdateResult] =
      fromFutureA(destinationWorkItemService.dmsWorkItemDestinationMigration(from, to))

    override def getAsyncHandlebarsWorkItem(
      id: String
    ): FOpt[Option[WorkItem[TraceableWorkItem[AsyncHandlebarsWorkItem]]]] =
      fromFutureA(destinationWorkItemService.getAsyncHandlebarsWorkItem(id))

    override def updateAsyncHandlebarsWorkItemPayload(workItemData: AsyncWorkItemData): FOpt[Boolean] =
      fromFutureA(destinationWorkItemService.updateAsyncHandlebarsWorkItemPayload(workItemData))
  }

}
