package org.folio.service.pieces.flows.update;

import static io.vertx.core.Future.failedFuture;
import static io.vertx.core.Future.succeededFuture;
import static org.folio.rest.core.exceptions.ErrorCodes.PO_LINE_NOT_FOUND;
import static org.folio.rest.core.exceptions.ErrorCodes.USER_HAS_NO_PERMISSIONS;
import static org.folio.TestConfig.autowireDependencies;
import static org.folio.TestConfig.clearServiceInteractions;
import static org.folio.TestConfig.clearVertxContext;
import static org.folio.TestConfig.getFirstContextFromVertx;
import static org.folio.TestConfig.getVertx;
import static org.folio.TestConfig.initSpringContext;
import static org.folio.TestConfig.isVerticleNotDeployed;
import static org.folio.TestConstants.ID;
import static org.folio.rest.jaxrs.model.Eresource.CreateInventory.INSTANCE_HOLDING_ITEM;
import static org.folio.service.inventory.InventoryHoldingManager.HOLDING_PERMANENT_LOCATION_ID;
import static org.folio.service.inventory.InventoryItemManager.ITEM_STATUS;
import static org.folio.service.inventory.InventoryItemManager.ITEM_STATUS_NAME;
import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

import io.vertx.core.Context;
import io.vertx.core.Future;
import io.vertx.core.json.JsonObject;
import io.vertx.junit5.VertxExtension;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeoutException;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.folio.ApiTestSuiteIT;
import org.folio.models.ItemStatus;
import org.folio.models.pieces.PieceUpdateHolder;
import org.folio.orders.utils.ProtectedOperationType;
import org.folio.rest.core.RestClient;
import org.folio.rest.core.models.RequestContext;
import org.folio.rest.jaxrs.model.Cost;
import org.folio.rest.jaxrs.model.Eresource;
import org.folio.rest.core.exceptions.HttpException;
import org.folio.rest.jaxrs.model.Piece;
import org.folio.rest.jaxrs.model.PieceBatchStatusCollection;
import org.folio.rest.jaxrs.model.PieceCollection;
import org.folio.rest.jaxrs.model.PoLine;
import org.folio.rest.jaxrs.model.PurchaseOrder;
import org.folio.rest.jaxrs.model.Title;
import org.folio.rest.jaxrs.model.acq.Location;
import org.folio.service.ProtectionService;
import org.folio.service.caches.InventoryCache;
import org.folio.service.orders.PurchaseOrderLineService;
import org.folio.service.orders.PurchaseOrderStorageService;
import org.folio.service.pieces.PieceService;
import org.folio.service.pieces.PieceStorageService;
import org.folio.service.pieces.flows.BasePieceFlowHolderBuilder;
import org.folio.service.pieces.flows.DefaultPieceFlowsValidator;
import org.folio.service.titles.TitlesService;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.Mockito;
import org.mockito.MockitoAnnotations;
import org.mockito.stubbing.Answer;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.context.annotation.Bean;

@ExtendWith(VertxExtension.class)
public class PieceUpdateFlowManagerIT {
  @Autowired PieceUpdateFlowManager pieceUpdateFlowManager;
  @Autowired PieceStorageService pieceStorageService;
  @Autowired ProtectionService protectionService;
  @Autowired PieceUpdateFlowInventoryManager pieceUpdateFlowInventoryManager;
  @Autowired PieceService pieceService;
  @Autowired TitlesService titlesService;
  @Autowired BasePieceFlowHolderBuilder basePieceFlowHolderBuilder;
  @Autowired PieceUpdateFlowPoLineService pieceUpdateFlowPoLineService;
  @Autowired PurchaseOrderStorageService purchaseOrderStorageService;
  @Autowired PurchaseOrderLineService purchaseOrderLineService;

  private final Context ctx = getFirstContextFromVertx(getVertx());
  @Mock private Map<String, String> okapiHeadersMock;

  private RequestContext requestContext;
  private static boolean runningOnOwn;

  @BeforeEach
  void initMocks() {
    MockitoAnnotations.openMocks(this);
    autowireDependencies(this);
    requestContext = new RequestContext(ctx, okapiHeadersMock);
  }

  @BeforeAll
  public static void before() throws InterruptedException, ExecutionException, TimeoutException {
    if (isVerticleNotDeployed()) {
      ApiTestSuiteIT.before();
      runningOnOwn = true;
    }
    initSpringContext(PieceUpdateFlowManagerIT.ContextConfiguration.class);
  }

  @AfterAll
  public static void after() {
    clearVertxContext();
    if (runningOnOwn) {
      ApiTestSuiteIT.after();
    }
  }

  @AfterEach
  void resetMocks() {
    clearServiceInteractions();
    Mockito.reset(
        pieceStorageService,
        pieceService,
        protectionService,
        pieceUpdateFlowPoLineService,
        pieceUpdateFlowInventoryManager,
        basePieceFlowHolderBuilder,
        purchaseOrderLineService);
  }

  @Test
  void
      shouldUpdateLineQuantityIfPoLineIsNotPackageAndHoldingReferenceChangedAndShouldRunProcessInventory() {
    String orderId = UUID.randomUUID().toString();
    String oldHoldingId = UUID.randomUUID().toString();
    String holdingIdToUpdate = UUID.randomUUID().toString();
    String lineId = UUID.randomUUID().toString();
    String titleId = UUID.randomUUID().toString();
    String itemId = UUID.randomUUID().toString();
    String locationId = UUID.randomUUID().toString();
    String pieceId = UUID.randomUUID().toString();

    JsonObject item = new JsonObject().put(ID, itemId);
    item.put(ITEM_STATUS, new JsonObject().put(ITEM_STATUS_NAME, ItemStatus.ON_ORDER.value()));
    JsonObject holding = new JsonObject().put(ID, oldHoldingId);
    holding.put(HOLDING_PERMANENT_LOCATION_ID, locationId);
    Piece pieceFromStorage =
        new Piece()
            .withId(pieceId)
            .withPoLineId(lineId)
            .withItemId(itemId)
            .withTitleId(titleId)
            .withHoldingId(oldHoldingId)
            .withSequenceNumber(1)
            .withFormat(Piece.Format.ELECTRONIC);
    Piece incomingPieceToUpdate =
        new Piece()
            .withId(pieceId)
            .withPoLineId(lineId)
            .withItemId(itemId)
            .withTitleId(titleId)
            .withHoldingId(holdingIdToUpdate)
            .withSequenceNumber(1)
            .withFormat(Piece.Format.ELECTRONIC)
            .withReceivingStatus(Piece.ReceivingStatus.RECEIVED);
    Cost cost = new Cost().withQuantityElectronic(1);
    Location loc =
        new Location().withHoldingId(oldHoldingId).withQuantityElectronic(1).withQuantity(1);
    PoLine poLine =
        new PoLine()
            .withIsPackage(false)
            .withPurchaseOrderId(orderId)
            .withId(lineId)
            .withEresource(new Eresource().withCreateInventory(INSTANCE_HOLDING_ITEM))
            .withOrderFormat(PoLine.OrderFormat.ELECTRONIC_RESOURCE)
            .withLocations(List.of(loc))
            .withCost(cost);
    PurchaseOrder purchaseOrder =
        new PurchaseOrder().withId(orderId).withWorkflowStatus(PurchaseOrder.WorkflowStatus.OPEN);
    Title title = new Title().withId(titleId).withNextSequenceNumber(2);

    doReturn(succeededFuture(pieceFromStorage))
        .when(pieceStorageService)
        .getPieceById(incomingPieceToUpdate.getId(), requestContext);
    final ArgumentCaptor<Piece> pieceToUpdateCapture = ArgumentCaptor.forClass(Piece.class);
    doReturn(succeededFuture(null))
        .when(pieceStorageService)
        .updatePiece(pieceToUpdateCapture.capture(), eq(requestContext));
    givenPoLineHasPieces(lineId, List.of());
    doNothing().when(pieceService).receiptConsistencyPiecePoLine(anyString(), eq(requestContext));

    final ArgumentCaptor<PieceUpdateHolder> pieceUpdateHolderCapture =
        ArgumentCaptor.forClass(PieceUpdateHolder.class);
    doAnswer(
            (Answer<Future<Void>>)
                invocation -> {
                  PieceUpdateHolder answerHolder = invocation.getArgument(0);
                  answerHolder.withOrderInformation(purchaseOrder, poLine);
                  return succeededFuture(null);
                })
        .when(basePieceFlowHolderBuilder)
        .updateHolderWithOrderInformation(pieceUpdateHolderCapture.capture(), eq(requestContext));
    doAnswer(
            (Answer<Future<Void>>)
                invocation -> {
                  PieceUpdateHolder answerHolder = invocation.getArgument(0);
                  answerHolder.withTitleInformation(title);
                  return succeededFuture(null);
                })
        .when(basePieceFlowHolderBuilder)
        .updateHolderWithTitleInformation(pieceUpdateHolderCapture.capture(), eq(requestContext));

    doReturn(succeededFuture(null))
        .when(protectionService)
        .isOperationRestricted(any(), any(ProtectedOperationType.class), eq(requestContext));
    doReturn(succeededFuture(null))
        .when(pieceUpdateFlowInventoryManager)
        .processInventory(pieceUpdateHolderCapture.capture(), eq(requestContext));
    doReturn(succeededFuture(null))
        .when(pieceUpdateFlowPoLineService)
        .updatePoLineCostAndProcessEncumbrances(pieceUpdateHolderCapture.capture(), eq(requestContext));
    doReturn(succeededFuture(null))
        .when(pieceUpdateFlowPoLineService)
        .updateLocationsAndSavePoLine(pieceUpdateHolderCapture.capture(), eq(requestContext));

    // When
    pieceUpdateFlowManager.updatePiece(incomingPieceToUpdate, true, true, requestContext).result();
    // Then
    Piece pieceToUpdate = pieceToUpdateCapture.getValue();
    PieceUpdateHolder pieceUpdateHolder = pieceUpdateHolderCapture.getValue();

    assertNotNull(pieceToUpdate.getStatusUpdatedDate());
    verify(basePieceFlowHolderBuilder)
        .updateHolderWithOrderInformation(pieceUpdateHolderCapture.capture(), eq(requestContext));
    verify(pieceUpdateFlowPoLineService)
        .updatePoLineCostAndProcessEncumbrances(pieceUpdateHolderCapture.capture(), eq(requestContext));
    verify(pieceUpdateFlowInventoryManager)
        .processInventory(any(PieceUpdateHolder.class), eq(requestContext));
    verify(pieceStorageService).updatePiece(pieceToUpdate, requestContext);
  }

  @Test
  void shouldUpdatePiecesStatusesSuccessfully() {
    List<String> pieceIds = List.of(UUID.randomUUID().toString(), UUID.randomUUID().toString());
    PieceBatchStatusCollection.ReceivingStatus receivingStatus =
        PieceBatchStatusCollection.ReceivingStatus.RECEIVED;
    Title title =
        new Title()
            .withId(UUID.randomUUID().toString())
            .withAcqUnitIds(List.of(UUID.randomUUID().toString()));
    PurchaseOrder purchaseOrder = new PurchaseOrder().withId(UUID.randomUUID().toString());
    PoLine poLine1 =
        new PoLine()
            .withId(UUID.randomUUID().toString())
            .withOrderFormat(PoLine.OrderFormat.P_E_MIX)
            .withPurchaseOrderId(purchaseOrder.getId());
    PoLine poLine2 =
        new PoLine()
            .withId(UUID.randomUUID().toString())
            .withOrderFormat(PoLine.OrderFormat.P_E_MIX)
            .withPurchaseOrderId(purchaseOrder.getId());
    Piece piece1 =
        new Piece()
            .withId(pieceIds.get(0))
            .withPoLineId(poLine1.getId())
            .withTitleId(title.getId());
    Piece piece2 =
        new Piece()
            .withId(pieceIds.get(1))
            .withPoLineId(poLine2.getId())
            .withTitleId(title.getId());

    doReturn(succeededFuture(List.of(piece1, piece2)))
        .when(pieceStorageService)
        .getPiecesByIds(pieceIds, requestContext);
    doReturn(succeededFuture(List.of(title)))
        .when(titlesService)
        .getTitlesByPieceIds(pieceIds, requestContext);
    doReturn(succeededFuture())
        .when(protectionService)
        .isOperationRestricted(
            title.getAcqUnitIds(), ProtectedOperationType.UPDATE, requestContext);
    givenOrderInformation(purchaseOrder, poLine1, poLine2);
    doReturn(succeededFuture())
        .when(pieceUpdateFlowPoLineService)
        .updatePoLineCostAndProcessEncumbrances(any(), eq(requestContext));
    doReturn(succeededFuture())
        .when(pieceStorageService)
        .updatePiecesBatch(any(), eq(requestContext));
    doNothing().when(pieceService).receiptConsistencyPiecePoLine(anyString(), eq(requestContext));

    Future<Void> result =
        pieceUpdateFlowManager.updatePiecesStatuses(
            pieceIds, receivingStatus, null, null, null, requestContext);

    assertTrue(result.succeeded());
    var savedPieces = ArgumentCaptor.forClass(PieceCollection.class);
    verify(pieceStorageService).updatePiecesBatch(savedPieces.capture(), eq(requestContext));
    assertEquals(Set.copyOf(pieceIds), savedPieces.getValue().getPieces().stream().map(Piece::getId).collect(Collectors.toSet()));
    assertEquals(2, savedPieces.getValue().getTotalRecords());
    verify(pieceService).receiptConsistencyPiecePoLine(poLine1.getId(), requestContext);
    verify(pieceService).receiptConsistencyPiecePoLine(poLine2.getId(), requestContext);
  }

  @Test
  void shouldSavePoLinesOfOpenOneTimeOrderOnlyWhenReceiptStatusIsChanged() {
    var purchaseOrder = openOrder(PurchaseOrder.OrderType.ONE_TIME);
    var unchangedPoLine = poLine(purchaseOrder, PoLine.ReceiptStatus.AWAITING_RECEIPT);
    var changedPoLine = poLine(purchaseOrder, PoLine.ReceiptStatus.AWAITING_RECEIPT);
    var piece1 = latePiece(unchangedPoLine);
    var piece2 = latePiece(changedPoLine);
    var receivedPiece = latePiece(changedPoLine).withReceivingStatus(Piece.ReceivingStatus.RECEIVED);
    givenPiecesForBatchUpdate(List.of(piece1, piece2), List.of(new Title()));
    givenOrderInformation(purchaseOrder, unchangedPoLine, changedPoLine);
    doReturn(succeededFuture(List.of(piece1, piece2, receivedPiece))).when(pieceStorageService).getPiecesByLineIdsByChunks(any(), eq(requestContext));
    doReturn(succeededFuture()).when(purchaseOrderLineService).saveOrderLine(any(), any(), eq(requestContext));

    var result = claim(piece1, piece2);

    assertTrue(result.succeeded());
    var savedPoLine = ArgumentCaptor.forClass(PoLine.class);
    verify(purchaseOrderLineService).saveOrderLine(savedPoLine.capture(), any(), eq(requestContext));
    assertEquals(changedPoLine.getId(), savedPoLine.getValue().getId());
    assertEquals(PoLine.ReceiptStatus.PARTIALLY_RECEIVED, savedPoLine.getValue().getReceiptStatus());
    verify(pieceStorageService).updatePiecesBatch(any(), eq(requestContext));
    verify(pieceStorageService, never()).getPiecesByLineId(any(), any());
    verify(pieceService).receiptConsistencyPiecePoLine(unchangedPoLine.getId(), requestContext);
    verify(pieceService).receiptConsistencyPiecePoLine(changedPoLine.getId(), requestContext);
  }

  @Test
  void shouldNotTriggerReceiptStatusCheckForOngoingPoLines() {
    var purchaseOrder = openOrder(PurchaseOrder.OrderType.ONGOING);
    var poLine = poLine(purchaseOrder, PoLine.ReceiptStatus.ONGOING);
    var piece = latePiece(poLine);
    givenPiecesForBatchUpdate(List.of(piece), List.of(new Title()));
    givenOrderInformation(purchaseOrder, poLine);

    assertTrue(claim(piece).succeeded());

    assertEquals(Piece.ReceivingStatus.CLAIM_SENT, piece.getReceivingStatus());
    verify(pieceStorageService).updatePiecesBatch(any(), eq(requestContext));
    verify(pieceService, never()).receiptConsistencyPiecePoLine(any(), any());
    verify(purchaseOrderLineService, never()).saveOrderLine(any(), any(), any());
  }

  @Test
  void shouldCheckEachAcqUnitCombinationOnce() {
    var unit1 = UUID.randomUUID().toString();
    var unit2 = UUID.randomUUID().toString();
    var purchaseOrder = openOrder(PurchaseOrder.OrderType.ONGOING);
    var poLine = poLine(purchaseOrder, PoLine.ReceiptStatus.ONGOING);
    var piece = latePiece(poLine);
    givenPiecesForBatchUpdate(List.of(piece), List.of(
      new Title().withAcqUnitIds(List.of(unit1, unit2)), new Title().withAcqUnitIds(List.of(unit2, unit1)), new Title().withAcqUnitIds(List.of(unit1))));
    givenOrderInformation(purchaseOrder, poLine);

    assertTrue(claim(piece).succeeded());

    verify(protectionService, times(2)).isOperationRestricted(any(), eq(ProtectedOperationType.UPDATE), eq(requestContext));
  }

  @Test
  void shouldNotWriteAnythingWhenPoLineIsNotFound() {
    var purchaseOrder = openOrder(PurchaseOrder.OrderType.ONE_TIME);
    var piece = latePiece(poLine(purchaseOrder, PoLine.ReceiptStatus.AWAITING_RECEIPT));
    givenPiecesForBatchUpdate(List.of(piece), List.of(new Title()));
    doReturn(failedFuture(new HttpException(404, PO_LINE_NOT_FOUND))).when(purchaseOrderLineService).getOrderLinesMapByIds(any(), eq(requestContext));

    var result = claim(piece);

    assertEquals(404, assertInstanceOf(HttpException.class, result.cause()).getCode());
    verify(pieceStorageService, never()).updatePiecesBatch(any(), any());
    verify(purchaseOrderLineService, never()).saveOrderLine(any(), any(), any());
  }

  private Future<Void> claim(Piece... pieces) {
    return pieceUpdateFlowManager.updatePiecesStatuses(Stream.of(pieces).map(Piece::getId).toList(),
      PieceBatchStatusCollection.ReceivingStatus.CLAIM_SENT, 5, null, null, requestContext);
  }

  private static PurchaseOrder openOrder(PurchaseOrder.OrderType orderType) {
    return new PurchaseOrder().withId(UUID.randomUUID().toString()).withOrderType(orderType).withWorkflowStatus(PurchaseOrder.WorkflowStatus.OPEN);
  }

  private static PoLine poLine(PurchaseOrder purchaseOrder, PoLine.ReceiptStatus receiptStatus) {
    return new PoLine().withId(UUID.randomUUID().toString()).withPurchaseOrderId(purchaseOrder.getId()).withReceiptStatus(receiptStatus);
  }

  private static Piece latePiece(PoLine poLine) {
    return new Piece().withId(UUID.randomUUID().toString()).withPoLineId(poLine.getId()).withReceivingStatus(Piece.ReceivingStatus.LATE);
  }

  private void givenPiecesForBatchUpdate(List<Piece> pieces, List<Title> titles) {
    doReturn(succeededFuture(pieces)).when(pieceStorageService).getPiecesByIds(any(), eq(requestContext));
    doReturn(succeededFuture(titles)).when(titlesService).getTitlesByPieceIds(any(), eq(requestContext));
    doReturn(succeededFuture()).when(protectionService).isOperationRestricted(any(), eq(ProtectedOperationType.UPDATE), eq(requestContext));
    doReturn(succeededFuture()).when(pieceStorageService).updatePiecesBatch(any(), eq(requestContext));
  }

  private void givenOrderInformation(PurchaseOrder purchaseOrder, PoLine... poLines) {
    doReturn(succeededFuture(Stream.of(poLines).collect(Collectors.toMap(PoLine::getId, Function.identity()))))
      .when(purchaseOrderLineService).getOrderLinesMapByIds(any(), eq(requestContext));
    doReturn(succeededFuture(Map.of(purchaseOrder.getId(), purchaseOrder)))
      .when(purchaseOrderStorageService).getPurchaseOrdersMapByIds(any(), eq(requestContext));
  }

  @Test
  void shouldSaveClaimingIntervalWhenPieceIsDelayedAgainWithSameStatus() {
    Piece piece = givenPieceForBatchStatusUpdate()
      .withReceivingStatus(Piece.ReceivingStatus.CLAIM_DELAYED)
      .withClaimingInterval(1);

    Future<Void> result = pieceUpdateFlowManager.updatePiecesStatuses(List.of(piece.getId()),
      PieceBatchStatusCollection.ReceivingStatus.CLAIM_DELAYED, 21, null, null, requestContext);

    assertTrue(result.succeeded());
    assertEquals(21, piece.getClaimingInterval());
    verify(pieceStorageService).updatePiecesBatch(any(), eq(requestContext));
    verify(pieceService, never()).receiptConsistencyPiecePoLine(anyString(), any());
  }

  @Test
  void shouldSaveNotesWhenPieceStatusIsNotChanged() {
    Piece piece = givenPieceForBatchStatusUpdate().withReceivingStatus(Piece.ReceivingStatus.LATE);

    Future<Void> result = pieceUpdateFlowManager.updatePiecesStatuses(List.of(piece.getId()),
      PieceBatchStatusCollection.ReceivingStatus.LATE, null, "internal", "external", requestContext);

    assertTrue(result.succeeded());
    assertEquals("internal", piece.getInternalNote());
    assertEquals("external", piece.getExternalNote());
    verify(pieceStorageService).updatePiecesBatch(any(), eq(requestContext));
    verify(pieceService, never()).receiptConsistencyPiecePoLine(anyString(), any());
  }

  @Test
  void shouldNotSavePiecesWhenNothingIsChanged() {
    Piece piece = givenPieceForBatchStatusUpdate().withReceivingStatus(Piece.ReceivingStatus.LATE);

    Future<Void> result = pieceUpdateFlowManager.updatePiecesStatuses(List.of(piece.getId()),
      PieceBatchStatusCollection.ReceivingStatus.LATE, null, null, null, requestContext);

    assertTrue(result.succeeded());
    verify(pieceStorageService, never()).updatePiecesBatch(any(), any());
    verify(pieceService, never()).receiptConsistencyPiecePoLine(anyString(), any());
  }

  private Piece givenPieceForBatchStatusUpdate() {
    PurchaseOrder purchaseOrder = new PurchaseOrder().withId(UUID.randomUUID().toString());
    PoLine poLine = new PoLine().withId(UUID.randomUUID().toString()).withPurchaseOrderId(purchaseOrder.getId());
    Title title = new Title().withId(UUID.randomUUID().toString());
    Piece piece = new Piece().withId(UUID.randomUUID().toString()).withPoLineId(poLine.getId()).withTitleId(title.getId());

    doReturn(succeededFuture(List.of(piece))).when(pieceStorageService).getPiecesByIds(List.of(piece.getId()), requestContext);
    doReturn(succeededFuture(List.of(title))).when(titlesService).getTitlesByPieceIds(List.of(piece.getId()), requestContext);
    doReturn(succeededFuture()).when(protectionService).isOperationRestricted(any(), eq(ProtectedOperationType.UPDATE), eq(requestContext));
    givenOrderInformation(purchaseOrder, poLine);
    doReturn(succeededFuture()).when(pieceStorageService).updatePiecesBatch(any(), eq(requestContext));
    return piece;
  }

  @Test
  void shouldNotUpdatePiecesStatusesWhenTitleAcqUnitRestrictsUpdate() {
    Title title = new Title().withId(UUID.randomUUID().toString());
    Piece piece = new Piece()
      .withId(UUID.randomUUID().toString())
      .withTitleId(title.getId())
      .withReceivingStatus(Piece.ReceivingStatus.LATE);
    List<String> pieceIds = List.of(piece.getId());

    doReturn(succeededFuture(List.of(title))).when(titlesService).getTitlesByPieceIds(pieceIds, requestContext);
    doReturn(failedFuture(new HttpException(403, USER_HAS_NO_PERMISSIONS))).when(protectionService)
      .isOperationRestricted(any(), eq(ProtectedOperationType.UPDATE), eq(requestContext));

    Future<Void> result = pieceUpdateFlowManager.updatePiecesStatuses(pieceIds,
      PieceBatchStatusCollection.ReceivingStatus.CLAIM_DELAYED, 21, null, null, requestContext);

    assertTrue(result.failed());
    assertEquals(Piece.ReceivingStatus.LATE, piece.getReceivingStatus());
    verify(pieceStorageService, never()).getPiecesByIds(any(), any());
    verify(pieceStorageService, never()).updatePiecesBatch(any(), any());
  }

  private void givenPoLineHasPieces(String lineId, List<Piece> pieces) {
    doReturn(succeededFuture(pieces))
        .when(pieceStorageService)
        .getPiecesByLineId(eq(lineId), eq(requestContext));
  }

  private static class ContextConfiguration {
    @Bean
    PieceStorageService pieceStorageService() {
      return mock(PieceStorageService.class);
    }

    @Bean
    ProtectionService protectionService() {
      return mock(ProtectionService.class);
    }

    @Bean
    PieceService pieceService() {
      return mock(PieceService.class);
    }

    @Bean
    TitlesService titlesService() {
      return mock(TitlesService.class);
    }

    @Bean
    PieceUpdateFlowInventoryManager pieceUpdateFlowInventoryManager() {
      return mock(PieceUpdateFlowInventoryManager.class);
    }

    @Bean
    BasePieceFlowHolderBuilder basePieceFlowHolderBuilder(
        PurchaseOrderStorageService purchaseOrderStorageService,
        PurchaseOrderLineService purchaseOrderLineService,
        TitlesService titlesService) {
      return spy(
          new BasePieceFlowHolderBuilder(
              purchaseOrderStorageService, purchaseOrderLineService, titlesService));
    }

    @Bean
    PieceUpdateFlowPoLineService pieceUpdateFlowPoLineService() {
      return mock(PieceUpdateFlowPoLineService.class);
    }

    @Bean
    DefaultPieceFlowsValidator defaultPieceFlowsValidator() {
      return spy(new DefaultPieceFlowsValidator());
    }

    @Bean
    RestClient restClient() {
      return mock(RestClient.class);
    }

    @Bean
    InventoryCache inventoryCache() {
      return mock(InventoryCache.class);
    }

    @Bean
    PurchaseOrderStorageService purchaseOrderStorageService() {
      return mock(PurchaseOrderStorageService.class);
    }

    @Bean
    PurchaseOrderLineService purchaseOrderLineService() {
      return mock(PurchaseOrderLineService.class);
    }

    @Bean
    PieceUpdateFlowManager pieceUpdateFlowManager(
        PieceStorageService pieceStorageService,
        PieceService pieceService,
        TitlesService titlesService,
        ProtectionService protectionService,
        PieceUpdateFlowPoLineService pieceUpdateFlowPoLineService,
        PieceUpdateFlowInventoryManager pieceUpdateFlowInventoryManager,
        BasePieceFlowHolderBuilder basePieceFlowHolderBuilder,
        DefaultPieceFlowsValidator defaultPieceFlowsValidator,
        PurchaseOrderLineService purchaseOrderLineService) {
      return new PieceUpdateFlowManager(
          pieceStorageService,
          pieceService,
          titlesService,
          protectionService,
          pieceUpdateFlowPoLineService,
          pieceUpdateFlowInventoryManager,
          basePieceFlowHolderBuilder,
          defaultPieceFlowsValidator,
          purchaseOrderLineService);
    }
  }
}
