package org.folio.service.pieces.flows.update;

import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.collections4.map.CaseInsensitiveMap;
import org.apache.commons.lang3.ObjectUtils;
import static org.folio.orders.utils.FutureUtils.asFuture;
import static org.folio.orders.utils.ProtectedOperationType.UPDATE;
import static org.folio.service.orders.utils.StatusUtils.calculatePoLineReceiptStatus;
import static org.folio.service.pieces.PieceUtil.updatePieceStatus;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;

import lombok.extern.log4j.Log4j2;
import org.folio.HttpStatus;
import org.folio.models.pieces.BasePieceFlowHolder;
import org.folio.models.pieces.PieceBatchStatusUpdateHolder;
import org.folio.models.pieces.PieceUpdateHolder;
import org.folio.orders.utils.HelperUtils;
import org.folio.orders.utils.PoLineCommonUtil;
import org.folio.rest.core.exceptions.ErrorCodes;
import org.folio.rest.core.exceptions.HttpException;
import org.folio.rest.core.models.RequestContext;
import org.folio.rest.jaxrs.model.PoLine;
import org.folio.rest.jaxrs.model.CompositePurchaseOrder.OrderType;
import org.folio.rest.jaxrs.model.CompositePurchaseOrder.WorkflowStatus;
import org.folio.rest.jaxrs.model.Parameter;
import org.folio.rest.jaxrs.model.Piece;
import org.folio.rest.jaxrs.model.PieceBatchStatusCollection;
import org.folio.rest.jaxrs.model.PieceCollection;
import org.folio.rest.jaxrs.model.acq.Location;
import org.folio.service.ProtectionService;
import org.folio.service.orders.PurchaseOrderLineService;
import org.folio.service.pieces.PieceService;
import org.folio.service.pieces.PieceStorageService;
import org.folio.service.pieces.PieceUtil;
import org.folio.service.pieces.flows.BasePieceFlowHolderBuilder;
import org.folio.service.pieces.flows.DefaultPieceFlowsValidator;

import io.vertx.core.Future;
import org.folio.service.titles.TitlesService;

@Log4j2
public class PieceUpdateFlowManager {

  public static final String PIECE_NOT_FOUND_PARAM = "pieceIds";

  private final PieceStorageService pieceStorageService;
  private final PieceService pieceService;
  private final TitlesService titlesService;
  private final ProtectionService protectionService;
  private final PieceUpdateFlowPoLineService updatePoLineService;
  private final PieceUpdateFlowInventoryManager pieceUpdateFlowInventoryManager;
  private final BasePieceFlowHolderBuilder basePieceFlowHolderBuilder;
  private final DefaultPieceFlowsValidator defaultPieceFlowsValidator;
  private final PurchaseOrderLineService purchaseOrderLineService;

  public PieceUpdateFlowManager(PieceStorageService pieceStorageService, PieceService pieceService, TitlesService titlesService, ProtectionService protectionService,
                                PieceUpdateFlowPoLineService updatePoLineService, PieceUpdateFlowInventoryManager pieceUpdateFlowInventoryManager,
                                BasePieceFlowHolderBuilder basePieceFlowHolderBuilder, DefaultPieceFlowsValidator defaultPieceFlowsValidator,
                                PurchaseOrderLineService purchaseOrderLineService) {
    this.pieceStorageService = pieceStorageService;
    this.pieceService = pieceService;
    this.titlesService = titlesService;
    this.protectionService = protectionService;
    this.updatePoLineService = updatePoLineService;
    this.pieceUpdateFlowInventoryManager = pieceUpdateFlowInventoryManager;
    this.basePieceFlowHolderBuilder = basePieceFlowHolderBuilder;
    this.defaultPieceFlowsValidator = defaultPieceFlowsValidator;
    this.purchaseOrderLineService = purchaseOrderLineService;
  }

  // Flow to update piece
  // 1. Before update, get piece by id from storage and store receiving status
  // 2. Update piece with new content and complete future
  // 3. Create a message and check if receivingStatus is not consistent with storage; if yes - send a message to event bus
  public Future<Void> updatePiece(Piece pieceToUpdate, boolean createItem, boolean deleteHolding, RequestContext requestContext) {
    PieceUpdateHolder holder = new PieceUpdateHolder()
      .withPieceToUpdate(pieceToUpdate)
      .withCreateItem(createItem)
      .withDeleteHolding(deleteHolding);

    return pieceStorageService.getPieceById(pieceToUpdate.getId(), requestContext)
      .map(holder::withPieceFromStorage)
      .compose(aHolder -> basePieceFlowHolderBuilder.updateHolderWithOrderInformation(holder, requestContext))
      .compose(aHolder -> basePieceFlowHolderBuilder.updateHolderWithTitleInformation(holder, requestContext))
      .compose(v -> asFuture(() -> defaultPieceFlowsValidator.isPieceRequestValid(pieceToUpdate, holder.getOriginPurchaseOrder(), holder.getOriginPoLine(), holder.getTitle(), 0, createItem)))
      .compose(title -> protectionService.isOperationRestricted(holder.getTitle().getAcqUnitIds(), UPDATE, requestContext))
      .compose(v -> updatePoLineReceiptStatus(holder, List.of(holder.getPieceToUpdate()), requestContext))
      .compose(v -> updatePoLineService.updatePoLineCostAndProcessEncumbrances(holder, requestContext))
      .compose(v -> pieceUpdateFlowInventoryManager.processInventory(holder, requestContext))
      .compose(v -> updatePoLineService.updateLocationsAndSavePoLine(holder, requestContext))
      .map(v -> updatePieceStatus(holder.getPieceToUpdate(), holder.getPieceFromStorage()))
      .compose(verifyReceiptStatus -> pieceStorageService.updatePiece(holder.getPieceToUpdate(), requestContext).map(verifyReceiptStatus))
      .compose(verifyReceiptStatus -> asFuture(() -> {
        if (Boolean.TRUE.equals(verifyReceiptStatus)) {
          pieceService.receiptConsistencyPiecePoLine(holder.getPieceToUpdate().getPoLineId(), requestContext);
        }
      }))
      .onFailure(t -> log.error("User to update piece with id={}", holder.getPieceToUpdate().getId(), t))
      .mapEmpty();
  }

  /**
   * Updates the statuses of the pieces. Everything is loaded before the first write, all pieces are saved with one request.
   */
  public Future<Void> updatePiecesStatuses(List<String> pieceIds, PieceBatchStatusCollection.ReceivingStatus receivingStatus,
                                           Integer claimingInterval, String internalNote, String externalNote, RequestContext requestContext) {
    var newStatus = Piece.ReceivingStatus.fromValue(receivingStatus.value());
    return isOperationRestricted(pieceIds, requestContext)
      .compose(v -> pieceStorageService.getPiecesByIds(pieceIds, requestContext))
      .compose(pieces -> validateFetchedPiecesQuantity(pieces, pieceIds))
      .map(pieces -> groupByPoLineId(pieces).entrySet().stream()
        .map(entry -> new PieceBatchStatusUpdateHolder(newStatus, claimingInterval, internalNote, externalNote, entry.getValue(), entry.getKey()))
        .toList())
      .compose(holders -> basePieceFlowHolderBuilder.updateHoldersWithOrderInformation(holders, requestContext)
        .compose(v -> updatePoLinesReceiptStatuses(holders, requestContext))
        .compose(v -> savePiecesStatuses(holders, requestContext)))
      .onSuccess(v -> log.info("Pieces statuses are updated for pieceIds: {} to status: {}", pieceIds, receivingStatus))
      .onFailure(t -> log.error("Failed to update pieces statuses for pieceIds: {} to status: {}", pieceIds, receivingStatus, t));
  }

  /**
   * Recalculates the receipt status of the PO lines of open one-time orders and saves only the lines whose status changed.
   */
  private Future<Void> updatePoLinesReceiptStatuses(List<PieceBatchStatusUpdateHolder> holders, RequestContext requestContext) {
    var holdersToCheck = holders.stream()
      .filter(holder -> isOpenOneTimeOrder(holder) && !PoLineCommonUtil.isCancelledOrOngoingStatus(holder.getPoLineToSave()))
      .toList();
    if (holdersToCheck.isEmpty()) {
      return Future.succeededFuture();
    }
    var poLineIds = holdersToCheck.stream().map(PieceBatchStatusUpdateHolder::getOrderLineId).toList();
    return pieceStorageService.getPiecesByLineIdsByChunks(poLineIds, requestContext)
      .map(pieces -> groupByPoLineId(pieces))
      .compose(piecesByPoLineId -> HelperUtils.collectResultsOnSuccess(holdersToCheck.stream()
        .filter(holder -> {
          var poLine = holder.getPoLineToSave();
          var newStatus = calculatePoLineReceiptStatus(poLine.getId(), piecesByPoLineId.getOrDefault(poLine.getId(), List.of()), holder.getPieces());
          var isStatusChanged = poLine.getReceiptStatus() != newStatus;
          poLine.setReceiptStatus(newStatus);
          return isStatusChanged;
        })
        .map(holder -> savePoLine(holder, requestContext))
        .toList()))
      .mapEmpty();
  }

  private static Map<String, List<Piece>> groupByPoLineId(List<Piece> pieces) {
    return pieces.stream().collect(Collectors.groupingBy(Piece::getPoLineId, CaseInsensitiveMap::new, Collectors.toList()));
  }

  private static boolean isOpenOneTimeOrder(BasePieceFlowHolder holder) {
    var purchaseOrder = holder.getOriginPurchaseOrder();
    return purchaseOrder.getOrderType() == OrderType.ONE_TIME && purchaseOrder.getWorkflowStatus() == WorkflowStatus.OPEN;
  }

  private <T extends BasePieceFlowHolder> Future<Void> updatePoLineReceiptStatus(T holder, List<Piece> piecesToUpdate,
      RequestContext requestContext) {
    if (!isOpenOneTimeOrder(holder)) {
      return Future.succeededFuture();
    }
    var originPoLine = holder.getOriginPoLine();
    var poLineToSave = holder.getPoLineToSave();
    return pieceStorageService.getPiecesByLineId(originPoLine.getId(), requestContext)
      .map(pieces -> {
        if (PoLineCommonUtil.isCancelledOrOngoingStatus(poLineToSave)) {
          log.info("updatePoLine:: Skip updating PoLine: '{}' with status: '{}'", poLineToSave.getId(), poLineToSave.getReceiptStatus());
        } else {
          var newStatus = calculatePoLineReceiptStatus(poLineToSave.getId(), pieces, piecesToUpdate);
          poLineToSave.setReceiptStatus(PoLine.ReceiptStatus.fromValue(newStatus.value()));
          holder.setLineUpdated(true);
        }
        return null;
      });
  }

  private Future<Void> savePoLine(PieceBatchStatusUpdateHolder holder, RequestContext requestContext) {
    PoLine poLineToSave = holder.getPoLineToSave();
    var pieceIds = holder.getPieces().stream().map(Piece::getId).toList();
    return purchaseOrderLineService.saveOrderLine(poLineToSave, getPieceLocations(holder.getPieces(),
        holder.getPoLineToSave()), requestContext)
      .onSuccess(v -> log.info("updatePoLine:: PoLine with id: '{}' is updated for pieceIds: {}", poLineToSave.getId(), pieceIds))
      .onFailure(t -> log.error("Failed to update PO line with id: '{}' for pieceIds: {}", poLineToSave.getId(), pieceIds, t));
  }

  private Future<Void> isOperationRestricted(List<String> pieceIds, RequestContext requestContext) {
    return titlesService.getTitlesByPieceIds(pieceIds, requestContext)
      // Many titles usually share the same acquisition units, so each combination is checked only once
      .map(titles -> titles.stream()
        .map(title -> Set.copyOf(CollectionUtils.emptyIfNull(title.getAcqUnitIds())))
        .distinct()
        .map(acqUnitIds -> protectionService.isOperationRestricted(List.copyOf(acqUnitIds), UPDATE, requestContext))
        .toList())
      .compose(Future::all)
      .mapEmpty();
  }

  private Future<List<Piece>> validateFetchedPiecesQuantity(List<Piece> pieces, List<String> pieceIds) {
    var invalidPieceIds = pieceIds.stream()
      .filter(pieceId -> pieces.stream().noneMatch(piece -> piece.getId().equals(pieceId)))
      .toList();
    var errorParams = List.of(new Parameter().withKey(PIECE_NOT_FOUND_PARAM).withValue(invalidPieceIds.toString()));
    return invalidPieceIds.isEmpty()
      ? Future.succeededFuture(pieces)
      : Future.failedFuture(new HttpException(HttpStatus.HTTP_BAD_REQUEST.toInt(), ErrorCodes.PIECE_NOT_FOUND, errorParams));
  }

  private Future<Void> savePiecesStatuses(List<PieceBatchStatusUpdateHolder> holders, RequestContext requestContext) {
    var piecesToSave = new ArrayList<Piece>();
    var poLineIdsToCheck = new ArrayList<String>();
    holders.forEach(holder -> {
      boolean isAnyPieceStatusChanged = holder.getPieces().stream()
        .map(piece -> updatePieceStatus(piece, holder))
        .reduce(Boolean.FALSE, Boolean::logicalOr); // Don't replace .map() with .anyMatch(), as it needs to iterate over all elements
      if (isAnyPieceStatusChanged || ObjectUtils.anyNotNull(holder.getClaimingInterval(), holder.getInternalNote(), holder.getExternalNote())) {
        piecesToSave.addAll(holder.getPieces());
      }
      // The receipt status check does nothing for cancelled and ongoing PO lines
      if (isAnyPieceStatusChanged && !PoLineCommonUtil.isCancelledOrOngoingStatus(holder.getPoLineToSave())) {
        poLineIdsToCheck.add(holder.getOrderLineId());
      }
    });
    if (piecesToSave.isEmpty()) {
      return Future.succeededFuture();
    }
    var pieceCollection = new PieceCollection().withPieces(piecesToSave).withTotalRecords(piecesToSave.size());
    return pieceStorageService.updatePiecesBatch(pieceCollection, requestContext)
      .compose(v -> asFuture(() -> poLineIdsToCheck.forEach(poLineId -> pieceService.receiptConsistencyPiecePoLine(poLineId, requestContext))));
  }

  private List<Location> getPieceLocations(List<Piece> pieces, PoLine poLine) {
    return pieces.stream()
      .flatMap(pieceToUpdate -> PieceUtil.findOrderPieceLineLocation(pieceToUpdate, poLine).stream())
      .toList();
  }

}
