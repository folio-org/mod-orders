package org.folio.service.pieces.flows;

import static org.folio.orders.utils.HelperUtils.calculateEstimatedPrice;

import org.folio.models.pieces.BasePieceFlowHolder;
import org.folio.rest.core.models.RequestContext;
import org.folio.rest.jaxrs.model.PoLine;
import org.folio.rest.jaxrs.model.Cost;
import org.folio.rest.jaxrs.model.Piece;
import org.folio.rest.jaxrs.model.acq.Location;
import org.folio.service.finance.transaction.ReceivingEncumbranceStrategy;
import org.folio.service.orders.PurchaseOrderLineService;
import org.folio.service.orders.PurchaseOrderStorageService;
import org.folio.service.pieces.validators.PieceValidatorUtil;

import io.vertx.core.Future;

import java.util.List;
import java.util.Objects;

public abstract class BasePieceFlowUpdatePoLineService<T extends BasePieceFlowHolder> implements PoLineUpdateQuantityService<T> {
  protected final PurchaseOrderStorageService purchaseOrderStorageService;
  protected final PurchaseOrderLineService purchaseOrderLineService;
  protected final ReceivingEncumbranceStrategy receivingEncumbranceStrategy;

  protected BasePieceFlowUpdatePoLineService(PurchaseOrderStorageService purchaseOrderStorageService, PurchaseOrderLineService purchaseOrderLineService,
        ReceivingEncumbranceStrategy receivingEncumbranceStrategy) {
    this.purchaseOrderStorageService = purchaseOrderStorageService;
    this.purchaseOrderLineService = purchaseOrderLineService;
    this.receivingEncumbranceStrategy = receivingEncumbranceStrategy;
  }

  public Future<Void> updatePoLineCostAndProcessEncumbrances(T holder, RequestContext requestContext) {
    if (skipUpdatingPoLine(holder.getOriginPoLine())) {
      return Future.succeededFuture();
    }
    boolean costUpdated = poLineUpdateCost(holder);
    holder.setLineUpdated(holder.getLineUpdated() || costUpdated);
    if (costUpdated) {
      return receivingEncumbranceStrategy.processEncumbrances(holder.getPurchaseOrderToSave(), holder.getPurchaseOrderToSave(), requestContext);
    }
    return Future.succeededFuture();
  }

  public Future<Void> updateLocationsAndSavePoLine(T holder, RequestContext requestContext) {
    if (!skipUpdatingPoLine(holder.getOriginPoLine())) {
      boolean locationsUpdated = poLineUpdateLocations(holder);
      holder.setLineUpdated(holder.getLineUpdated() || locationsUpdated || isInstanceIdChanged(holder));
    }
    if (holder.getLineUpdated()) {
      return purchaseOrderLineService.saveOrderLine(holder.getPoLineToSave(), getPieceLocations(holder), requestContext);
    }
    return Future.succeededFuture();
  }

  protected abstract List<Location> getPieceLocations(T holder);

  protected PoLine updateEstimatedPrice(PoLine poLine) {
    Cost cost = poLine.getCost();
    cost.setPoLineEstimatedPrice(calculateEstimatedPrice(cost).getNumber().doubleValue());
    return poLine;
  }

  protected boolean isLocationUpdateRequired(Piece piece, PoLine lineToSave) {
    return (piece.getHoldingId() != null || piece.getLocationId() != null) ||
                      PieceValidatorUtil.isLocationRequired(piece.getFormat(), lineToSave);
  }

  protected boolean isInstanceIdChanged(BasePieceFlowHolder holder) {
    return !Objects.equals(holder.getOriginPoLine().getInstanceId(), holder.getPoLineToSave().getInstanceId());
  }

  protected boolean skipUpdatingPoLine(PoLine poLine) {
    return Boolean.TRUE.equals(poLine.getIsPackage()) || Boolean.TRUE.equals(poLine.getCheckinItems());
  }
}
