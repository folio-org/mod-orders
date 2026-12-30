package org.folio.service.pieces.flows;

import io.vertx.core.Future;
import org.folio.models.pieces.BasePieceFlowHolder;
import org.folio.rest.core.models.RequestContext;
import org.folio.rest.jaxrs.model.PoLine;
import org.folio.service.orders.PurchaseOrderLineService;
import org.folio.service.orders.PurchaseOrderStorageService;
import org.folio.service.titles.TitlesService;

import java.util.Collection;

public class BasePieceFlowHolderBuilder {
  protected final PurchaseOrderStorageService purchaseOrderStorageService;
  protected final PurchaseOrderLineService purchaseOrderLineService;
  protected final TitlesService titlesService;

  public BasePieceFlowHolderBuilder(PurchaseOrderStorageService purchaseOrderStorageService,
                                    PurchaseOrderLineService purchaseOrderLineService, TitlesService titlesService) {
    this.purchaseOrderStorageService = purchaseOrderStorageService;
    this.purchaseOrderLineService = purchaseOrderLineService;
    this.titlesService = titlesService;
  }

  public Future<Void> updateHolderWithOrderInformation(BasePieceFlowHolder holder, RequestContext requestContext) {
    return purchaseOrderLineService.getOrderLineById(holder.getOrderLineId(), requestContext)
      .compose(poLine -> purchaseOrderStorageService.getPurchaseOrderById(poLine.getPurchaseOrderId(), requestContext)
        .map(purchaseOrder -> {
          holder.withOrderInformation(purchaseOrder, poLine);
          return null;
        }));
  }

  /**
   * Batch version of {@link #updateHolderWithOrderInformation}: loads the PO lines and orders of all holders by queries
   * instead of two requests per holder. Fails with 404 if a PO line or order does not exist.
   */
  public Future<Void> updateHoldersWithOrderInformation(Collection<? extends BasePieceFlowHolder> holders, RequestContext requestContext) {
    var poLineIds = holders.stream().map(BasePieceFlowHolder::getOrderLineId).toList();
    return purchaseOrderLineService.getOrderLinesMapByIds(poLineIds, requestContext)
      .compose(poLinesById -> {
        var orderIds = poLinesById.values().stream().map(PoLine::getPurchaseOrderId).toList();
        return purchaseOrderStorageService.getPurchaseOrdersMapByIds(orderIds, requestContext)
          .map(ordersById -> {
            holders.forEach(holder -> {
              var poLine = poLinesById.get(holder.getOrderLineId());
              holder.withOrderInformation(ordersById.get(poLine.getPurchaseOrderId()), poLine);
            });
            return null;
          });
      });
  }

  public Future<Void> updateHolderWithTitleInformation(BasePieceFlowHolder holder, RequestContext requestContext) {
    return titlesService.getTitleById(holder.getTitleId(), requestContext)
      .map(title -> {
        holder.withTitleInformation(title);
        return null;
      });
  }
}
