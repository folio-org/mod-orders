package org.folio.service.pieces;

import static org.folio.orders.utils.ResourcePathResolver.DATA_EXPORT_SPRING_CREATE_JOB;
import static org.folio.orders.utils.ResourcePathResolver.resourcesPath;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockingDetails;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.function.Function;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.Stream;

import org.folio.CopilotGenerated;
import org.folio.orders.utils.ProtectedOperationType;
import org.folio.rest.acq.model.Organization;
import org.folio.rest.core.RestClient;
import org.folio.rest.core.exceptions.HttpException;
import org.folio.rest.core.models.RequestContext;
import org.folio.rest.core.models.RequestEntry;
import org.folio.rest.jaxrs.model.ClaimingCollection;
import org.folio.rest.jaxrs.model.ClaimingResults;
import org.folio.rest.jaxrs.model.Piece;
import org.folio.rest.jaxrs.model.PieceCollection;
import org.folio.rest.jaxrs.model.PoLine;
import org.folio.rest.jaxrs.model.PoLineCollection;
import org.folio.rest.jaxrs.model.PurchaseOrder;
import org.folio.rest.jaxrs.model.PurchaseOrderCollection;
import org.folio.rest.jaxrs.model.Title;
import org.folio.service.ProtectionService;
import org.folio.service.dataexport.ExportConfigsRetriever;
import org.folio.service.orders.PurchaseOrderLineService;
import org.folio.service.orders.PurchaseOrderStorageService;
import org.folio.service.organization.OrganizationService;
import org.folio.service.pieces.flows.BasePieceFlowHolderBuilder;
import org.folio.service.pieces.flows.update.PieceUpdateFlowManager;
import org.folio.service.titles.TitlesService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.stubbing.Answer;

import io.vertx.core.Future;
import io.vertx.core.json.JsonArray;
import io.vertx.core.json.JsonObject;

/**
 * Claims pieces on separate PO lines through the real services, only the HTTP client, the titles lookup and the
 * acquisition unit check are mocked. Guards against requests per piece.
 */
@CopilotGenerated(partiallyGenerated = true)
public class PiecesClaimingRequestCountTest {

  private static final int PIECES = 300;
  private static final int CHUNKS = PIECES / 15;
  private static final Pattern UUID_PATTERN = Pattern.compile("[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}");

  private final RestClient restClient = mock(RestClient.class);
  private final TitlesService titlesService = mock(TitlesService.class);
  private final ProtectionService protectionService = mock(ProtectionService.class);
  private final PieceService pieceService = mock(PieceService.class);
  private final RequestContext requestContext = new RequestContext(null, Map.of());

  private PiecesClaimingService piecesClaimingService;

  @BeforeEach
  void setUp() {
    var pieceStorageService = new PieceStorageService(null, null, null, restClient);
    var poLineService = new PurchaseOrderLineService(restClient, null);
    var orderStorageService = new PurchaseOrderStorageService(restClient, poLineService);
    var organizationService = mock(OrganizationService.class);
    when(organizationService.getVendorById(any(), any())).thenAnswer(invocation ->
      Future.succeededFuture(new Organization().withId(invocation.getArgument(0)).withCode("VENDOR").withIsVendor(true)));
    when(titlesService.getTitlesByPieceIds(any(), any())).thenReturn(Future.succeededFuture(List.of(new Title())));
    when(protectionService.isOperationRestricted(any(), any(ProtectedOperationType.class), any()))
      .thenReturn(Future.succeededFuture());
    var pieceUpdateFlowManager = new PieceUpdateFlowManager(pieceStorageService, pieceService, titlesService, protectionService,
      null, null, new BasePieceFlowHolderBuilder(orderStorageService, poLineService, titlesService), null, poLineService);
    piecesClaimingService = new PiecesClaimingService(new ExportConfigsRetriever(restClient), pieceStorageService, poLineService,
      orderStorageService, organizationService, pieceUpdateFlowManager, restClient);
  }

  @Test
  void shouldNotSendRequestsPerPieceForOngoingOrders() {
    var pieces = givenPiecesOnSeparatePoLines(PurchaseOrder.OrderType.ONGOING, PoLine.ReceiptStatus.ONGOING);

    var result = claim(pieces);

    assertTrue(result.succeeded(), () -> String.valueOf(result.cause()));
    assertEquals(PIECES, result.result().getClaimingPieceResults().size());
    // Pieces, PO lines and orders are loaded twice, plus config, piece update and job. Titles (20) and vendor (1) are mocked.
    assertEquals(6 * CHUNKS + 3, requestCount());
    verify(restClient).put(any(RequestEntry.class), any(), any());
    verify(titlesService, times(1)).getTitlesByPieceIds(any(), any());
    verify(pieceService, never()).receiptConsistencyPiecePoLine(any(), any());
  }

  @Test
  void shouldNotSendRequestsPerPieceForOneTimeOrders() {
    var pieces = givenPiecesOnSeparatePoLines(PurchaseOrder.OrderType.ONE_TIME, PoLine.ReceiptStatus.AWAITING_RECEIPT);

    var result = claim(pieces);

    assertTrue(result.succeeded(), () -> String.valueOf(result.cause()));
    // Additionally the pieces of the PO lines, but no PO line is saved because no receipt status changes
    assertEquals(7 * CHUNKS + 3, requestCount());
    verify(restClient).put(any(RequestEntry.class), any(), any());
  }

  @Test
  void shouldFailWithNotFoundWhenQueryDoesNotReturnPoLine() {
    var pieces = givenPiecesOnSeparatePoLines(PurchaseOrder.OrderType.ONGOING, PoLine.ReceiptStatus.ONGOING);
    when(restClient.get(any(RequestEntry.class), eq(PoLineCollection.class), any())).thenReturn(Future.succeededFuture(new PoLineCollection()));

    var result = claim(pieces.subList(0, 1));

    var exception = assertInstanceOf(HttpException.class, result.cause());
    assertEquals(404, exception.getCode());
    var parameter = exception.getErrors().getErrors().getFirst().getParameters().getFirst();
    assertEquals("poLineId", parameter.getKey());
    assertEquals(pieces.getFirst().getPoLineId(), parameter.getValue());
    verify(restClient, never()).put(any(RequestEntry.class), any(), any());
  }

  @Test
  void shouldFindPoLineReferencedWithUpperCaseId() {
    var piece = givenPiecesOnSeparatePoLines(PurchaseOrder.OrderType.ONGOING, PoLine.ReceiptStatus.ONGOING).getFirst();
    piece.setPoLineId(piece.getPoLineId().toUpperCase());

    var result = claim(List.of(piece));

    assertTrue(result.succeeded(), () -> String.valueOf(result.cause()));
    assertEquals(Piece.ReceivingStatus.CLAIM_SENT, piece.getReceivingStatus());
  }

  private Future<ClaimingResults> claim(List<Piece> pieces) {
    return piecesClaimingService.sendClaims(new ClaimingCollection()
      .withClaimingPieceIds(pieces.stream().map(Piece::getId).toList()).withClaimingInterval(5), requestContext);
  }

  private long requestCount() {
    return mockingDetails(restClient).getInvocations().size();
  }

  private List<Piece> givenPiecesOnSeparatePoLines(PurchaseOrder.OrderType orderType, PoLine.ReceiptStatus receiptStatus) {
    var vendorId = newId();
    var acquisitionMethod = newId();
    var orders = IntStream.range(0, PIECES).mapToObj(i -> new PurchaseOrder().withId(newId()).withVendor(vendorId)
      .withOrderType(orderType).withWorkflowStatus(PurchaseOrder.WorkflowStatus.OPEN)).toList();
    var poLines = orders.stream().map(order -> new PoLine().withId(newId()).withPurchaseOrderId(order.getId())
      .withAcquisitionMethod(acquisitionMethod).withReceiptStatus(receiptStatus)).toList();
    var pieces = poLines.stream().map(poLine -> new Piece().withId(newId()).withPoLineId(poLine.getId())
      .withReceivingStatus(Piece.ReceivingStatus.LATE)).toList();

    var piecesByAnyId = Stream.concat(pieces.stream().map(piece -> Map.entry(piece.getId(), piece)),
        pieces.stream().map(piece -> Map.entry(piece.getPoLineId(), piece)))
      .collect(Collectors.toMap(Map.Entry::getKey, Map.Entry::getValue));
    when(restClient.get(any(RequestEntry.class), eq(PieceCollection.class), any()))
      .thenAnswer(byQuery(piecesByAnyId, found -> new PieceCollection().withPieces(found)));
    when(restClient.get(any(RequestEntry.class), eq(PoLineCollection.class), any()))
      .thenAnswer(byQuery(byId(poLines, PoLine::getId), found -> new PoLineCollection().withPoLines(found)));
    when(restClient.get(any(RequestEntry.class), eq(PurchaseOrderCollection.class), any()))
      .thenAnswer(byQuery(byId(orders, PurchaseOrder::getId), found -> new PurchaseOrderCollection().withPurchaseOrders(found)));
    when(restClient.getAsJsonObject(any(RequestEntry.class), any())).thenReturn(Future.succeededFuture(JsonObject.of("configs", JsonArray.of(
      JsonObject.of("id", newId(), "exportTypeSpecificParameters", JsonObject.of("vendorEdiOrdersExportConfig", new JsonObject()))))));
    when(restClient.put(any(RequestEntry.class), any(), any())).thenReturn(Future.succeededFuture());
    when(restClient.post(eq(resourcesPath(DATA_EXPORT_SPRING_CREATE_JOB)), any(), any(), any())).thenReturn(Future.succeededFuture(new JsonObject()));
    return pieces;
  }

  private static <T> Map<String, T> byId(List<T> records, Function<T, String> idGetter) {
    return records.stream().collect(Collectors.toMap(idGetter, Function.identity()));
  }

  /** Returns the records whose ids are in the query; like the storage modules, it leaves out missing ones */
  private static <T, C> Answer<Future<C>> byQuery(Map<String, T> recordsById, Function<List<T>, C> toCollection) {
    return invocation -> {
      var query = String.valueOf(invocation.<RequestEntry>getArgument(0).getQueryParams().get("query")).toLowerCase();
      return Future.succeededFuture(toCollection.apply(UUID_PATTERN.matcher(query).results()
        .map(match -> recordsById.get(match.group())).filter(Objects::nonNull).toList()));
    };
  }

  private static String newId() {
    return UUID.randomUUID().toString();
  }

}
