package org.folio.service.dataexport;

import io.vertx.core.Future;
import io.vertx.core.json.JsonObject;
import lombok.RequiredArgsConstructor;
import lombok.extern.log4j.Log4j2;
import org.folio.rest.core.RestClient;
import org.folio.rest.core.models.RequestContext;
import org.folio.rest.core.models.RequestEntry;

import static org.folio.models.claiming.IntegrationDetailField.CONFIGS;
import static org.folio.models.claiming.IntegrationDetailField.CONFIG_ID;
import static org.folio.orders.utils.ResourcePathResolver.DATA_EXPORT_SPRING_EFFECTIVE_CONFIGS;
import static org.folio.orders.utils.ResourcePathResolver.resourcesPath;

@Log4j2
@RequiredArgsConstructor
public class ExportConfigsRetriever {

  private static final String VENDOR_ID_PARAMETER = "vendorId";
  private static final String TYPE_PARAMETER = "type";
  private static final String ACQUISITION_METHOD_PARAMETER = "acquisitionMethod";
  private static final String EXPORT_TYPE_CLAIMS = "CLAIMS";

  private final RestClient restClient;

  /**
   * Loads the Claims export configs that apply to a PO line, as a map of config id to config. The result is not cached,
   * so a created or changed config is used by the next claim.
   *
   * @param vendorId          vendor of the PO line's order
   * @param acquisitionMethod acquisition method of the PO line, null if the PO line has none
   * @param requestContext    Headers to make HTTP requests
   * @return Future of the matching configs, empty if no config applies
   */
  public Future<JsonObject> getClaimsConfigsForPoLine(String vendorId, String acquisitionMethod, RequestContext requestContext) {
    var requestEntry = new RequestEntry(resourcesPath(DATA_EXPORT_SPRING_EFFECTIVE_CONFIGS))
      .withQueryParameter(VENDOR_ID_PARAMETER, vendorId)
      .withQueryParameter(TYPE_PARAMETER, EXPORT_TYPE_CLAIMS);
    // RequestEntry fails on null values, so the optional parameter is only added when set
    if (acquisitionMethod != null) {
      requestEntry.withQueryParameter(ACQUISITION_METHOD_PARAMETER, acquisitionMethod);
    }
    return getExportConfigs(requestEntry, requestContext);
  }

  private Future<JsonObject> getExportConfigs(RequestEntry requestEntry, RequestContext requestContext) {
    return restClient.getAsJsonObject(requestEntry, requestContext)
      .map(exportConfigs -> {
        var result = new JsonObject();
        var configs = exportConfigs.getJsonArray(CONFIGS.getValue());
        for (int i = 0; i < configs.size(); i++) {
          var exportConfig = configs.getJsonObject(i);
          result.put(exportConfig.getString(CONFIG_ID.getValue()), exportConfig);
        }
        return result;
      });
  }

}
