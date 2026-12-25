package org.folio.service.dataimport;

import static org.folio.ActionProfile.FolioRecord.MARC_BIBLIOGRAPHIC;
import static org.folio.ActionProfile.FolioRecord.ORDER;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.HashMap;
import java.util.List;
import java.util.UUID;

import org.folio.DataImportEventPayload;
import org.folio.MappingProfile;
import org.folio.ParsedRecord;
import org.folio.Record;
import org.folio.processing.exceptions.EventProcessingException;
import org.folio.rest.jaxrs.model.MappingDetail;
import org.folio.rest.jaxrs.model.MappingRule;
import org.folio.rest.jaxrs.model.ProfileSnapshotWrapper;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import io.vertx.core.Future;
import io.vertx.core.json.Json;
import io.vertx.core.json.JsonArray;
import io.vertx.core.json.JsonObject;

public class OrderMappingResultValidatorTest {

  private static final String INVALID_VALUE_MSG =
    "Invalid 'vendor' field value: organization with code '%s' was not found";
  private static final String MISSING_VALUE_MSG =
    "Value for 'vendor' field is missing: no value found in the MARC record for mapping '%s'";

  private final OrderMappingResultValidator validator = new OrderMappingResultValidator();

  @Test
  void shouldSucceedWhenVendorIsMapped() {
    DataImportEventPayload payload = buildPayload(vendorRule("970$a"), marcContent("a", "Bla"));
    payload.getContext().put(ORDER.value(), new JsonObject().put("vendor", UUID.randomUUID().toString()).encode());

    assertTrue(validator.validate(payload).succeeded());
  }

  @Test
  void shouldSucceedWhenProfileHasNoOrderVendorRule() {
    MappingRule rule = new MappingRule().withPath("order.po.orderType").withValue("\"One-Time\"").withEnabled("true");

    assertTrue(validator.validate(buildPayload(rule, marcContent("a", "Bla"))).succeeded());
  }

  @Test
  void shouldSucceedWhenVendorRuleIsDisabled() {
    MappingRule rule = vendorRule("970$a").withEnabled("false");

    assertTrue(validator.validate(buildPayload(rule, marcContent("a", "Bla"))).succeeded());
  }

  @Test
  void shouldFailWithInvalidValueWhenVendorWasNotMappedAndMappingIsMarcFieldValue() {
    Future<Void> result = validator.validate(buildPayload(vendorRule("970$a"), marcContent("a", "Bla")));

    assertFailure(result, INVALID_VALUE_MSG.formatted("Bla"));
  }

  @Test
  void shouldFailWithInvalidValueWhenVendorWasNotMappedAndMappingIsConstantValue() {
    Future<Void> result = validator.validate(buildPayload(vendorRule("\"InvalidCode\""), marcContent("a", "Other")));

    assertFailure(result, INVALID_VALUE_MSG.formatted("InvalidCode"));
  }

  @Test
  void shouldFailWithMissingValueWhenMarcFieldIsAbsent() {
    Future<Void> result = validator.validate(buildPayload(vendorRule("090$a"), marcContent("a", "Bla")));

    assertFailure(result, MISSING_VALUE_MSG.formatted("090$a"));
  }

  @Test
  void shouldFailWithMissingValueWhenMarcSubfieldIsAbsent() {
    Future<Void> result = validator.validate(buildPayload(vendorRule("970$a"), marcContent("b", "Bla")));

    assertFailure(result, MISSING_VALUE_MSG.formatted("970$a"));
  }

  @ParameterizedTest
  @ValueSource(strings = {"", "   "})
  void shouldFailWithMissingValueWhenMarcSubfieldValueIsBlank(String subfieldValue) {
    Future<Void> result = validator.validate(buildPayload(vendorRule("970$a"), marcContent("a", subfieldValue)));

    assertFailure(result, MISSING_VALUE_MSG.formatted("970$a"));
  }

  @Test
  void shouldReportMarcValueWhenNeitherMarcValueNorFallbackMatches() {
    Future<Void> result = validator.validate(buildPayload(vendorRule("970$a; else \"CODE\""), marcContent("a", "Bla")));

    assertFailure(result, INVALID_VALUE_MSG.formatted("Bla"));
  }

  @Test
  void shouldReportFallbackValueWhenMarcFieldIsAbsentAndFallbackDoesNotMatch() {
    Future<Void> result = validator.validate(buildPayload(vendorRule("090$a; else \"CODE\""), marcContent("a", "Bla")));

    assertFailure(result, INVALID_VALUE_MSG.formatted("CODE"));
  }

  @Test
  void shouldFailWhenPayloadHasNoMarcRecord() {
    DataImportEventPayload payload = buildPayload(vendorRule("970$a"), marcContent("a", "Bla"));
    payload.getContext().remove(MARC_BIBLIOGRAPHIC.value());

    assertFailure(validator.validate(payload), "Event payload context does not contain MARC_BIBLIOGRAPHIC data");
  }

  private void assertFailure(Future<Void> result, String expectedMessage) {
    assertTrue(result.failed());
    assertInstanceOf(EventProcessingException.class, result.cause());
    assertEquals(expectedMessage, result.cause().getMessage());
  }

  private MappingRule vendorRule(String mappingValue) {
    return new MappingRule()
      .withName("vendor")
      .withPath("order.po.vendor")
      .withValue(mappingValue)
      .withEnabled("true");
  }

  private String marcContent(String subfieldCode, String subfieldValue) {
    JsonObject vendorField = new JsonObject()
      .put("ind1", " ")
      .put("ind2", " ")
      .put("subfields", new JsonArray().add(new JsonObject().put(subfieldCode, subfieldValue)));

    return new JsonObject()
      .put("leader", "01314nam  22003851a 4500")
      .put("fields", new JsonArray().add(new JsonObject().put("970", vendorField)))
      .encode();
  }

  private DataImportEventPayload buildPayload(MappingRule rule, String marcContent) {
    MappingProfile mappingProfile = new MappingProfile()
      .withMappingDetails(new MappingDetail().withMappingFields(List.of(rule)));
    Record marcRecord = new Record().withParsedRecord(new ParsedRecord().withContent(marcContent));

    HashMap<String, String> context = new HashMap<>();
    context.put(MARC_BIBLIOGRAPHIC.value(), Json.encode(marcRecord));
    context.put(ORDER.value(), new JsonObject().encode());

    return new DataImportEventPayload()
      .withContext(context)
      .withCurrentNode(new ProfileSnapshotWrapper()
        .withContent(JsonObject.mapFrom(mappingProfile).getMap()));
  }
}
