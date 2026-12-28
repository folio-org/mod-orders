package org.folio.service.dataimport;

import static java.lang.String.format;
import static org.apache.commons.lang3.StringUtils.isBlank;
import static org.apache.commons.lang3.StringUtils.isNotBlank;
import static org.folio.ActionProfile.FolioRecord.MARC_BIBLIOGRAPHIC;

import java.io.IOException;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

import org.apache.commons.lang3.StringUtils;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.folio.ActionProfile.FolioRecord;
import org.folio.DataImportEventPayload;
import org.folio.MappingProfile;
import org.folio.dbschema.ObjectMapperTool;
import org.folio.processing.exceptions.EventProcessingException;
import org.folio.processing.mapping.defaultmapper.processor.parameters.MappingParameters;
import org.folio.processing.mapping.mapper.MappingContext;
import org.folio.processing.mapping.mapper.reader.Reader;
import org.folio.processing.mapping.mapper.reader.record.marc.MarcBibReaderFactory;
import org.folio.processing.value.Value;
import org.folio.rest.jaxrs.model.MappingRule;
import org.springframework.stereotype.Component;

import io.vertx.core.Future;
import io.vertx.core.json.JsonObject;

/**
 * Validates values of the order and order line which were mapped from the incoming MARC record.
 * A field is validated only if the mapping profile contains an enabled mapping rule for it.
 * The mapping leaves a field empty both when the incoming value does not match any existing record
 * and when there is no incoming value at all, so the incoming value is read once again to report the actual reason.
 */
@Component
public class OrderMappingResultValidator {

  private static final Logger LOGGER = LogManager.getLogger();
  private static final String INVALID_VALUE_MSG = "Could not map '%s' field: %s with code '%s' was not found";
  private static final String MISSING_VALUE_MSG =
    "Could not map '%s' field: no value found in the MARC record for mapping '%s'";
  private static final char PATH_DELIMITER = '.';
  private static final String ERRORS_DELIMITER = "; ";

  private static final List<ValidatedField> VALIDATED_FIELDS = List.of(
    new ValidatedField(EntityType.ORDER, "vendor", "vendor", "organization")
  );

  /**
   * Validates mapped order and order line stored in the event payload context.
   * The current node of the event payload has to be the mapping profile which was used for the mapping.
   *
   * @param eventPayload event payload containing the mapping result
   * @return succeeded future if all validated fields are correct, otherwise failed future
   * with {@link EventProcessingException} describing all the invalid fields
   */
  public Future<Void> validate(DataImportEventPayload eventPayload) {
    try {
      MappingProfile mappingProfile = ObjectMapperTool.getMapper()
        .convertValue(eventPayload.getCurrentNode().getContent(), MappingProfile.class);

      List<String> errors = new ArrayList<>();
      for (ValidatedField field : VALIDATED_FIELDS) {
        Optional<MappingRule> mappingRule = findMappingRule(mappingProfile, field);
        if (mappingRule.isPresent() && isBlank(getMappedValue(eventPayload, field))) {
          errors.add(buildErrorMessage(eventPayload, field, mappingRule.get()));
        }
      }

      if (errors.isEmpty()) {
        return Future.succeededFuture();
      }
      String errorMessage = String.join(ERRORS_DELIMITER, errors);
      LOGGER.warn("validate:: jobExecutionId: '{}', {}", eventPayload.getJobExecutionId(), errorMessage);
      return Future.failedFuture(new EventProcessingException(errorMessage));
    } catch (Exception e) {
      LOGGER.warn("validate:: Failed to validate mapped order/order line, jobExecutionId: '{}'",
        eventPayload.getJobExecutionId(), e);
      return Future.failedFuture(e);
    }
  }

  private Optional<MappingRule> findMappingRule(MappingProfile mappingProfile, ValidatedField field) {
    return mappingProfile.getMappingDetails().getMappingFields().stream()
      .filter(rule -> field.mappingRulePath().equals(rule.getPath()))
      .filter(rule -> Boolean.parseBoolean(rule.getEnabled()) && isNotBlank(rule.getValue()))
      .findFirst();
  }

  private String getMappedValue(DataImportEventPayload eventPayload, ValidatedField field) {
    JsonObject json = new JsonObject(eventPayload.getContext().get(field.entityType().contextKey));
    String[] names = StringUtils.split(field.path(), PATH_DELIMITER);
    for (int i = 0; i < names.length - 1 && json != null; i++) {
      json = json.getJsonObject(names[i]);
    }
    return json == null ? null : json.getString(names[names.length - 1]);
  }

  private String buildErrorMessage(DataImportEventPayload eventPayload, ValidatedField field,
                                   MappingRule mappingRule) throws IOException {
    Value<?> incomingValue = readIncomingValue(eventPayload, mappingRule);
    if (incomingValue.getType() != Value.ValueType.MISSING) {
      return format(INVALID_VALUE_MSG, field.name(), field.referencedRecord(), incomingValue.getValue());
    }
    return format(MISSING_VALUE_MSG, field.name(), mappingRule.getValue());
  }

  private Value<?> readIncomingValue(DataImportEventPayload eventPayload, MappingRule mappingRule) throws IOException {
    if (isBlank(eventPayload.getContext().get(MARC_BIBLIOGRAPHIC.value()))) {
      throw new EventProcessingException("Event payload context does not contain MARC_BIBLIOGRAPHIC data");
    }

    Reader reader = new MarcBibReaderFactory().createReader();
    reader.initialize(eventPayload, new MappingContext().withMappingParameters(new MappingParameters()));
    // the rule name is omitted on purpose: it makes the reader return the incoming value as is,
    // instead of replacing it with id of the matched record
    return reader.read(new MappingRule()
      .withPath(mappingRule.getPath())
      .withValue(mappingRule.getValue()));
  }

  /**
   * @param entityType       entity which contains the field
   * @param path             path of the field within the entity
   * @param name             field name used in error messages
   * @param referencedRecord type of the record the incoming code refers to
   */
  private record ValidatedField(EntityType entityType, String path, String name, String referencedRecord) {

    String mappingRulePath() {
      return entityType.mappingRulePrefix + path;
    }
  }

  private enum EntityType {
    ORDER("order.po.", FolioRecord.ORDER.value()),
    PO_LINE("order.poLine.", "PO_LINE");

    private final String mappingRulePrefix;
    private final String contextKey;

    EntityType(String mappingRulePrefix, String contextKey) {
      this.mappingRulePrefix = mappingRulePrefix;
      this.contextKey = contextKey;
    }
  }

}
