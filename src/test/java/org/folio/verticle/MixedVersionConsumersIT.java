package org.folio.verticle;

import static org.awaitility.Awaitility.await;
import static org.folio.DataImportEventTypes.DI_INCOMING_MARC_BIB_FOR_ORDER_PARSED;
import static org.folio.DataImportEventTypes.DI_INVENTORY_INSTANCE_MATCHED;
import static org.folio.DataImportEventTypes.DI_JOB_CANCELLED;
import static org.folio.DataImportEventTypes.DI_ORDER_CREATED_READY_FOR_POST_PROCESSING;
import static org.folio.TestConfig.MODULE_VERSION;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.TreeSet;
import java.util.UUID;
import java.util.concurrent.ConcurrentSkipListSet;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;

import org.apache.kafka.clients.admin.Admin;
import org.apache.kafka.clients.admin.AdminClientConfig;
import org.apache.kafka.clients.admin.GroupListing;
import org.apache.kafka.clients.producer.KafkaProducer;
import org.apache.kafka.clients.producer.ProducerConfig;
import org.apache.kafka.clients.producer.ProducerRecord;
import org.apache.kafka.common.serialization.StringSerializer;
import org.folio.DataImportEventTypes;
import org.folio.TestConfig;
import org.folio.kafka.AsyncRecordHandler;
import org.folio.kafka.KafkaConfig;
import org.folio.kafka.filtering.TenantEntitlementFilterProperties;
import org.folio.kafka.services.ModuleIdResolver;
import org.folio.okapi.common.XOkapiHeaders;
import org.folio.rest.impl.InitAPIs;
import org.folio.rest.jaxrs.model.Event;
import org.folio.rest.tools.utils.ModuleName;
import org.folio.service.caches.CancelledJobsIdsCache;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import io.vertx.core.Future;
import io.vertx.core.Promise;
import io.vertx.core.Verticle;
import io.vertx.core.Vertx;
import io.vertx.core.http.HttpServer;
import io.vertx.core.json.Json;
import io.vertx.core.json.JsonArray;

public class MixedVersionConsumersIT {

  private static final Duration TIMEOUT = Duration.ofSeconds(60);
  private static final Duration SKIPPED_EVENTS_DELAY = Duration.ofSeconds(2);
  private static final String VERSION_2 = "2.0.0";
  private static final String VERSION_3 = "3.0.0";
  private static final String TENANT_2 = "tenant2";
  private static final String TENANT_3 = "tenant3";

  private static String bootstrapServers;

  private Vertx vertx;
  private HttpServer sidecar;
  private KafkaConfig kafkaConfig;

  @BeforeAll
  static void startKafka() {
    TestConfig.startKafkaMockServer();
    bootstrapServers = TestConfig.kafkaContainer.getBootstrapServers();
  }

  @AfterAll
  static void stopKafka() {
    TestConfig.closeKafkaMockServer();
  }

  @BeforeEach
  void setUp() throws Exception {
    vertx = Vertx.vertx();
    kafkaConfig = KafkaConfig.builder()
      .envId("env-" + UUID.randomUUID())
      .kafkaHost(TestConfig.kafkaContainer.getHost())
      .kafkaPort(TestConfig.kafkaContainer.getFirstMappedPort().toString())
      .build();
    var tenantByModuleId = Map.of("mod-orders-" + VERSION_2, TENANT_2, "mod-orders-" + VERSION_3, TENANT_3);
    sidecar = get(vertx.createHttpServer()
      .requestHandler(request -> {
        var moduleId = request.path().replace("/entitlements/modules/", "");
        request.response().end(JsonArray.of(tenantByModuleId.get(moduleId)).encode());
      })
      .listen(0));
  }

  @AfterEach
  void tearDown() throws Exception {
    ((Map<?, ?>) ReflectionTestUtils.getField(
      Class.forName("org.folio.kafka.filtering.TenantEntitlementFilterProvider"), "FILTERS_BY_MODULE_ID")).clear();
    get(vertx.close());
  }

  @Test
  void dataImportConsumersShouldUseModuleIdAsConsumerGroup() throws Exception {
    deploy(dataImportVerticle(new ConcurrentSkipListSet<>()), MODULE_VERSION, false);

    var moduleId = "mod-orders-" + MODULE_VERSION;
    var expected = new TreeSet<>(Set.of(
      DI_INCOMING_MARC_BIB_FOR_ORDER_PARSED.value() + "." + moduleId,
      DI_INVENTORY_INSTANCE_MATCHED.value() + "." + moduleId,
      DI_ORDER_CREATED_READY_FOR_POST_PROCESSING.value() + "." + moduleId));
    await().atMost(TIMEOUT).untilAsserted(() -> {
      var groups = consumerGroups(MODULE_VERSION);
      groups.removeIf(group -> group.startsWith(DI_JOB_CANCELLED.value()));
      assertEquals(expected, groups);
    });
  }

  @Test
  void moduleShouldNotStartWhenTenantFilterIsEnabledWithoutModuleVersion() {
    var original = (Properties) System.getProperties().clone();
    System.setProperty(TenantEntitlementFilterProperties.ENABLED, "true");
    System.clearProperty(ModuleIdResolver.MODULE_VERSION);
    try {
      Promise<Boolean> started = Promise.promise();
      new InitAPIs().init(vertx, vertx.getOrCreateContext(), started::handle);

      var failure = assertThrows(ExecutionException.class, () -> get(started.future()));
      assertInstanceOf(IllegalStateException.class, failure.getCause());
    } finally {
      System.setProperties(original);
    }
  }

  @Test
  void consumersShouldUseVersionFromPomWhenModuleVersionIsNotSet() throws Exception {
    deploy(dataImportVerticle(new ConcurrentSkipListSet<>()), null, false);
    deploy(cancelledJobsVerticle(new CancelledJobsIdsCache(5)), null, false);

    var moduleId = "mod-orders-" + ModuleName.getModuleVersion();
    await().atMost(TIMEOUT).untilAsserted(() -> {
      var groups = consumerGroups(ModuleName.getModuleVersion());
      assertEquals(4, groups.size());
      assertTrue(groups.contains(DI_INVENTORY_INSTANCE_MATCHED.value() + "." + moduleId));
      assertTrue(groups.stream().anyMatch(group -> group.startsWith(DI_JOB_CANCELLED.value() + "." + moduleId + "-")));
    });
  }

  @Test
  void dataImportConsumersShouldProcessOnlyEventsOfTenantsEntitledToModuleVersion() throws Exception {
    var processedByVersion2 = new ConcurrentSkipListSet<String>();
    var processedByVersion3 = new ConcurrentSkipListSet<String>();
    deploy(dataImportVerticle(processedByVersion2), VERSION_2, true);
    deploy(dataImportVerticle(processedByVersion3), VERSION_3, true);

    send(DI_INVENTORY_INSTANCE_MATCHED, TENANT_3, "event1");
    send(DI_INVENTORY_INSTANCE_MATCHED, TENANT_2, "event2");
    send(DI_INVENTORY_INSTANCE_MATCHED, TENANT_3, "event3");

    await().atMost(TIMEOUT).until(() -> processedByVersion2.contains("event2")
      && processedByVersion3.containsAll(List.of("event1", "event3")));
    await().during(SKIPPED_EVENTS_DELAY).atMost(TIMEOUT).untilAsserted(() -> {
      assertEquals(Set.of("event2"), processedByVersion2);
      assertEquals(Set.of("event1", "event3"), processedByVersion3);
    });
  }

  @Test
  void everyInstanceShouldReceiveCancelledJobsOfTenantsEntitledToItsVersion() throws Exception {
    var version2Instance1 = new CancelledJobsIdsCache(5);
    var version2Instance2 = new CancelledJobsIdsCache(5);
    var version3 = new CancelledJobsIdsCache(5);
    deploy(cancelledJobsVerticle(version2Instance1), VERSION_2, true);
    deploy(cancelledJobsVerticle(version2Instance2), VERSION_2, true);
    deploy(cancelledJobsVerticle(version3), VERSION_3, true);

    send(DI_JOB_CANCELLED, TENANT_2, Json.encode(new Event().withEventPayload("job2")));
    send(DI_JOB_CANCELLED, TENANT_3, Json.encode(new Event().withEventPayload("job3")));

    await().atMost(TIMEOUT).until(() -> version2Instance1.contains("job2") && version2Instance2.contains("job2")
      && version3.contains("job3"));
    await().during(SKIPPED_EVENTS_DELAY).atMost(TIMEOUT).untilAsserted(() -> {
      assertFalse(version2Instance1.contains("job3"));
      assertFalse(version2Instance2.contains("job3"));
      assertFalse(version3.contains("job2"));
    });
    var groups = consumerGroups(VERSION_2).stream()
      .filter(group -> group.startsWith(DI_JOB_CANCELLED.value()))
      .toList();
    assertEquals(2, groups.size());
    groups.forEach(group -> assertTrue(
      group.matches("DI_JOB_CANCELLED\\.mod-orders-2\\.0\\.0-[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}"), group));
  }

  private DataImportConsumerVerticle dataImportVerticle(Set<String> processedEvents) {
    var verticle = new DataImportConsumerVerticle();
    AsyncRecordHandler<String, String> handler = kafkaRecord -> {
      processedEvents.add(kafkaRecord.value());
      return Future.succeededFuture(kafkaRecord.key());
    };
    ReflectionTestUtils.setField(verticle, "kafkaConfig", kafkaConfig);
    ReflectionTestUtils.setField(verticle, "loadLimit", 5);
    ReflectionTestUtils.setField(verticle, "maxDistributionNumber", 100);
    ReflectionTestUtils.setField(verticle, "dataImportKafkaHandler", handler);
    return verticle;
  }

  private CancelledJobExecutionConsumerVerticle cancelledJobsVerticle(CancelledJobsIdsCache cache) {
    return new CancelledJobExecutionConsumerVerticle(cache, kafkaConfig, 1000);
  }

  private void deploy(Verticle verticle, String moduleVersion, boolean isTenantFilterEnabled) throws Exception {
    var original = (Properties) System.getProperties().clone();
    System.setProperty(TenantEntitlementFilterProperties.ENABLED, Boolean.toString(isTenantFilterEnabled));
    System.setProperty(TenantEntitlementFilterProperties.OKAPI_URL, "http://localhost:" + sidecar.actualPort());
    if (moduleVersion == null) {
      System.clearProperty(ModuleIdResolver.MODULE_VERSION);
    } else {
      System.setProperty(ModuleIdResolver.MODULE_VERSION, moduleVersion);
    }
    try {
      get(vertx.deployVerticle(verticle));
    } finally {
      System.setProperties(original);
    }
  }

  private void send(DataImportEventTypes eventType, String tenant, String value) throws Exception {
    var topic = String.join(".", kafkaConfig.getEnvId(), "Default", "ALL", eventType.value());
    var producerRecord = new ProducerRecord<>(topic, "key", value);
    producerRecord.headers().add(XOkapiHeaders.TENANT, tenant.getBytes(StandardCharsets.UTF_8));
    Map<String, Object> config = Map.of(ProducerConfig.BOOTSTRAP_SERVERS_CONFIG, bootstrapServers);
    try (var producer = new KafkaProducer<>(config, new StringSerializer(), new StringSerializer())) {
      producer.send(producerRecord).get(30, TimeUnit.SECONDS);
    }
  }

  private static Set<String> consumerGroups(String moduleVersion) throws Exception {
    try (var admin = Admin.create(Map.<String, Object>of(AdminClientConfig.BOOTSTRAP_SERVERS_CONFIG, bootstrapServers))) {
      return admin.listGroups().all().get(30, TimeUnit.SECONDS).stream()
        .map(GroupListing::groupId)
        .filter(group -> group.contains(".mod-orders-" + moduleVersion))
        .collect(Collectors.toCollection(TreeSet::new));
    }
  }

  private static <T> T get(Future<T> future) throws Exception {
    return future.toCompletionStage().toCompletableFuture().get(30, TimeUnit.SECONDS);
  }

}
