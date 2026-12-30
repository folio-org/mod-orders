package org.folio.rest.impl;

import javax.money.convert.MonetaryConversions;

import io.vertx.core.ThreadingModel;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.folio.config.ApplicationConfig;
import org.folio.dbschema.ObjectMapperTool;
import org.folio.kafka.SimpleConfigurationReader;
import org.folio.kafka.filtering.TenantEntitlementFilterProperties;
import org.folio.kafka.services.ModuleIdResolver;
import org.folio.rest.resource.interfaces.InitAPI;
import org.folio.spring.SpringContextUtil;
import org.folio.verticle.CancelledJobExecutionConsumerVerticle;
import org.folio.verticle.DataImportConsumerVerticle;
import org.folio.verticle.consumers.SpringVerticleFactory;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.context.support.AbstractApplicationContext;

import com.fasterxml.jackson.databind.DeserializationConfig;
import com.fasterxml.jackson.databind.SerializationConfig;

import io.vertx.core.AsyncResult;
import io.vertx.core.Context;
import io.vertx.core.DeploymentOptions;
import io.vertx.core.Future;
import io.vertx.core.Handler;
import io.vertx.core.Vertx;
import io.vertx.core.json.jackson.DatabindCodec;
import io.vertx.core.spi.VerticleFactory;

/**
 * The class initializes vertx context adding spring context
 */
public class InitAPIs implements InitAPI {

  private final Logger log = LogManager.getLogger();

  private static final String SPRING_CONTEXT_KEY = "springContext";

  @Value("${orders.kafka.consumer.instancesNumber:1}")
  private int dataImportConsumerInstancesNumber;

  @Override
  public void init(Vertx vertx, Context context, Handler<AsyncResult<Boolean>> resultHandler) {
    vertx.executeBlocking(() -> {
        checkModuleVersion();
        SerializationConfig serializationConfig = ObjectMapperTool.getMapper().getSerializationConfig();
        DeserializationConfig deserializationConfig = ObjectMapperTool.getMapper().getDeserializationConfig();

        DatabindCodec.mapper().setConfig(serializationConfig);
        DatabindCodec.mapper().setConfig(deserializationConfig);
        SpringContextUtil.init(vertx, context, ApplicationConfig.class);
        SpringContextUtil.autowireDependencies(this, context);
        initJavaMoney();

        return deployConsumersVerticles(vertx)
          .onSuccess(v -> log.info("Consumer Verticles were successfully started"))
          .onFailure(t -> log.error("Consumer Verticles were not started", t));
      })
      .onComplete(result -> {
        if (result.succeeded()) {
          resultHandler.handle(Future.succeededFuture(true));
        } else {
          log.error("Failure to init API", result.cause());
          resultHandler.handle(Future.failedFuture(result.cause()));
        }
      });
  }

  private Future<Void> deployConsumersVerticles(Vertx vertx) {
    AbstractApplicationContext springContext = vertx.getOrCreateContext().get(SPRING_CONTEXT_KEY);
    VerticleFactory verticleFactory = springContext.getBean(SpringVerticleFactory.class);
    vertx.registerVerticleFactory(verticleFactory);

    var dataImportConsumerOptions = new DeploymentOptions()
      .setThreadingModel(ThreadingModel.WORKER)
      .setInstances(dataImportConsumerInstancesNumber);
    var deployDataImportConsumerFuture = vertx.deployVerticle(getVerticleName(verticleFactory, DataImportConsumerVerticle.class), dataImportConsumerOptions);

    var cancelledJobConsumerOptions = new DeploymentOptions()
      .setThreadingModel(ThreadingModel.WORKER);
    var deployCancelledJobConsumerFuture = vertx.deployVerticle(getVerticleName(verticleFactory, CancelledJobExecutionConsumerVerticle.class), cancelledJobConsumerOptions);

    return Future.all(deployDataImportConsumerFuture, deployCancelledJobConsumerFuture)
      .mapEmpty();
  }

  private <T> String getVerticleName(VerticleFactory verticleFactory, Class<T> clazz) {
    return verticleFactory.prefix() + ":" + clazz.getName();
  }

  private void checkModuleVersion() {
    if (TenantEntitlementFilterProperties.isEnabled()
      && SimpleConfigurationReader.getValue(ModuleIdResolver.MODULE_VERSION, null) == null) {
      throw new IllegalStateException(ModuleIdResolver.MODULE_VERSION + " must be set to the exact module version, the same as "
        + "in the sidecar, when the Kafka tenant filter is enabled");
    }
  }

  private void initJavaMoney() {
    try {
      log.info("Available currency rates providers {}", MonetaryConversions.getDefaultConversionProviderChain());
    } catch (Exception e) {
      log.error("Java Money API preload failed", e);
    }
  }
}
