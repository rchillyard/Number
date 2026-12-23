package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.matchers.{LogDebug, LogInfo, LogLevel, LogOff}
import com.typesafe.config.ConfigFactory

/**
  * A configuration object for expression-related settings. This object is responsible
  * for loading and providing specific configurations used to control behavior such as
  * log levels during expression matching.
  *
  * It uses the `ConfigFactory` to load configuration settings and determines the
  * appropriate log level for expression matching based on the `number.logging.expression-matchers`
  * property, whose default is in core's reference.conf (#868). Before 1.14.0 it was
  * `number.expression.match-log-level`, which 1.15.0 no longer reads (#910).
  *
  * The supported log levels are:
  * - "off": Corresponds to `LogOff`.
  * - "info": Corresponds to `LogInfo`.
  * - "debug": Corresponds to `LogDebug`.
  *
  * If the property is not specified or does not match any of the expected values, the log level defaults to `LogOff`.
  */
object ExpressionConfig {

  val matchLogLevel: LogLevel = {
    config.getString("number.logging.expression-matchers").toLowerCase match {
      case "off" => LogOff
      case "info" => LogInfo
      case "debug" => LogDebug
      case _ => LogOff
    }
  }

  private lazy val config = ConfigFactory.load()
}