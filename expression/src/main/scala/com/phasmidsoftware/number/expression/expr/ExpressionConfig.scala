package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.matchers.{LogDebug, LogInfo, LogLevel, LogOff}
import com.typesafe.config.ConfigFactory
import org.slf4j.LoggerFactory

/**
  * A configuration object for expression-related settings. This object is responsible
  * for loading and providing specific configurations used to control behavior such as
  * log levels during expression matching.
  *
  * It uses the `ConfigFactory` to load configuration settings and determines the
  * appropriate log level for expression matching based on the `number.logging.expression-matchers`
  * property, whose default is in core's reference.conf (#868). Until 1.15.0, the property it replaced,
  * `number.expression.match-log-level`, is read instead if it is set, with a warning.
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
    val legacy = "number.expression.match-log-level"
    val key =
      if (config.hasPath(legacy)) {
        LoggerFactory.getLogger(getClass).warn(s"$legacy is deprecated: set number.logging.expression-matchers instead")
        legacy
      }
      else "number.logging.expression-matchers"
    config.getString(key).toLowerCase match {
      case "off" => LogOff
      case "info" => LogInfo
      case "debug" => LogDebug
      case _ => LogOff
    }
  }

  private lazy val config = ConfigFactory.load()
}