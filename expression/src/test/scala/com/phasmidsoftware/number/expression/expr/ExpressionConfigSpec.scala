/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.matchers.LogOff
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class ExpressionConfigSpec extends AnyFlatSpec with should.Matchers {

  behavior of "ExpressionConfig (#868)"

  it should "take its default from core's reference.conf, with no application.conf of its own" in {
    val config = ConfigFactory.load()
    config.getString("number.logging.expression-matchers") shouldBe "off"
    config.hasPath("number.expression.match-log-level") shouldBe false
    ExpressionConfig.matchLogLevel shouldBe LogOff
  }
}
