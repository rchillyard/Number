package com.phasmidsoftware.number.core.inner

import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * The defaults in core's reference.conf, and the members that read them (#927).
  *
  * A setting is read once, so a spec can see only the defaults: these pin them, so that a change to
  * reference.conf is a change someone meant.
  */
class ConfigurationSpec extends AnyFlatSpec with Matchers {

  private val config = ConfigFactory.load()

  behavior of "core's reference.conf"

  it should "have the documented defaults" in {
    config.getBoolean("number.render.strict-gum") shouldBe false
    config.getInt("number.render.longest-overline") shouldBe 10
    config.getDouble("number.render.scientific-at-least") shouldBe 10000.0
    config.getDouble("number.render.scientific-below") shouldBe 0.001
    config.getInt("number.render.stated-digits") shouldBe 2
    config.getDouble("number.render.percentage-above") shouldBe 0.0001
    config.getInt("number.render.continued-fraction-terms") shouldBe 5
    config.getDouble("number.fuzzy.comparison-confidence") shouldBe Fuzziness.oneSigma
    config.getDouble("number.rational.tolerance") shouldBe 1E-14
    config.getLong("number.rational.max-denominator") shouldBe 1000000000L
    config.getInt("number.parse.exact-decimal-places") shouldBe 14
    config.getInt("number.parse.exact-trailing-zeros") shouldBe 2
  }

  it should "be what the library reads" in {
    Notation.scientificAtLeast shouldBe 10000.0
    Notation.scientificBelow shouldBe 0.001
    Notation.statedDigits shouldBe 2
    Notation.percentageAbove shouldBe 0.0001
    Notation.continuedFractionTerms shouldBe 5
    Fuzziness.comparisonConfidence shouldBe Fuzziness.oneSigma
    Tolerance.standardTolerance shouldBe Tolerance(1E-14, BigInt(1000000000L))
  }

  behavior of "Notation.useScientific"

  it should "switch at the configured thresholds" in {
    Notation.useScientific(9999.0) shouldBe false
    Notation.useScientific(10000.0) shouldBe true
    Notation.useScientific(0.001) shouldBe false
    Notation.useScientific(0.000999) shouldBe true
    Notation.useScientific(0.0) shouldBe false
  }
}
