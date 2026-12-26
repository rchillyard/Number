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
    config.getString("number.render.rational-style") shouldBe "auto"
    config.getInt("number.render.fraction-width") shouldBe 10
    config.getInt("number.render.longest-period") shouldBe 10
    config.getBoolean("number.render.vulgar-fractions") shouldBe true
    config.getDouble("number.render.scientific-at-least") shouldBe 10000.0
    config.getDouble("number.render.scientific-below") shouldBe 0.001
    config.getInt("number.render.stated-digits") shouldBe 2
    config.getDouble("number.render.percentage-above") shouldBe 0.0001
    config.getInt("number.render.continued-fraction-terms") shouldBe 5
    config.getDouble("number.fuzzy.comparison-confidence") shouldBe Fuzziness.oneSigma
    config.getDouble("number.fuzzy.negligible-ratio") shouldBe 10.0
    config.getDouble("number.fuzzy.negligible-ratio-linear") shouldBe 200.0
    config.getDouble("number.rational.tolerance") shouldBe 1E-14
    config.getLong("number.rational.max-denominator") shouldBe 1000000000L
    config.getInt("number.parse.exact-decimal-places") shouldBe 14
    config.getInt("number.parse.exact-trailing-zeros") shouldBe 2
  }

  it should "be what the library reads" in {
    Notation.rationalStyle shouldBe RationalStyle.Auto
    Notation.fractionWidth shouldBe 10
    Notation.longestPeriod shouldBe 10
    Notation.useVulgarFractions shouldBe true
    Notation.scientificAtLeast shouldBe 10000.0
    Notation.scientificBelow shouldBe 0.001
    Notation.statedDigits shouldBe 2
    Notation.percentageAbove shouldBe 0.0001
    Notation.continuedFractionTerms shouldBe 5
    Fuzziness.comparisonConfidence shouldBe Fuzziness.oneSigma
    Fuzziness.negligibleRatio shouldBe 10.0
    Fuzziness.linearNegligibleRatio shouldBe 200.0
    Tolerance.standardTolerance shouldBe Tolerance(1E-14, BigInt(1000000000L))
  }

  behavior of "RationalStyle.parse"

  it should "read any of the three styles, ignoring case, and nothing else" in {
    RationalStyle.parse("decimal") shouldBe RationalStyle.Decimal
    RationalStyle.parse("Fraction") shouldBe RationalStyle.Fraction
    RationalStyle.parse("AUTO") shouldBe RationalStyle.Auto
    an[IllegalArgumentException] should be thrownBy RationalStyle.parse("lossless")
  }

  behavior of "Rational.renderLossless with explicit settings"

  it should "write the defaults as renderLossless does" in {
    // DERIVED: 1/8 = 0.125 terminates; 1/7 has a period of 6; 1/17 has a period of 16.
    Rational(1, 8).renderLossless(RationalStyle.Decimal, vulgar = true, 10) shouldBe "⅛"
    Rational(22, 7).renderLossless(RationalStyle.Decimal, vulgar = true, 10) shouldBe "3.<142857>"
    Rational(1, 17).renderLossless(RationalStyle.Decimal, vulgar = true, 10) shouldBe "1/17"
    Rational(22, 7).renderLossless(RationalStyle.Auto, vulgar = true, 10, 10) shouldBe "22/7"
    Rational(22, 7).renderLossless shouldBe "22/7"
    Rational(1, 17).renderLossless shouldBe "1/17"
  }

  it should "write a short repeating value as n/d in the Auto style, but a terminating one as a decimal (#1024)" in {
    // DERIVED: 157/50 = 3.14 terminates; 22/7 = 3.<142857>; 1/300000000 = 0.00000000<3>.
    def auto(r: Rational, vulgar: Boolean = true, width: Int = 10) = r.renderLossless(RationalStyle.Auto, vulgar, 10, width)
    auto(Rational(157, 50)) shouldBe "3.14"
    auto(Rational(3, 2), vulgar = false) shouldBe "1.5"
    auto(Rational(22, 7)) shouldBe "22/7"
    auto(Rational(-22, 7)) shouldBe "-22/7"
    auto(Rational(1, 12)) shouldBe "1/12"
    auto(Rational(1, 3)) shouldBe "⅓"
    auto(Rational(1, 3), vulgar = false) shouldBe "1/3"
    // NOTE an n/d wider than fractionWidth falls back to the Decimal style's rule.
    auto(Rational(22, 7), width = 3) shouldBe "3.<142857>"
    auto(Rational(1, 300000000)) shouldBe "0.00000000<3>"
    auto(Rational(1, 30000000)) shouldBe "1/30000000"
  }

  it should "avoid the glyphs when vulgar is false" in {
    Rational(1, 8).renderLossless(RationalStyle.Decimal, vulgar = false, 10) shouldBe "0.125"
    Rational(-3, 4).renderLossless(RationalStyle.Decimal, vulgar = false, 10) shouldBe "-0.75"
    Rational(1, 2).renderLossless(RationalStyle.Decimal, vulgar = false, 10) shouldBe "0.5"
    Rational(1, 3).renderLossless(RationalStyle.Decimal, vulgar = false, 10) shouldBe "0.<3>"
  }

  it should "always write n/d in the Fraction style, but keep whole numbers and glyphs" in {
    Rational(5, 16).renderLossless(RationalStyle.Fraction, vulgar = true, 10) shouldBe "5/16"
    Rational(22, 7).renderLossless(RationalStyle.Fraction, vulgar = true, 10) shouldBe "22/7"
    Rational(-22, 7).renderLossless(RationalStyle.Fraction, vulgar = false, 10) shouldBe "-22/7"
    Rational(1, 8).renderLossless(RationalStyle.Fraction, vulgar = false, 10) shouldBe "1/8"
    Rational(1, 8).renderLossless(RationalStyle.Fraction, vulgar = true, 10) shouldBe "⅛"
    Rational(6, 3).renderLossless(RationalStyle.Fraction, vulgar = true, 10) shouldBe "2"
  }

  it should "write a period longer than longestPeriod as n/d" in {
    Rational(22, 7).renderLossless(RationalStyle.Decimal, vulgar = false, 5) shouldBe "22/7"
    Rational(1, 17).renderLossless(RationalStyle.Decimal, vulgar = false, 16) shouldBe "0.<0588235294117647>"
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
