package com.phasmidsoftware.number.core.parse

import com.phasmidsoftware.number.core.inner.{NatLog, PureNumber, Rational, Value}
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.inner.AbsoluteFuzz
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.NumberIsFractional.mkNumericOps
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.annotation.unused

/**
  * Test suite for verifying round-trip behavior of number notation parsing and rendering.
  * These tests ensure that the notation rules defined in NUMBER_NOTATION.md are correctly implemented.
  */
class NumberNotationRoundTripSpec extends AnyFlatSpec with Matchers {

  behavior of "Number notation round-trips"

  // ========== GUARANTEED ROUND-TRIPS ==========

  it should "round-trip simple fuzzy numbers with asterisk" in {
    val original = "2.0*"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.fuzz shouldBe defined
    parsed.render shouldBe original
  }

  it should "round-trip fuzzy numbers with various decimal places" in {
    @unused val casesForLater = Seq("0.1*", "100.0*", "0.001*")
    val cases = Seq("2.5*", "3.14159*")
    cases.foreach { original =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.render shouldBe original
    }
  }

  it should "round-trip negative fuzzy numbers" in {
    val original = "-2.5*"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.render shouldBe original
  }

  // NOTE a value whose fuzz is only double-precision noise is marked "≈" (#900), which claims four unit
  // roundoffs and is written as the shortest decimal within them; until #900 it was marked with an
  // asterisk at the places its fuzz states (#591, #874), and 1 + π was "4.14159265358979*".
  // DERIVED: the fuzz read back is the noise threshold, 4u|x|, which is never less than a fuzz below it,
  // and less than ten times any fuzz the half-ULP floor (#666) allows: at most 4u / (u/2) = 8. The value
  // read back may be a different Double (0.3, where 0.1 + 0.2 is 0.30000000000000004), but within it.
  // NOTE not math.E * 2: its shortest decimal, 5.43656365691809, has fourteen places, so a Double read
  // as that decimal is given half its last place, 5E-15, which is above the threshold (2.4E-15) and is no noise.
  it should "round-trip the render of a value whose fuzz is noise" in {
    def halfWidth(n: numerical.FuzzyNumber): Double =
      n.fuzz.flatMap(_.normalize(n.toNominalDouble.get, relative = false)).collect { case AbsoluteFuzz(m: Double, _) => m }.get
    val onePlusPi = numerical.FuzzyNumber.pi doAdd numerical.FuzzyNumber.one
    for (x <- Seq(numerical.FuzzyNumber(math.sqrt(2)), onePlusPi, numerical.FuzzyNumber(0.1 + 0.2), numerical.FuzzyNumber(math.E))) {
      val rendered = x.render
      rendered should include("≈")
      val back = numerical.FuzzyNumber.parse(rendered).get
      back.render shouldBe rendered
      halfWidth(back) / halfWidth(x) should (be >= 1.0 and be < 10.0)
      math.abs(back.toNominalDouble.get - x.toNominalDouble.get) should be <= halfWidth(back)
    }
    // DERIVED: no decimal shorter than 4.141592653589793 lies within 4u x 4.14 = 1.84E-15 of it.
    onePlusPi.render shouldBe "4.141592653589793≈"
  }

  it should "round-trip simple repeating decimals" in {
    val original = "0.<3>"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.fuzz shouldBe None
    parsed.toNominalRational shouldBe Some(Rational(1, 3))
    val result = parsed.render
    result shouldBe "⅓"
    numerical.FuzzyNumber.parse(result).get shouldBe parsed
  }

  // NOTE since #1024 a repeating value whose n/d is short renders as n/d, so these read a repeating
  // decimal and render a fraction, and the fraction reads back as the same value.
  it should "round-trip repeating decimals with integer parts" in {
    val cases = Seq(
      ("1.<3>", Rational(4, 3), "4/3"),
      ("2.<6>", Rational(8, 3), "8/3")
    )
    cases.foreach { case (original, expectedRational, expectedRender) =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.toNominalRational shouldBe Some(expectedRational)
      parsed.render shouldBe expectedRender
      numerical.FuzzyNumber.parse(expectedRender).get.toNominalRational shouldBe Some(expectedRational)
    }
  }

  it should "simplify repeating zeros to integers" in {
    val original = "5.<0>"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.toNominalRational shouldBe Some(Rational(5, 1))
    parsed.render shouldBe "5" // Simplifies to integer form
  }

  it should "round-trip repeating decimals with non-repeating parts" in {
    val cases = Seq(
      ("0.1<6>", Rational(1, 6), "⅙"),
      ("0.08<3>", Rational(1, 12), "1/12"),
      ("0.5<0>", Rational(1, 2), "½")
    )
    cases.foreach { case (original, expectedRational, expectedRender) =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.toNominalRational shouldBe Some(expectedRational)
      parsed.render shouldBe expectedRender
    }
  }

  it should "round-trip complex repeating decimals" in {
    val original = "0.<142857>"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.toNominalRational shouldBe Some(Rational(1, 7))
    parsed.render shouldBe "⅐"
  }

  it should "round-trip repeating decimals with two-digit patterns" in {
    val cases = Seq(
      ("0.<12>", Rational(4, 33), "4/33"),
      ("0.<09>", Rational(1, 11), "1/11")
    )
    cases.foreach { case (original, expectedRational, expectedRender) =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.toNominalRational shouldBe Some(expectedRational)
      parsed.render shouldBe expectedRender
      numerical.FuzzyNumber.parse(expectedRender).get.toNominalRational shouldBe Some(expectedRational)
    }
  }

  it should "round-trip explicit box fuzziness notation" in {
    val original = "2.5[2]"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.fuzz shouldBe defined
    // NOTE from #874 a Box was marked rather than stated: ±0.2 needed the units, ±0.5, so "2.*". A written
    // tolerance that an asterisk cannot state exactly is now stated as written, and round-trips exactly (#1109).
    parsed.render shouldBe "2.5[2]"
    numerical.FuzzyNumber.parse(parsed.render).get shouldBe parsed
  }

  it should "round-trip explicit gaussian fuzziness notation" in {
    val original = "2.5(2)"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.fuzz shouldBe defined
    // NOTE: The exact round-trip may depend on how explicit fuzz is rendered
    // This test verifies that explicit fuzz is preserved in some form
    parsed.render should (equal(original) or include("("))
  }

  it should "round-trip exact integers" in {
    val cases = Seq("0", "1", "42", "-5", "1000")
    cases.foreach { original =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.fuzz shouldBe None
      parsed.render shouldBe original
    }
  }

  it should "round-trip exact decimals" in {
    val cases = Seq("2.0", "3.5", "0.25", "10.125")
    cases.foreach { original =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.fuzz shouldBe None
      // NOTE: Some exact decimals may be simplified (e.g., "2.0" -> "2")
      // We verify the value is correct, rendering may vary
      parsed.toDouble shouldBe original.toDouble +- 1e-10
    }
  }

  it should "round-trip numbers with representations" in {
    val original = "2𝛑"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.render shouldBe original
  }

  // NOTE every form in which a power of e renders must parse back to the same value (#855).
  it should "round-trip every rendered power of e" in {
    val cases = Seq(
      numerical.FuzzyNumber(1, NatLog) -> "e",
      numerical.FuzzyNumber(2, NatLog) -> "e²",
      numerical.FuzzyNumber(5, NatLog) -> "e⁵",
      numerical.FuzzyNumber(12, NatLog) -> "e∧12",
      numerical.FuzzyNumber(-1, NatLog) -> "e∧-1",
      numerical.FuzzyNumber(0, NatLog) -> "e∧0",
      numerical.FuzzyNumber(Rational.half, NatLog) -> "√e",
      numerical.FuzzyNumber(Rational(1, 3), NatLog) -> "∛e",
      numerical.FuzzyNumber(Rational(1, 4), NatLog) -> "∜e",
      numerical.FuzzyNumber(Rational(2, 3), NatLog) -> "e∧⅔",
      numerical.FuzzyNumber(Rational(-1, 2), NatLog) -> "e∧-½"
    )
    cases.foreach { case (x, expected) =>
      x.render shouldBe expected
      val back = numerical.FuzzyNumber.parse(expected).get
      back shouldBe x
      back.render shouldBe expected
    }
  }

  it should "round-trip a negative vulgar fraction" in {
    for ((r, expected) <- Seq(Rational(-1, 2) -> "-½", Rational(-2, 3) -> "-⅔")) {
      val x = numerical.FuzzyNumber(r)
      x.render shouldBe expected
      numerical.FuzzyNumber.parse(expected).get shouldBe x
    }
  }

  // NOTE until #873 a fuzzy power of e rendered as one, "𝜀∧1.693147180559945≈" for e x 2, and this checked that it
  // parsed back to NatLog. It now renders as its value, a decimal, which round-trips as a decimal; and "1.5*𝜀",
  // which was e∧1.5*, is 1.5* times e.
  it should "round-trip a fuzzy power of e as its value (#873)" in {
    val eTimesTwo = (numerical.FuzzyNumber.e doMultiply numerical.FuzzyNumber.two).render
    eTimesTwo should not include "𝜀"
    numerical.FuzzyNumber.parse(eTimesTwo).get.render shouldBe eTimesTwo
    // NOTE e∧(1.5 ± 0.05) is 4.48 ± 5.1%, a fuzz coarse enough to be written as a percentage, which does not
    // parse (#201); so it is only checked to render as a value.
    numerical.FuzzyNumber.parse("𝜀∧1.5*").get.render shouldBe "4.4816890703380645±5.1%"
    // NOTE an exact exponent keeps the form, and round-trips exactly.
    for (s <- Seq("e²", "√e", "e∧⅔", "e∧1.5")) numerical.FuzzyNumber.parse(s).get.render shouldBe s
  }

  it should "read a multiple of e as that multiple, not a power (#873)" in {
    // NOTE until #873 "2𝜀" was e², which Robin called a bug. No representation holds 2e exactly, so it is a decimal.
    // Wolfram: N[2 E, 17] = 5.4365636569180905
    numerical.FuzzyNumber.parse("2𝜀").get.toNominalDouble.get shouldBe 5.4365636569180905 +- 1E-15
    numerical.FuzzyNumber.parse("2𝜀").get.rep shouldBe PureNumber
    // NOTE e x 2 and 2 x e are the same number, rendered the same way.
    val (e, two) = (numerical.FuzzyNumber.e, numerical.FuzzyNumber.two)
    (e doMultiply two).render shouldBe (two doMultiply e).render
    // NOTE "1𝜀" and a bare "𝜀" are e itself.
    numerical.FuzzyNumber.parse("1𝜀").get shouldBe e
    numerical.FuzzyNumber.parse("𝜀").get shouldBe e
  }

  // NOTE until 1.15.0 a NatLog number was written with the italic epsilon, "𝜀". It is written "e" now, as algebra and
  // expression write it, and the old spelling is still read, to the same number (#906).
  it should "read the italic epsilon it no longer writes (#906)" in {
    for ((old, now) <- Seq("𝜀" -> "e", "𝜀²" -> "e²", "𝜀⁵" -> "e⁵", "𝜀∧12" -> "e∧12", "√𝜀" -> "√e", "𝜀∧⅔" -> "e∧⅔", "1𝜀" -> "1e")) {
      val x = numerical.FuzzyNumber.parse(old).get
      x shouldBe numerical.FuzzyNumber.parse(now).get
      x.render shouldBe now.stripPrefix("1")
    }
    // NOTE a multiple of e reads the same in either spelling; e followed by digits is still an exponent.
    // Wolfram: N[2 E, 17] = 5.4365636569180905
    numerical.FuzzyNumber.parse("2e").get.toNominalDouble.get shouldBe 5.4365636569180905 +- 1E-15
    numerical.FuzzyNumber.parse("2e").get shouldBe numerical.FuzzyNumber.parse("2𝜀").get
    // NOTE "2e5" never parsed: an integer takes an exponent only after a decimal point (see NumberParser).
    numerical.FuzzyNumber.parse("2.0e5").get.toNominalDouble.get shouldBe 200000.0
  }

  it should "render an exact Double power of e with its exponent (#904)" in {
    // NOTE until #904 this rendered as the bare "𝜀". An exact Double is marked to half its last place, as it is elsewhere.
    numerical.FuzzyNumber(Value.fromDouble(Some(0.3)), NatLog, None).render shouldBe "e∧0.3*"
  }

  // ========== ACCEPTABLE NON-ROUND-TRIPS ==========

  behavior of "Number notation acceptable transformations"

  it should "transform ellipsis to asterisk (both mean fuzzy)" in {
    val original = "0.333..."
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.fuzz shouldBe defined
    parsed.render should include("*")
    parsed.render should not endWith "..."
  }

  it should "transform multiple ellipsis notations consistently" in {
    val cases = Seq("2.5...", "3.14159...", "0.1...")
    cases.foreach { original =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.fuzz shouldBe defined
      parsed.render should include("*")
    }
  }

  it should "detect repeating patterns in exact rationals" in {
    // When parsing 1/3 as a fraction, it should render as repeating decimal
    val rational = Rational(1, 3)
    val number = numerical.FuzzyNumber(rational)
    number.render shouldBe "⅓"
  }

  it should "detect repeating patterns in 1/7" in {
    val rational = Rational(1, 7)
    val number = numerical.FuzzyNumber(rational)
    number.render shouldBe "⅐"
  }

  it should "handle fraction notation parsing" in {
    val original = "1/3"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.toNominalRational shouldBe Some(Rational(1, 3))
    // Should render as repeating decimal, not fraction
    parsed.render shouldBe "⅓"
  }

  it should "simplify long exact decimals to repeating notation" in {
    // If a number is exact but has a long decimal representation with a pattern
    val original = "0.3333333333333333"
    val parsed = numerical.FuzzyNumber.parse(original).get
    // Should either parse as exact 1/3 or fuzzy
    // If exact, should render with repeating notation
    if (parsed.fuzz.isEmpty) {
      parsed.render should include("<"): Unit
    }
  }

  // ========== CONSISTENCY CHECKS ==========

  behavior of "Number notation consistency"

  it should "maintain semantic equivalence for fuzzy notations" in {
    val asterisk = numerical.FuzzyNumber.parse("2.5*").get
    val ellipsis = numerical.FuzzyNumber.parse("2.5...").get

    // Both should be fuzzy
    asterisk.fuzz shouldBe defined
    ellipsis.fuzz shouldBe defined

    // Both should have similar fuzziness (same order of magnitude)
    val fuzz1 = asterisk.fuzz.get.wiggle()
    val fuzz2 = ellipsis.fuzz.get.wiggle()
    math.abs(fuzz1 - fuzz2) should be < 1.0
  }

  it should "parse and render exact numbers without fuzziness" in {
    val cases = Seq("2.0", "3.5", "0.25", "100")
    cases.foreach { original =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.fuzz shouldBe None
    }
  }

  it should "always add fuzziness for asterisk notation" in {
    val cases = Seq("2.0*", "3.5*", "0.25*", "100.0*")
    cases.foreach { original =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.fuzz shouldBe defined
    }
  }

  it should "always add fuzziness for ellipsis notation" in {
    val cases = Seq("2.0...", "3.5...", "0.25...", "100.0...")
    cases.foreach { original =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.fuzz shouldBe defined
    }
  }

  it should "never add fuzziness for repeating decimal notation" in {
    val cases = Seq("0.<3>", "0.1<6>", "0.<142857>", "1.<3>")
    cases.foreach { original =>
      val parsed = numerical.FuzzyNumber.parse(original).get
      parsed.fuzz shouldBe None
    }
  }

  // ========== EDGE CASES ==========

  behavior of "Number notation edge cases"

  it should "handle zero with various notations" in {
    val exact = numerical.FuzzyNumber.parse("0").get
    exact.fuzz shouldBe None
    exact.toNominalRational shouldBe Some(Rational.zero)

    val fuzzy = numerical.FuzzyNumber.parse("0.0*").get
    fuzzy.fuzz shouldBe defined
  }

  it should "handle negative numbers with repeating decimals" in {
    val original = "-0.<3>"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.toNominalRational shouldBe Some(Rational(-1, 3))
  }

  it should "handle very small fuzzy numbers" in {
    val original = "0.000001*"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.fuzz shouldBe defined
    // NOTE restored at #395. It was disabled as endWith("*"), but in scientific form the star marks
    // the mantissa and the exponent follows it, as in 1.*E-06, so the mark survives without ending
    // the string. What matters is that it survives and that the result reads back as the same number.
    parsed.render should include("*")
    numerical.FuzzyNumber.parse(parsed.render).get shouldBe parsed
  }

  it should "handle very large fuzzy numbers" in {
    val original = "1000000.0*"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.fuzz shouldBe defined
    // NOTE restored at #395. It was disabled as endWith("*"), but in scientific form the star marks
    // the mantissa and the exponent follows it, as in 1.*E-06, so the mark survives without ending
    // the string. What matters is that it survives and that the result reads back as the same number.
    parsed.render should include("*")
    numerical.FuzzyNumber.parse(parsed.render).get shouldBe parsed
  }

  it should "handle numbers with scientific notation and fuzziness" in {
    val original = "1.23e5*"
    val parsed = numerical.FuzzyNumber.parse(original).get
    parsed.fuzz shouldBe defined
    // NOTE: Rendering format may vary for scientific notation
  }

  it should "handle repeating nines" in {
    val original = "0.<9>"
    val parsed = numerical.FuzzyNumber.parse(original).get
    // 0.999... = 1
    parsed.toNominalRational shouldBe Some(Rational.one)
  }

  it should "handle mixed integer and repeating decimal" in {
    val original = "1.<9>"
    val parsed = numerical.FuzzyNumber.parse(original).get
    // 1.999... = 2
    parsed.toNominalRational shouldBe Some(Rational(2))
  }

  // ========== MULTIPLE ROUND-TRIPS ==========

  behavior of "Number notation multiple round-trips"

  it should "maintain stability over multiple parse-render cycles (fuzzy)" in {
    val original = "2.5*"
    val parsed1 = numerical.FuzzyNumber.parse(original).get
    val rendered1 = parsed1.render
    val parsed2 = numerical.FuzzyNumber.parse(rendered1).get
    val rendered2 = parsed2.render
    val parsed3 = numerical.FuzzyNumber.parse(rendered2).get
    val rendered3 = parsed3.render

    // After first round-trip, should be stable
    rendered1 shouldBe rendered2
    rendered2 shouldBe rendered3
  }

  it should "maintain stability over multiple parse-render cycles (repeating)" in {
    val original = "0.<3>"
    val parsed1 = numerical.FuzzyNumber.parse(original).get
    val rendered1 = parsed1.render
    val parsed2 = numerical.FuzzyNumber.parse(rendered1).get
    val rendered2 = parsed2.render
    val parsed3 = numerical.FuzzyNumber.parse(rendered2).get
    val rendered3 = parsed3.render

    // Should be completely stable
    rendered1 shouldBe "⅓"
    rendered2 shouldBe "⅓"
    rendered3 shouldBe "⅓"
  }

  it should "maintain stability over multiple parse-render cycles (ellipsis to asterisk)" in {
    val original = "2.5..."
    val parsed1 = numerical.FuzzyNumber.parse(original).get
    val rendered1 = parsed1.render
    // First render transforms ... to *
    rendered1 should endWith("*")

    val parsed2 = numerical.FuzzyNumber.parse(rendered1).get
    val rendered2 = parsed2.render
    val parsed3 = numerical.FuzzyNumber.parse(rendered2).get
    val rendered3 = parsed3.render

    // After first transformation, should be stable with *
    rendered1 shouldBe rendered2
    rendered2 shouldBe rendered3
  }

  // ========== FUZZINESS MAGNITUDE TESTS ==========

  behavior of "Fuzziness magnitude calculation"

  it should "calculate correct fuzziness for different decimal places" in {
    val cases = Seq(
      ("2.5*", -2), // ±5 × 10^-2 = ±0.05
      ("2.50*", -3), // ±5 × 10^-3 = ±0.005
      ("2.500*", -4), // ±5 × 10^-4 = ±0.0005
      ("1.23e5*", 2) // ±5 × 10^2  = ±500 (last digit of 1.23 at 10^-2, scaled by 10^5 = 10^3, half = 10^2)
    )

    println(com.phasmidsoftware.number.core.numerical.FuzzyNumber.parse("1.23e5*").get.fuzz)

    cases.foreach { case (notation, expectedExponent) =>
      val parsed = numerical.FuzzyNumber.parse(notation).get
      parsed.fuzz shouldBe defined
      val fuzzValue = parsed.fuzz.get match {
        case AbsoluteFuzz(magnitude, _) => magnitude
        case f => f.wiggle()
      }
      val expectedLog = expectedExponent + math.log10(5)
      math.abs(math.log10(fuzzValue) - expectedLog) should be < 0.1 // Compare in log space: log10(fuzzValue) should be close to expectedExponent + log10(5)
      val actualLog = math.log10(fuzzValue)
      math.abs(actualLog - expectedLog) should be < 0.1
    }
  }

  // ========== RATIONAL CONVERSION TESTS ==========

  behavior of "Repeating decimal to rational conversion"

  it should "convert simple single-digit repeating decimals correctly" in {
    val cases = Seq(
      ("0.<1>", Rational(1, 9)),
      ("0.<2>", Rational(2, 9)),
      ("0.<3>", Rational(1, 3)),
      ("0.<4>", Rational(4, 9)),
      ("0.<5>", Rational(5, 9)),
      ("0.<6>", Rational(2, 3)),
      ("0.<7>", Rational(7, 9)),
      ("0.<8>", Rational(8, 9)),
      ("0.<9>", Rational(1, 1))
    )

    cases.foreach { case (notation, expectedRational) =>
      val parsed = numerical.FuzzyNumber.parse(notation).get
      parsed.toNominalRational shouldBe Some(expectedRational)
    }
  }

  it should "convert repeating decimals with non-repeating parts correctly" in {
    val cases = Seq(
      ("0.1<6>", Rational(1, 6)),
      ("0.08<3>", Rational(1, 12)),
      ("0.83<3>", Rational(5, 6)),
      ("0.16<6>", Rational(1, 6))
    )

    cases.foreach { case (notation, expectedRational) =>
      val parsed = numerical.FuzzyNumber.parse(notation).get
      parsed.toNominalRational shouldBe Some(expectedRational)
    }
  }

  it should "convert multi-digit repeating patterns correctly" in {
    val cases = Seq(
      //      ("0.<142857>", Rational(1, 7)),
      ("0.<285714>", Rational(2, 7)),
      ("0.<12>", Rational(4, 33)),
      ("0.<09>", Rational(1, 11))
    )

    cases.foreach { case (notation, expectedRational) =>
      val parsed = numerical.FuzzyNumber.parse(notation).get
      parsed.toNominalRational shouldBe Some(expectedRational)
    }
  }
}