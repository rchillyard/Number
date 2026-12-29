package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Gaussian, Shape, Trapezoid}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.prop.TableDrivenPropertyChecks

/**
  * The truth table for AbsoluteFuzz.getQualifiedString (#203).
  *
  * The authority is the GUM, JCGM 100:2008 (ISO/IEC Guide 98-3):
  * §7.2.2 gives the notation 100,021 47(35) g, the bracket being the uncertainty in units of the last digits shown;
  * §7.2.6 gives an uncertainty at most two significant digits, and rounds the estimate to match it.
  *
  * A Box is a bound, not a standard uncertainty (§4.3.7 would make it a/√3), so it keeps its own notation:
  * its half-width in [], up to two digits, rounded up, since a bound must never shrink, and a trailing zero dropped
  * ([30] says no more than [3]). So a Box written with two digits, such as 9.80665[35], renders as it was written.
  * Gaussian and Trapezoid show their standard uncertainty in (), two digits, rounded to nearest.
  * In both, the nominal value is rounded (never truncated), half up, to the place of the last fuzz digit.
  *
  * Every expected value below is DERIVED by those rules: round the fuzz, then round the value to its last digit.
  */
class AbsoluteFuzzRenderSpec extends AnyFlatSpec with Matchers with TableDrivenPropertyChecks {

  behavior of "AbsoluteFuzz.getQualifiedString"

  private def render(value: Double, magnitude: Double, shape: Shape): String = {
    val (embedded, str) = AbsoluteFuzz(magnitude, shape).getQualifiedString(value)
    embedded shouldBe true
    str
  }

  // Box: half-width, up to two digits, rounded up, trailing zero dropped, in [].
  private val boxTable = Table(
    ("value", "magnitude", "expected"),
    (100.0, 0.5, "100.0[5]"),
    (100.0, 0.19, "100.00[19]"),
    (100.0, 0.25, "100.00[25]"),
    (100.0, 0.299, "100.0[3]"), // 0.299 rounds up to 0.30, and [30] is [3]
    (100.0, 0.30, "100.0[3]"),
    (2.71828, 0.0815, "2.718[82]"),
    (67.65, 1.353, "6.77[14]E+01"), // fuzz >= 1, so scientific: 6.765 ± 0.1353 → ± 0.14
    (1.0, 0.01, "1.00[1]"),
    (2.71828, 0.0271828, "2.718[28]"),
    (3.14159, 0.0012, "3.1416[12]"),
    (9.81, 0.05, "9.81[5]"),
    (9.80665, 0.00035, "9.80665[35]") // as written, in Foucault1.sc
  )

  // Gaussian: standard uncertainty, the fewest digits that state it exactly, else two, rounded to nearest, in () (#1082).
  private val gaussianTable = Table(
    ("value", "magnitude", "expected"),
    (100.0, 0.5, "100.0(5)"),
    (100.0, 0.19, "100.00(19)"),
    (100.0, 0.25, "100.00(25)"),
    (100.0, 0.299, "100.00(30)"),
    (100.0, 0.30, "100.0(3)"),
    (2.71828, 0.0815, "2.718(82)"),
    (67.65, 1.353, "6.77(14)E+01"), // 6.765 rounds half up
    (1.0, 0.01, "1.00(1)"),
    (2.71828, 0.0271828, "2.718(27)"),
    (3.14159, 0.0012, "3.1416(12)"),
    (9.81, 0.05, "9.81(5)"),
    (1836.15267343, 1.1E-7, "1836.15267343(11)")
  )

  it should "render a Box as up to two digits of its half-width, rounded up, in []" in {
    forAll(boxTable) { (value, magnitude, expected) =>
      render(value, magnitude, Box) shouldBe expected
    }
  }

  it should "render a Gaussian as the fewest digits of its standard deviation that state it, else two, in ()" in {
    forAll(gaussianTable) { (value, magnitude, expected) =>
      render(value, magnitude, Gaussian) shouldBe expected
    }
  }

  it should "render a Trapezoid as two digits of its standard deviation in ()" in {
    // DERIVED: a = 0.1, b = 0.2, support 0.3; σ = √((0.01 + 0.04)/3) = √(1/60) = 0.1291 → 0.13.
    render(100.0, 0.3, Trapezoid(0.5)) shouldBe "100.00(13)"
  }

  it should "carry the mantissa into the next decade when rounding demands it" in {
    // DERIVED: 9.9996E-5 ± 0.03E-5 rounds to 10.00E-5, which is 1.000E-4 ± 0.003E-4; 3E-7 is one digit (#1082).
    render(9.9996E-5, 3.0E-7, Gaussian) shouldBe "1.000(3)E-04"
  }

  it should "render a negative value" in {
    render(-3.14159, 0.0012, Gaussian) shouldBe "-3.1416(12)"
  }

  // #970: the exponent used to be the value's alone, so a fuzz much larger than the value overflowed its two digits.
  it should "render a value much smaller than its uncertainty with a two-digit uncertainty" in {
    // DERIVED: u = 6.5E-11 is 65 at the 1E-12 place; 3.0E-13 is 0.30E-12, which rounds to 0. Was "3(650)E-13".
    render(3.0E-13, 6.5E-11, Gaussian) shouldBe "0(65)E-12"
    // DERIVED: u = 6.5E-11 is 6.5 at the 1E-11 place, so two digits reach the 1E-12 place: 1.2(65)E-11.
    render(1.2E-11, 6.5E-11, Gaussian) shouldBe "1.2(65)E-11"
    // DERIVED: a negative value rounds to 0 the same way.
    render(-3.0E-13, 6.5E-11, Gaussian) shouldBe "0(65)E-12"
  }

  it should "render a Box much wider than its value with a one-digit bound" in {
    // DERIVED: a half-width of 300 is [3] at the 1E+02 place, and 3 is 0.03E+02, which rounds to 0. Was "3[300]".
    render(3.0, 300.0, Box) shouldBe "0[3]E+02"
  }
}
