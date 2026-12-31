package com.phasmidsoftware.number.algebra.core

import com.phasmidsoftware.number.algebra.eager.{Angle, NaturalExponential, Real, WholeNumber}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Gaussian, RelativeFuzz}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Tests of how a `MaybeFuzzy` value renders: `asAbsolute`, the one extension method `MaybeFuzzy`
  * has, against `show` and `render`, for `Real`, `Angle`, `InversePower` and `NaturalExponential`.
  *
  * NOTE every expected value of a fuzzy rendering is checked against the GUM (JCGM 100:2008 §7.2):
  * at most two digits of uncertainty, with the value rounded to match. A Box fuzz is shown as its
  * half-width, rounded up, by the #203 decision. Each is marked DERIVED with its working.
  *
  * NOTE until #584 these tests were named after `asRelative` and `asPercentage`, which `MaybeFuzzy`
  * lost in the renderable refactoring: `show` gives the relative form now. The tests kept the old
  * names, asserted `show` or `render` instead, and left their `asAbsolute` assertions commented
  * out, so they recorded whatever the code did. Duplicates are merged, each test is named for
  * what it calls, and the commented-out assertions are back, with derived values.
  */
class MaybeFuzzySpec extends AnyFlatSpec with Matchers {

  behavior of "MaybeFuzzy rendering of Real"

  // NOTE this used to expect "3.14159*" from both, which is the defect #738 reports: the value is
  // EXACT, and the `*` means approximate, so it rendered identically to a fuzzy 3.14159.
  it should "render an exact Real the same way with show and asAbsolute" in {
    val r = Real("3.14159")
    r.isExact shouldBe true
    r.show shouldBe "3.14159"
    r.asAbsolute shouldBe "3.14159"
  }

  // DERIVED: u = 0.5, one digit states it exactly, so the value is shown to one decimal place (#1082).
  it should "show a Real with absolute fuzz" in {
    val r = Real(100, Some(AbsoluteFuzz(0.5, Gaussian)))
    r.show shouldBe "100.0(5)" // #1082; #203 made it "100.00(50)"
  }

  // DERIVED: u = 1.0, so in scientific form 1.000(10)E+02. `show` gives whichever of that and the
  // percentage form is shorter (FuzzyNumber.show), and 1.0 of 100 is 1%: so 100±1%. The fuzz
  // above, at 0.5%, goes the other way: 100.0±0.50% is longer than 100.00(50).
  it should "render, show and asAbsolute a Real with absolute fuzz" in {
    val r = Real(100.0, Some(AbsoluteFuzz(1.0, Gaussian)))
    r.render shouldBe "1.00(1)E+02" // #1082; #203 made it "1.000(10)E+02"
    r.show shouldBe "100±1%"
    r.asAbsolute shouldBe "1.00(1)E+02" // #1082
  }

  // DERIVED: 1% of 100 is u = 1.0, so asAbsolute is the same as for the absolute fuzz above.
  it should "show a Real with relative fuzz as a percentage, and asAbsolute as absolute" in {
    val r = Real(100.0, Some(RelativeFuzz(0.01, Gaussian)))
    r.show shouldBe "100±1%"
    r.asAbsolute shouldBe "1.00(1)E+02" // #1082
  }

  behavior of "MaybeFuzzy rendering of Angle"

  it should "render an exact Angle 𝛑/4 the same way with show and asAbsolute" in {
    val a = Angle.piBy4
    a.show shouldBe "¼𝛑"
    a.asAbsolute shouldBe a.render
  }

  // DERIVED: the fuzz is in units of 𝛑, like the value: 0.25 ± 0.01 of a 𝛑. In radians that is
  // 0.785398 ± 0.031416, two digits 0.785(31), which asAbsolute gives in scientific form.
  // Relative, 0.01/0.25 is 4%.
  //
  // NOTE `show` keeps the value in units of 𝛑, as `render` does (#683); until 1.16.1 it converted a fuzzy
  // angle to radians, 0.785±4%, while an exact one kept its 𝛑.
  it should "render, show and asAbsolute a fuzzy Angle with absolute fuzz" in {
    val a = Angle(Real(0.25, Some(AbsoluteFuzz(0.01, Gaussian))))
    a.render shouldBe "0.25(1)𝛑" // #1082; #203 made it "0.250(10)𝛑"
    a.show shouldBe "0.25(1)𝛑"
    a.asAbsolute shouldBe "7.85(31)E-01"
  }

  // NOTE these assert the fuzz stated below actually reaches the renderer. Until #530 it did not:
  // Angle.normalize dropped it and rebuilt the angle from the bare Double. They passed anyway,
  // because the replacement fuzz for Real(0.25) was ±0.005, which is exactly 2% of 0.25. The
  // coincidence only came to light when Real(0.25) became exact (#618).
  //
  // DERIVED: 2% of 0.25 is 0.005, so 0.250(5) of a 𝛑 (#683: it was 0.785±2%, in radians); 2% of 0.785398
  // is u = 0.015708, two digits 0.785(16).
  it should "show and asAbsolute a fuzzy Angle with relative fuzz" in {
    val a = Angle(Real(0.25, Some(RelativeFuzz(0.02, Gaussian))))
    a.show shouldBe "0.250(5)𝛑"
    a.asAbsolute shouldBe "7.85(16)E-01"
  }

  // NOTE a distinct fuzz must survive as a distinct fuzz, not be replaced by one that happens to
  // match. 1% of 0.25 is ±0.0025, which Real(0.25) would never have produced (#530).
  it should "carry a fuzz that the old reconstruction could not have reproduced" in {
    val a = Angle(Real(0.25, Some(RelativeFuzz(0.01, Gaussian))))
    a.show shouldBe "0.250±1%𝛑" // #683: it was 0.785±1%, in radians
  }

  behavior of "MaybeFuzzy rendering of InversePower"

  it should "render an exact InversePower the same way with asAbsolute" in {
    val ip = (Real(2).fuzzy.asNumber.get).squareRoot // √2
    // NOTE: "Real(2)", not "Real(2.0)": `Real.toString` now renders its `Rational` value with
    // `renderLossless`, and an exact 2 is whole.
    ip.toString shouldBe "InversePower(2,Real(2))"
    // NOTE was "√2.0*" until #738. The radicand is exact, and this renders it through `show`,
    // so fixing `render` alone would have left the star here -- which is why `show` is gated too.
    ip.render shouldBe "√2"
    ip.asAbsolute shouldBe ip.render
  }

  // DERIVED: d√x = dx / 2√x, so u = 0.001 / 2.828427 = 0.000354 on 1.414214: 1.41421(35).
  it should "render and asAbsolute a fuzzy InversePower with absolute fuzz" in {
    val ip = (Real(2, Some(AbsoluteFuzz(0.001, Gaussian)))).squareRoot
    ip.render shouldBe "√2.000(1)" // #1082; #203 made it "√2.0000(10)"
    ip.asAbsolute shouldBe "1.41421(35)"
  }

  // DERIVED: a square root halves a relative fuzz, so 5% becomes 2.5%, u = 0.035355 on 1.414214:
  // 1.414(35). `render` and `show` give the radicand, with its own 5%.
  it should "render, show and asAbsolute a fuzzy InversePower with relative fuzz" in {
    // Test for Issue #204
    val ip = (Real(2, Some(RelativeFuzz(0.05, Gaussian)))).squareRoot
    ip.render shouldBe "√2.0(1)" // #1081: a Gaussian is stated in brackets, 5% of 2 = 0.1
    ip.show shouldBe "√2.0(1)" // show takes the shorter of render and the percentage form
    ip.asAbsolute shouldBe "1.414(35)"
  }

  behavior of "MaybeFuzzy rendering of NaturalExponential"

  // NOTE until #584 this test was called "render exact NaturalExponential" and built a fuzzy one,
  // which made it a copy of the next test. An exact exponent has no fuzz, so asAbsolute falls
  // back to render (#544).
  it should "render an exact NaturalExponential the same way with asAbsolute" in {
    val nl = NaturalExponential(WholeNumber(1))
    nl.maybeFuzz shouldBe None
    nl.asAbsolute shouldBe nl.render
  }

  // DERIVED: d(e^x) = e^x dx, so u = 0.01 × 2.718282 = 0.027183: 2.718(27).
  it should "show and asAbsolute a fuzzy NaturalExponential with absolute fuzz" in {
    val nl = NaturalExponential(Real(1.0, Some(AbsoluteFuzz(0.01, Gaussian))))
    nl.show shouldBe "e^1.00(1)" // #1082; #203 made it "e^1.000(10)"
    nl.asAbsolute shouldBe "2.718(27)"
  }

  // DERIVED: 3% of an exponent of 1 is dx = 0.03, so u = 0.03 × 2.718282 = 0.081548: 2.718(82).
  it should "show and asAbsolute a fuzzy NaturalExponential with relative fuzz" in {
    val nl = NaturalExponential(Real(1, Some(RelativeFuzz(0.03, Gaussian))))
    nl.show shouldBe "e^1.00(3)" // #1081: a Gaussian is stated in brackets, 3% of 1 = 0.03
    nl.asAbsolute shouldBe "2.718(82)"
  }

  behavior of "MaybeFuzzy rendering edge cases"

  // DERIVED: a Box is shown as its half-width (#203), 2 on 50, which is 4%; and in scientific
  // form 5.00[20]E+01, from which the #203 rule drops the trailing zero, and the place with it:
  // 5.0[2]E+01.
  it should "show and asAbsolute a Real with a Box fuzz" in {
    val r = Real(50.0, Some(AbsoluteFuzz(2.0, Box)))
    r.show shouldBe "50.0±4%"
    r.asAbsolute shouldBe "5.0[2]E+01"
  }

  // NOTE this body was empty but for a commented `r.asPercentage shouldBe "1.0000(1)E+03"`, with
  // no `r` to call it on. Relative fuzz this small renders in parenthetical form rather than as a
  // percentage, which is the point worth checking (#677).
  //
  // DERIVED: u = 1000 × 1.0E-7 = 0.0001, one digit: 1000.0000(1) (#1082).
  it should "show a very small relative fuzz in parenthetical form" in {
    val r = Real(1000.0, Some(RelativeFuzz(1.0E-7, Gaussian)))
    r.show shouldBe "1000.0000(1)" // #1082; #203 made it "1000.00000(10)"
  }

  it should "show a very large relative fuzz as a percentage" in {
    val r = Real(10.0, Some(RelativeFuzz(0.5, Gaussian)))
    r.show should include("50%")
  }
}
