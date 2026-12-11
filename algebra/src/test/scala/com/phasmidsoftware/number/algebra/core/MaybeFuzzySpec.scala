package com.phasmidsoftware.number.algebra.core

import com.phasmidsoftware.number.algebra.eager.InversePower.squareRoot
import com.phasmidsoftware.number.algebra.eager.{Angle, NaturalExponential, Real}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Gaussian, RelativeFuzz}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * The `MaybeFuzzySpec` class contains a suite of unit tests for validating the behavior
  * of extension methods applied to mathematical concepts with potential fuzziness, such as `Real`, `Angle`,
  * `InversePower`, and `NaturalExponential`. These methods facilitate rendering and representation adjustments
  * for both exact and fuzzy values under various configurations.
  *
  * CONSIDER these tests document the current behavior of these methods and types but this isn't (#584)
  * necessarily the best way to do it.
  * We should consider revising the API to make it more intuitive.
  *
  * The tests cover the following primary scenarios:
  * - Rendering exact and fuzzy values using absolute fuzziness (`asAbsolute`).
  * - Rendering fuzzy values using relative fuzziness (`asRelative`).
  * - Representing values in percentage notation (`asPercentage`).
  * - Special cases and edge conditions, such as handling very small or large fuzziness and non-standard fuzz shapes like `Box`.
  *
  * Test cases are grouped and organized under behavioral descriptions specific to the type being tested.
  *
  * Features tested:
  * - Proper conversion and rendering of exact numerical values.
  * - Accurate handling of fuzzy values derived from absolute or relative fuzz inputs.
  * - Edge cases for specific configurations, ensuring correctness under extreme conditions.
  *
  * Behaviour of key mathematical types:
  * - `Real`: Validates rendering formats for exact, absolute, and relative fuzzy values.
  * - `Angle`: Tests the rendering of angles in radians with fuzziness incorporated.
  * - `InversePower`: Ensures proper handling of fuzzy square roots and similar expressions.
  * - `NaturalExponential`: Validates fuzzy natural logarithmic expressions.
  *
  * Additional focus is given to correct formatting and precision in the rendered outputs
  * for all supported types and fuzziness configurations.
  */
class MaybeFuzzySpec extends AnyFlatSpec with Matchers {

  behavior of "MaybeFuzzy extension methods for Real"

  // NOTE this used to expect "3.14159*" from both, which is the defect #738 reports: the value is
  // EXACT, and the `*` means approximate, so it rendered identically to a fuzzy 3.14159.
  it should "render exact Real with asAbsolute" in {
    val r = Real("3.14159")
    r.isExact shouldBe true
    r.show shouldBe "3.14159"
    r.asAbsolute shouldBe "3.14159"
  }

  it should "render fuzzy Real with absolute fuzz using asAbsolute" in {
    val r = Real(100, Some(AbsoluteFuzz(0.5, Gaussian)))
    r.show shouldBe "100.00(50)" // #203: was "100.0(5)"
  }

  it should "render fuzzy Real with relative fuzz using asAbsolute" in {
    val r = Real(100.0, Some(RelativeFuzz(0.01, Gaussian))) // 1% relative
    r.show shouldBe "100±1%"
    //    r.asAbsolute shouldBe "1.00(1)E+02" // Converts to absolute notation
  }

  it should "render fuzzy Real with asRelative" in {
    val r = Real(100.0, Some(RelativeFuzz(0.01, Gaussian)))
    r.show shouldBe "100±1%"
  }

  it should "render fuzzy Real with absolute fuzz using asRelative" in {
    val r = Real(100.0, Some(AbsoluteFuzz(1.0, Gaussian)))
    r.render shouldBe "1.000(10)E+02" // #203: was "1.00(1)E+02"
    //    r.asRelative shouldBe "100.0±1.0%" // Converts to relative decimal (1.0/100.0 = 0.01)
  }

  it should "render fuzzy Real with asPercentage" in {
    val r = Real(100.0, Some(RelativeFuzz(0.01, Gaussian)))
    r.show shouldBe "100±1%"
  }

  behavior of "MaybeFuzzy extension methods for Angle"

  it should "render exact Angle 𝛑/4 with asAbsolute" in {
    val a = Angle.piBy4 // 45 degrees
    a.show shouldBe "¼\uD835\uDED1" // Not sure of exact format
    a.asAbsolute shouldBe a.render
  }

  it should "render fuzzy Angle 𝛑/4 with absolute fuzz using asAbsolute" in {
    // NOTE `pending` sat between the setup and the assertions, naming no issue, so neither had
    // ever run. Run at last, they fail -- and the EXPECTATIONS were wrong, not the code.
    //
    // The fuzz is in units of \uD835\uDED1, like the value: 0.25 \u00B1 0.01 of a \uD835\uDED1. In radians that is
    // 0.7854 \u00B1 0.0314, so `asAbsolute` of 7.85(31)E-01 is right and the old expectation of
    // "0.78(1)" was not -- it read the \u00B10.01 as radians. Relative, 0.01/0.25 is 4%, which is
    // what `show` says.
    //
    // The old first expectation, "0.25(1)\uD835\uDED1", is the value of `render`, not of `show`. Both are
    // asserted below, because the pair of them is the one real finding here: `show` and
    // `render` agree for an EXACT angle (both "\u00BC\uD835\uDED1", see the test above) and disagree for a
    // fuzzy one. Filed as #683.
    val a = Angle(Real(0.25, Some(AbsoluteFuzz(0.01, Gaussian))))
    a.render shouldBe "0.250(10)\uD835\uDED1" // #203: was "0.25(1)\uD835\uDED1"
    a.show shouldBe "0.785\u00B14%"
    a.asAbsolute shouldBe "7.85(31)E-01"
  }

  // NOTE these assert the fuzz stated below actually reaches the renderer. Until #530 it did not:
  // Angle.normalize dropped it and rebuilt the angle from the bare Double. They passed anyway,
  // because the replacement fuzz for Real(0.25) was ±0.005, which is exactly 2% of 0.25. The
  // coincidence only came to light when Real(0.25) became exact (#618).
  it should "render fuzzy Angle 𝛑/4 with relative fuzz using asAbsolute" in {
    val a = Angle(Real(0.25, Some(RelativeFuzz(0.02, Gaussian))))
    a.show shouldBe "0.785±2%"
  }

  it should "render fuzzy Angle 𝛑/4 with asRelative" in {
    val a = Angle(Real(1.0 / 4, Some(RelativeFuzz(0.02, Gaussian))))
    a.show shouldBe "0.785±2%"
  }

  it should "show fuzzy Angle pi/4 with asPercentage" in {
    val a = Angle(Real(0.25, Some(RelativeFuzz(0.02, Gaussian))))
    a.show should include("±")
    a.show should include("2%") // Percentage form
  }

  // NOTE a distinct fuzz must survive as a distinct fuzz, not be replaced by one that happens to
  // match. 1% of 0.25 is ±0.0025, which Real(0.25) would never have produced (#530).
  it should "carry a fuzz that the old reconstruction could not have reproduced" in {
    val a = Angle(Real(0.25, Some(RelativeFuzz(0.01, Gaussian))))
    a.show should include("1%")
  }

  behavior of "MaybeFuzzy extension methods for InversePower"

  it should "render exact InversePower with asAbsolute" in {
    val ip = squareRoot(Real(2).fuzzy.asNumber.get) // √2
    // NOTE: "Real(2)", not "Real(2.0)": `Real.toString` now renders its `Rational` value with
    // `renderLossless`, and an exact 2 is whole.
    ip.toString shouldBe "InversePower(2,Real(2))"
    // NOTE was "√2.0*" until #738. The radicand is exact, and this renders it through `show`,
    // so fixing `render` alone would have left the star here -- which is why `show` is gated too.
    ip.render shouldBe "√2"
    ip.asAbsolute shouldBe ip.render
  }

  it should "render fuzzy InversePower with absolute fuzz using asAbsolute" in {
    val ip = squareRoot(Real(2, Some(AbsoluteFuzz(0.001, Gaussian))))
    ip.render shouldBe "√2.0000(10)" // #203: was "√2.000(1)"
    ip.asAbsolute shouldBe "1.41421(35)"
  }

  it should "render fuzzy InversePower with relative fuzz using asAbsolute" in {
    // Test for Issue #204
    val ip = squareRoot(Real(2, Some(RelativeFuzz(0.05, Gaussian))))
    ip.render shouldBe "√2.0±5%"
    ip.asAbsolute shouldBe "1.414(35)"
  }

  it should "render fuzzy InversePower with asRelative" in {
    val ip = squareRoot(Real(2, Some(RelativeFuzz(0.05, Gaussian))))
    ip.render shouldBe "√2.0±5%"
    ip.show shouldBe "√2.0±5%"
  }

  it should "render fuzzy InversePower with asPercentage" in {
    val ip = squareRoot(Real(2, Some(RelativeFuzz(0.05, Gaussian))))
    ip.show shouldBe "√2.0±5%"
  }

  behavior of "MaybeFuzzy extension methods for NaturalExponential"

  it should "render exact NaturalExponential with asAbsolute" in {
    val nl = NaturalExponential(Real(1.0, Some(AbsoluteFuzz(0.01, Gaussian))))
    nl.show shouldBe "e^1.000(10)" // #203: was "e^1.00(1)"
    // This creates a fuzzy input, so output will be fuzzy
    nl.asAbsolute shouldBe "2.718(27)" // is "2.71(1)"
  }

  it should "render fuzzy NaturalExponential with absolute fuzz using asAbsolute" in {
    val nl = NaturalExponential(Real(1.0, Some(AbsoluteFuzz(0.01, Gaussian))))
    nl.show shouldBe "e^1.000(10)" // #203: was "e^1.00(1)"
    nl.asAbsolute shouldBe "2.718(27)" // is "2.71(1)"
  }

  it should "render fuzzy NaturalExponential with relative fuzz using asAbsolute" in {
    val nl = NaturalExponential(Real(1, Some(RelativeFuzz(0.03, Gaussian))))
    println(nl.fuzzy.toString)
    nl.show shouldBe "e^1.0±3%"
    val result = nl.asAbsolute
    result shouldBe "2.718(82)" // NOTE the previous value was incorrect for two reasons
  }

  it should "render fuzzy NaturalExponential with asRelative" in {
    val nl = NaturalExponential(Real(1, Some(RelativeFuzz(0.03, Gaussian))))
    nl.show shouldBe "e^1.0±3%"
  }

  it should "render fuzzy NaturalExponential with asPercentage" in {
    val nl = NaturalExponential(Real(1, Some(RelativeFuzz(0.03, Gaussian))))
    nl.show shouldBe "e^1.0±3%"
  }

  behavior of "MaybeFuzzy extension methods edge cases"

  it should "handle Box shape fuzziness for Real" in {
    val r = Real(50.0, Some(AbsoluteFuzz(2.0, Box)))
    r.show shouldBe "50.0±4%"
    //    r.asAbsolute shouldBe "5.0[2]E+01"
  }

  // NOTE this body was empty but for a commented `r.asPercentage shouldBe "1.0000(1)E+03"`, with
  // no `r` to call it on. Relative fuzz this small renders in parenthetical form rather than as a
  // percentage, which is the point worth checking, and the digits agree with what that comment
  // expected (#677).
  it should "handle very small relative fuzziness" in {
    val r = Real(1000.0, Some(RelativeFuzz(1.0E-7, Gaussian)))
    r.show shouldBe "1000.00000(10)" // #203: was "1000.0000(1)"
  }

  it should "handle very large relative fuzziness" in {
    val r = Real(10.0, Some(RelativeFuzz(0.5, Gaussian)))
    r.show should include("50%")
  }
}