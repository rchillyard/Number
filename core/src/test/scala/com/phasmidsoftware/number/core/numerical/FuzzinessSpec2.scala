package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, DyadicOperationPlus, DyadicOperationTimes, Fuzziness, Gaussian, Rational, RelativeFuzz, Trapezoid, IEEE754, Value}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FuzzinessSpec2 extends AnyFlatSpec with Matchers {

  behavior of "RelativeFuzz"

  it should "create a relative fuzz with correct tolerance" in {
    val fuzz = RelativeFuzz[Double](0.01, Gaussian)
    fuzz.tolerance shouldBe 0.01
    fuzz.shape shouldBe Gaussian
    fuzz.style shouldBe true
  }

  it should "convert to absolute fuzz correctly" in {
    val relativeFuzz = RelativeFuzz[Double](0.01, Gaussian) // 1% relative
    val absoluteFuzz = relativeFuzz.absolute(100.0)

    absoluteFuzz should be(defined)
    absoluteFuzz.get.magnitude shouldBe 1.0 +- 0.001 // 100 * 0.01 = 1
    absoluteFuzz.get.shape shouldBe Gaussian
  }

  it should "handle negative nominal values in conversion to absolute" in {
    val relativeFuzz = RelativeFuzz[Double](0.02, Gaussian)
    val absoluteFuzz = relativeFuzz.absolute(-50.0)

    absoluteFuzz should be(defined)
    absoluteFuzz.get.magnitude shouldBe 1.0 +- 0.001 // |-50 * 0.02| = 1
  }

  it should "handle zero nominal value in conversion to absolute" in {
    val relativeFuzz = RelativeFuzz[Double](0.01, Gaussian)
    val absoluteFuzz = relativeFuzz.absolute(0.0)

    absoluteFuzz should be(defined)
    absoluteFuzz.get.magnitude shouldBe 0.0
  }

  it should "transform correctly for scaling" in {
    val relativeFuzz = RelativeFuzz[Double](0.01, Gaussian)
    // For f(x) = 2x, relativeFuzz function is x*2/(2x) = 1
    val transformed = relativeFuzz.transform[Double, Double](_ => 1.0)(100.0)

    transformed shouldBe a[RelativeFuzz[?]]
    transformed.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.01 +- 0.0001
  }

  it should "transform correctly for squaring" in {
    val relativeFuzz = RelativeFuzz[Double](0.01, Gaussian)
    // For f(x) = x^2, relativeFuzz function is x*2x/x^2 = 2
    val transformed = relativeFuzz.transform[Double, Double](_ => 2.0)(100.0)

    transformed shouldBe a[RelativeFuzz[?]]
    transformed.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.02 +- 0.0001
  }

  it should "convolve with another relative fuzz (independent, Gaussian)" in {
    val fuzz1 = RelativeFuzz[Double](0.01, Gaussian)
    val fuzz2 = RelativeFuzz[Double](0.02, Gaussian)

    val result = fuzz1.*(fuzz2, independent = true, value = 1.0)

    result shouldBe a[RelativeFuzz[?]]
    val tolerance = result.asInstanceOf[RelativeFuzz[Double]].tolerance
    // sqrt(0.01² + 0.02² + 0.01²×0.02²) ≈ 0.0223616
    // NOTE (#714): was 0.02646, which used the product rather than its square as the third term.
    tolerance shouldBe 0.0223616 +- 0.0000001
  }

  it should "convolve with another relative fuzz (non-independent, Gaussian)" in {
    val fuzz1 = RelativeFuzz[Double](0.01, Gaussian)
    val fuzz2 = RelativeFuzz[Double](0.02, Gaussian)

    val result = fuzz1.*(fuzz2, independent = false, value = 1.0)

    result shouldBe a[RelativeFuzz[?]]
    val tolerance = result.asInstanceOf[RelativeFuzz[Double]].tolerance
    // For non-independent: 0.01 + 0.02 = 0.03
    tolerance shouldBe 0.03 +- 0.0001
  }

  it should "convolve with another relative fuzz (Box shape)" in {
    val fuzz1 = RelativeFuzz[Double](0.01, Box)
    val fuzz2 = RelativeFuzz[Double](0.02, Box)

    val result = fuzz1.*(fuzz2, independent = true, value = 1.0)

    result shouldBe a[RelativeFuzz[?]]
    val tolerance = result.asInstanceOf[RelativeFuzz[Double]].tolerance
    // For Box: simple addition
    tolerance shouldBe 0.03 +- 0.0001
  }

  it should "render as percentage correctly" in {
    val fuzz1 = RelativeFuzz[Double](0.01, Gaussian)
    fuzz1.asPercentage shouldBe "1%"

    val fuzz2 = RelativeFuzz[Double](0.5, Gaussian)
    fuzz2.asPercentage shouldBe "50%"

    val fuzz3 = RelativeFuzz[Double](0.0001, Gaussian)
    fuzz3.asPercentage shouldBe "0.01%" // 3 decimal places for 2 sig figs
  }

  it should "normalize shape from Box to Gaussian" in {
    val boxFuzz = RelativeFuzz[Double](0.01, Box)
    val gaussianFuzz = boxFuzz.normalizeShape

    gaussianFuzz.shape shouldBe Gaussian
    gaussianFuzz shouldBe a[RelativeFuzz[?]]
  }

  behavior of "AbsoluteFuzz"

  it should "create an absolute fuzz with correct magnitude" in {
    val fuzz = AbsoluteFuzz[Double](1.0, Gaussian)
    fuzz.magnitude shouldBe 1.0
    fuzz.shape shouldBe Gaussian
    fuzz.style shouldBe false
  }

  it should "convert to relative fuzz correctly" in {
    val absoluteFuzz = AbsoluteFuzz[Double](1.0, Gaussian)
    val relativeFuzz = absoluteFuzz.relative(100.0)

    relativeFuzz should be(defined)
    relativeFuzz.get.tolerance shouldBe 0.01 +- 0.0001 // 1/100 = 0.01
    relativeFuzz.get.shape shouldBe Gaussian
  }

  it should "handle negative nominal values in conversion to relative" in {
    val absoluteFuzz = AbsoluteFuzz[Double](2.0, Gaussian)
    val relativeFuzz = absoluteFuzz.relative(-50.0)

    relativeFuzz should be(defined)
    relativeFuzz.get.tolerance shouldBe 0.04 +- 0.0001 // |2/-50| = 0.04
  }

  it should "return Some with Infinity when converting to relative with zero nominal value" in {
    val absoluteFuzz = AbsoluteFuzz[Double](1.0, Gaussian)
    val relativeFuzz = absoluteFuzz.relative(0.0)

    // Division by zero produces Infinity, not None
    relativeFuzz should be(defined)
    relativeFuzz.get.tolerance.isInfinite shouldBe true
  }

  it should "preserve absolute fuzz when normalization with zero fails" in {
    val absoluteFuzz = AbsoluteFuzz[Double](1.0, Gaussian)

    // When normalizing to relative with zero nominal value
    val normalized = absoluteFuzz.normalize(0.0, relativeStyle = true)

    // Should fall back to original absolute fuzz (our Point 6 fix)
    normalized should be(defined)
    normalized.get shouldBe absoluteFuzz
  }

  it should "transform correctly for constant offset" in {
    val absoluteFuzz = AbsoluteFuzz[Double](1.0, Gaussian)
    // For f(x) = x + c, derivative is 1, so absolute error unchanged
    val transformed = absoluteFuzz.transform[Double, Double](_ => 1.0)(100.0)

    transformed shouldBe a[AbsoluteFuzz[?]]
    transformed.asInstanceOf[AbsoluteFuzz[Double]].magnitude shouldBe 1.0 +- 0.001
  }

  it should "transform correctly for scaling" in {
    val absoluteFuzz = AbsoluteFuzz[Double](1.0, Gaussian)
    // For f(x) = 5x, derivative is 5, so absolute error scales by 5
    val transformed = absoluteFuzz.transform[Double, Double](_ => 5.0)(100.0)

    transformed shouldBe a[AbsoluteFuzz[?]]
    transformed.asInstanceOf[AbsoluteFuzz[Double]].magnitude shouldBe 5.0 +- 0.001
  }

  it should "convolve with another absolute fuzz (Gaussian)" in {
    val fuzz1 = AbsoluteFuzz[Double](1.0, Gaussian)
    val fuzz2 = AbsoluteFuzz[Double](2.0, Gaussian)

    val result = fuzz1.*(fuzz2, independent = true, value = 1.0)

    result shouldBe a[AbsoluteFuzz[?]]
    val magnitude = result.asInstanceOf[AbsoluteFuzz[Double]].magnitude
    // sqrt(1^2 + 2^2) = sqrt(5) ≈ 2.236
    magnitude shouldBe 2.236 +- 0.001
  }

  it should "normalize shape from Box to Gaussian" in {
    val boxFuzz = AbsoluteFuzz[Double](1.0, Box)
    val gaussianFuzz = boxFuzz.normalizeShape

    gaussianFuzz.shape shouldBe Gaussian
    gaussianFuzz shouldBe a[AbsoluteFuzz[?]]
  }

  it should "render with embedded nominal value" in {
    val absoluteFuzz = AbsoluteFuzz[Double](0.5, Gaussian)
    val (embedded, str) = absoluteFuzz.getQualifiedString(100.0)

    embedded shouldBe true
    str shouldBe "100.0(5)" // #1082: one digit states 0.5 exactly; #203 made it "100.00(50)"
  }

  behavior of "Fuzziness.normalize"

  it should "preserve absolute fuzz when requesting absolute normalization" in {
    val absoluteFuzz = AbsoluteFuzz[Double](1.0, Gaussian)
    val normalized = absoluteFuzz.normalize(100.0, relativeStyle = false)

    normalized should be(defined)
    normalized.get shouldBe absoluteFuzz
  }

  it should "convert absolute to relative when requesting relative normalization" in {
    val absoluteFuzz = AbsoluteFuzz[Double](1.0, Gaussian)
    val normalized = absoluteFuzz.normalize(100.0, relativeStyle = true)

    normalized should be(defined)
    normalized.get shouldBe a[RelativeFuzz[?]]
    normalized.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.01 +- 0.0001
  }

  it should "preserve relative fuzz when requesting relative normalization" in {
    val relativeFuzz = RelativeFuzz[Double](0.01, Gaussian)
    val normalized = relativeFuzz.normalize(100.0, relative = true)

    normalized should be(defined)
    normalized.get shouldBe relativeFuzz
  }

  it should "convert relative to absolute when requesting absolute normalization" in {
    val relativeFuzz = RelativeFuzz[Double](0.01, Gaussian)
    val normalized = relativeFuzz.normalize(100.0, relative = false)

    normalized should be(defined)
    normalized.get shouldBe a[AbsoluteFuzz[?]]
    normalized.get.asInstanceOf[AbsoluteFuzz[Double]].magnitude shouldBe 1.0 +- 0.001
  }

  it should "fall back to original when conversion to relative fails (zero nominal)" in {
    val absoluteFuzz = AbsoluteFuzz[Double](1.0, Gaussian)
    val normalized = absoluteFuzz.normalize(0.0, relativeStyle = true)

    // Should fall back to original absolute fuzz
    normalized should be(defined)
    normalized.get shouldBe absoluteFuzz
  }

  it should "fall back to original when conversion to absolute fails" in {
    val relativeFuzz = RelativeFuzz[Double](0.01, Gaussian)
    // Edge case: if absolute conversion somehow fails, should fall back
    val normalized = relativeFuzz.normalize(0.0, relative = false)

    normalized should be(defined)
  }

  behavior of "Fuzziness.combine"

  it should "combine two absolute fuzzes for addition" in {
    val fuzz1 = Some(AbsoluteFuzz[Double](1.0, Gaussian))
    val fuzz2 = Some(AbsoluteFuzz[Double](2.0, Gaussian))

    val result = Fuzziness.combine(100.0, 200.0, relative = false, independent = true)((fuzz1, fuzz2))

    result should be(defined)
    result.get shouldBe a[AbsoluteFuzz[?]]
  }

  it should "combine two relative fuzzes for multiplication" in {
    val fuzz1 = Some(RelativeFuzz[Double](0.01, Gaussian))
    val fuzz2 = Some(RelativeFuzz[Double](0.02, Gaussian))

    val result = Fuzziness.combine(100.0, 200.0, relative = true, independent = true)((fuzz1, fuzz2))

    result should be(defined)
    result.get shouldBe a[RelativeFuzz[?]]
  }

  it should "combine absolute and relative by normalizing both" in {
    val fuzz1 = Some(AbsoluteFuzz[Double](1.0, Gaussian))
    val fuzz2 = Some(RelativeFuzz[Double](0.02, Gaussian))

    val result = Fuzziness.combine(100.0, 200.0, relative = true, independent = true)((fuzz1, fuzz2))

    result should be(defined)
  }

  it should "return first fuzz when second is None" in {
    val fuzz1 = Some(RelativeFuzz[Double](0.01, Gaussian))
    val fuzz2 = None

    val result = Fuzziness.combine(100.0, 200.0, relative = true, independent = true)((fuzz1, fuzz2))

    result should be(defined)
    result.get shouldBe fuzz1.get
  }

  it should "return second fuzz when first is None" in {
    val fuzz1 = None
    val fuzz2 = Some(RelativeFuzz[Double](0.02, Gaussian))

    val result = Fuzziness.combine(100.0, 200.0, relative = true, independent = true)((fuzz1, fuzz2))

    result should be(defined)
    result.get shouldBe fuzz2.get
  }

  it should "return None when both fuzzes are None" in {
    val fuzz1 = None
    val fuzz2 = None

    val result = Fuzziness.combine(100.0, 200.0, relative = true, independent = true)((fuzz1, fuzz2))

    result shouldBe None
  }

  behavior of "Fuzziness.monadicFuzziness"

  it should "correctly propagate error through exp function" in {
    val inputFuzz = Some(RelativeFuzz[Double](0.01, Gaussian))
    val t = 10.0
    val x = math.exp(t) // ≈ 22026

    import com.phasmidsoftware.number.core.inner.MonadicOperationExp
    val result = Fuzziness.monadicFuzziness(MonadicOperationExp, t, x, inputFuzz)

    result should be(defined)
    result.get shouldBe a[RelativeFuzz[?]]
    // For exp, relativeFuzz is x => x, so output error ≈ 10 * 0.01 = 0.1
    // Plus operation fuzz
    val tolerance = result.get.asInstanceOf[RelativeFuzz[Double]].tolerance
    tolerance should be > 0.09 // Should be around 0.1 plus operation error
  }

  it should "correctly use output value x for operation fuzz normalization" in {
    val inputFuzz = Some(RelativeFuzz[Double](0.0, Gaussian)) // No input error
    val t = 10.0
    val x = math.exp(t) // ≈ 22026

    import com.phasmidsoftware.number.core.inner.MonadicOperationExp
    val result = Fuzziness.monadicFuzziness(MonadicOperationExp, t, x, inputFuzz)

    result should be(defined)
    // Should have operation fuzz normalized relative to x, not t
    // This test verifies the fix doesn't throw errors with large x
  }

  it should "handle functions with small output values" in {
    val inputFuzz = Some(RelativeFuzz[Double](0.01, Gaussian))
    val t = -10.0
    val x = math.exp(t) // ≈ 0.000045

    import com.phasmidsoftware.number.core.inner.MonadicOperationExp
    val result = Fuzziness.monadicFuzziness(MonadicOperationExp, t, x, inputFuzz)

    result should be(defined)
    // Should handle small output values correctly
  }

  behavior of "Fuzziness.dyadicFuzziness (#702)"

  it should "state the operation's own rounding where the operands are exact" in {
    // Two exact operands multiplied in double precision: the product is still rounded, and one
    // unit roundoff is what IEEE 754 guarantees that rounding costs.
    val result = Fuzziness.dyadicFuzziness(DyadicOperationTimes, 2.0, 3.0, Value.fromDouble(Some(6.0)), relative = true, independent = true, None)((None, None))
    result shouldBe Some(RelativeFuzz(IEEE754.UnitRoundoff.toDouble, Box))
  }

  it should "state a sum's own rounding in absolute space" in {
    // #680: a sum is performed, and stated, in absolute space, so the relative term is converted
    // against the result: 5 * 2^-53.
    val result = Fuzziness.dyadicFuzziness(DyadicOperationPlus, 2.0, 3.0, Value.fromDouble(Some(5.0)), relative = false, independent = true, None)((None, None))
    result shouldBe Some(AbsoluteFuzz((IEEE754.UnitRoundoff * 5).toDouble, Box))
  }

  it should "leave an exact Int result exact" in {
    // Nothing was rounded: composeDyadic did the arithmetic in Int, and with no operand fuzz the
    // result is never widened to a Double, so there is no rounding to pay for.
    val result = Fuzziness.dyadicFuzziness(DyadicOperationPlus, 1.0, 2.0, Value.fromInt(3), relative = false, independent = true, None)((None, None))
    result shouldBe None
  }

  it should "owe the term where an exact Rational result is widened to a Double" in {
    // Here one operand is fuzzy, so FuzzyNumber.apply will hold the result as a Double, and that
    // conversion is itself a rounding.
    val result = Fuzziness.dyadicFuzziness(DyadicOperationPlus, 1.0, 2.0, Value.fromRational(Rational(3)), relative = false, independent = true, None)((Some(AbsoluteFuzz(1.0E-16, Box)), None))
    result should be(defined)
    result.get shouldBe a[AbsoluteFuzz[?]]
  }

  it should "leave a negligible term out altogether, shape included" in {
    // The operand fuzz is twelve orders of magnitude larger, so the operation's own rounding
    // cannot affect it. It must not be convolved either: convolution normalises the shape to
    // Gaussian on the way, and #680 made the shape part of the rendering contract.
    val operand = Some(RelativeFuzz[Double](0.75, Trapezoid.ofHalfWidths(0.25, 0.5)))
    val result = Fuzziness.dyadicFuzziness(DyadicOperationTimes, 2.0, 3.0, Value.fromDouble(Some(6.0)), relative = true, independent = true, None)((operand, None))
    result shouldBe operand
  }

  behavior of "Fuzziness.createFuzz"

  it should "create fuzz with correct relative precision" in {
    val fuzz0 = Fuzziness.createFuzz(Some(0))
    fuzz0.get shouldBe a[RelativeFuzz[?]]

    val fuzz3 = Fuzziness.createFuzz(Some(3))
    fuzz3.get shouldBe a[RelativeFuzz[?]]
    val tolerance = fuzz3.get.asInstanceOf[RelativeFuzz[Double]].tolerance
    // Should be 8x the base precision (1 << 3 = 8)
    tolerance should be > 0.0
  }

  behavior of "Shape - Gaussian"

  it should "calculate wiggle room correctly" in {
    val wiggle = Gaussian.wiggle(1.0)
    wiggle should be > 0.0
  }

  it should "calculate probability correctly" in {
    val prob = Gaussian.probability(1.0, 1.0)
    prob should be > 0.0
    prob should be < 1.0
  }

  it should "calculate convolution sum correctly" in {
    val result = Gaussian.convolutionSum(1.0, 2.0)
    // sqrt(1^2 + 2^2) = sqrt(5) ≈ 2.236
    result shouldBe 2.236 +- 0.001
  }

  it should "calculate convolution product for independent variables" in {
    val result = Gaussian.convolutionProduct(0.01, 0.02, independent = true)
    // sqrt(0.01² + 0.02² + 0.01²×0.02²) = sqrt(0.00050004) ≈ 0.0223616
    // NOTE (#714): this assertion used to read 0.02646, which is sqrt(0.01² + 0.02² + 0.01×0.02).
    // It pinned the defect: the third term is the SQUARE of the product, not the product.
    result shouldBe 0.0223616 +- 0.0000001
  }

  it should "make the product convolution associative (#714)" in {
    val (x, y, z) = (0.01, 0.02, 0.03)
    val left = Gaussian.convolutionProduct(Gaussian.convolutionProduct(x, y, independent = true), z, independent = true)
    val right = Gaussian.convolutionProduct(x, Gaussian.convolutionProduct(y, z, independent = true), independent = true)
    // 1 + f² = (1 + x²)(1 + y²)(1 + z²), whichever way it is bracketed. The algebra is exact;
    // the 1E-13 allows for the rounding of two sqrts, which costs about 5E-14 relative here.
    left shouldBe right +- 1E-13
    left shouldBe math.sqrt((1 + x * x) * (1 + y * y) * (1 + z * z) - 1) +- 1E-13
  }

  behavior of "Rule 1 combines in quadrature (#706)"

  /** Convolve two Box fuzzes below the double-precision floor, and read back the magnitude. */
  private def rule1(a: Double, b: Double): RelativeFuzz[Double] =
    RelativeFuzz[Double](a, Box).*(RelativeFuzz[Double](b, Box), independent = true, value = 1.0).asInstanceOf[RelativeFuzz[Double]]

  it should "be unchanged for two EQUAL magnitudes, which is the case sqrt(2) was right about" in {
    val r = rule1(1.0E-16, 1.0E-16)
    r.tolerance shouldBe 1.0E-16 * math.sqrt(2) +- 1E-31
    r.shape shouldBe Box
  }

  it should "no longer inflate when the magnitudes are far apart" in {
    // Ratio 4, so Rule 2 does not fire; the smaller is below the floor, so Rule 1 does.
    val r = rule1(4.0E-16, 1.0E-16)
    // quadrature: sqrt(17) x 1E-16. The old rule gave 4E-16 * sqrt(2) = 5.657E-16, 37% wider.
    r.tolerance shouldBe math.sqrt(17.0) * 1.0E-16 +- 1E-31
    r.tolerance should be < 4.0E-16 * math.sqrt(2)
  }

  it should "keep the shape, which is the reason the rule exists" in {
    // A full convolution would promote Box to Trapezoid here, and #680 makes the shape part of
    // the rendering contract.
    rule1(1.0E-16, 1.0E-16).shape shouldBe Box
    rule1(4.0E-16, 1.0E-16).shape shouldBe Box
  }

  it should "accumulate as the square root of n over a chain" in {
    // n applications of a per-step magnitude u, in quadrature, give u * sqrt(n + 1).
    val u = 1.0E-16
    var acc = RelativeFuzz[Double](u, Box)
    for (n <- 1 to 20) {
      acc = acc.*(RelativeFuzz[Double](u, Box), independent = true, value = 1.0).asInstanceOf[RelativeFuzz[Double]]
      withClue(s"after $n applications: ") {
        acc.tolerance shouldBe u * math.sqrt(n + 1.0) +- 1E-30
        acc.shape shouldBe Box
      }
    }
    // The old rule gave u * sqrt(2)^n here, which at n = 20 is 1024u rather than sqrt(21)u.
    acc.tolerance should be < u * 100
  }

  it should "calculate convolution product for non-independent variables" in {
    val result = Gaussian.convolutionProduct(0.01, 0.02, independent = false)
    // 0.01 + 0.02 = 0.03
    result shouldBe 0.03 +- 0.0001
  }

  behavior of "Shape - Box"

  it should "convert to Gaussian relative correctly" in {
    val result = Box.toGaussianRelative(0.01)
    result shouldBe 0.01 / math.sqrt(3) +- 0.0001
  }

  it should "convert to Gaussian absolute correctly" in {
    val result = Box.toGaussianAbsolute(1.0)
    result shouldBe 1.0 / math.sqrt(3) +- 0.001
  }

  it should "calculate wiggle room correctly" in {
    val wiggle = Box.wiggle(1.0)
    // NOTE was 0.5, "half the width", for every confidence (#870). DERIVED: l (1 - oneSigma)
    wiggle shouldBe 0.683 +- 1E-12
  }

  it should "calculate probability correctly" in {
    val prob = Box.probability(1.0, 0.5)
    prob shouldBe 0.5 // Half of the box covered

    val prob2 = Box.probability(1.0, 1.5)
    prob2 shouldBe 1.0 // Outside the box, so certainly within range
  }

  behavior of "Edge cases"

  it should "handle very small fuzziness values" in {
    val fuzz = RelativeFuzz[Double](1e-15, Gaussian)
    fuzz.tolerance shouldBe 1e-15
  }

  it should "handle very large fuzziness values" in {
    val fuzz = RelativeFuzz[Double](10.0, Gaussian) // 1000% error
    fuzz.tolerance shouldBe 10.0
  }

  it should "handle zero fuzziness" in {
    val fuzz = RelativeFuzz[Double](0.0, Gaussian)
    fuzz.tolerance shouldBe 0.0
  }

  it should "handle conversion with very large nominal values" in {
    val relativeFuzz = RelativeFuzz[Double](0.01, Gaussian)
    val absoluteFuzz = relativeFuzz.absolute(1e100)
    absoluteFuzz should be(defined)
  }

  it should "handle conversion with very small nominal values" in {
    val relativeFuzz = RelativeFuzz[Double](0.01, Gaussian)
    val absoluteFuzz = relativeFuzz.absolute(1e-100)
    absoluteFuzz should be(defined)
  }

  behavior of "Fuzziness.sameQuantity (#704)"

  // NOTE this is the counterexample NumberLawSpec's multiplicative identities used to fail on:
  // 5.633122920845831E-17 of 887.6071178026477 is 5.0E-14, so these are one uncertainty written
  // two ways. Case-class equality on the two Fuzziness values says they differ.
  it should "equate a relative and an absolute fuzz stating one uncertainty" in {
    val x = 887.6071178026477
    val relative = RelativeFuzz[Double](5.633122920845831E-17, Box)
    val absolute = AbsoluteFuzz[Double](5.0E-14, Box)
    relative shouldNot be(absolute)
    Fuzziness.sameQuantity(x, relative, absolute) shouldBe true
    Fuzziness.sameQuantity(x, absolute, relative) shouldBe true
  }

  it should "be reflexive, which is the Eq law the rounding protects" in {
    val x = 887.6071178026477
    val relative = RelativeFuzz[Double](5.633122920845831E-17, Box)
    Fuzziness.sameQuantity(x, relative, relative) shouldBe true
  }

  it should "distinguish two genuinely different uncertainties" in {
    val x = 100.0
    Fuzziness.sameQuantity(x, AbsoluteFuzz[Double](1.0E-9, Box), AbsoluteFuzz[Double](2.0E-9, Box)) shouldBe false
    Fuzziness.sameQuantity(x, AbsoluteFuzz[Double](1.0E-9, Box), RelativeFuzz[Double](2.0E-11, Box)) shouldBe false
  }

  // NOTE a Box and a Gaussian of the same magnitude are different claims about where the true
  // value lies, not two notations for one claim, so the shape must match.
  it should "distinguish two shapes of the same magnitude" in {
    val x = 100.0
    Fuzziness.sameQuantity(x, AbsoluteFuzz[Double](1.0E-9, Box), AbsoluteFuzz[Double](1.0E-9, Gaussian)) shouldBe false
  }

  // NOTE the canonical rounding exists to absorb exactly this: converting between relative and
  // absolute space divides and then multiplies by the value, which is not an identity in floating
  // point. One ULP of difference must not make two equal uncertainties unequal.
  it should "absorb a one-ULP difference between two routes to one magnitude" in {
    val x = 100.0
    val m = 5.0E-14
    val nudged = math.nextUp(math.nextUp(m))
    nudged shouldNot be(m)
    Fuzziness.sameQuantity(x, AbsoluteFuzz[Double](m, Box), AbsoluteFuzz[Double](nudged, Box)) shouldBe true
  }

  // NOTE this is the case that separates a canonical rounding from a tolerance, and it is why
  // the rounding was chosen. These two magnitudes are 6E-6 apart relatively, so a tolerance of
  // 1E-5 would call them equal -- and would then call 1.000006m equal to 1.000012m while calling
  // m and 1.000012m different, which is not transitive and so not a lawful Eq. Rounding is a
  // function, so whatever it calls equal stays an equivalence relation.
  it should "not equate magnitudes a tolerance would, which is what keeps it transitive" in {
    val x = 100.0
    val m = 5.0E-14
    Fuzziness.sameQuantity(x, AbsoluteFuzz[Double](m, Box), AbsoluteFuzz[Double](m * 1.000006, Box)) shouldBe false
    Fuzziness.sameQuantity(x, AbsoluteFuzz[Double](m * 1.000006, Box), AbsoluteFuzz[Double](m * 1.000012, Box)) shouldBe false
  }

  // NOTE six significant digits, so a difference in the fourth is still a difference. The two
  // residual additive-associativity counterexamples in NumberLawSpec differ in the fourth, and
  // this test is here to say that the rounding is not what makes them unequal.
  it should "not equate magnitudes differing in the fourth significant digit" in {
    val x = -179.91377557513345
    val f1 = AbsoluteFuzz[Double](4.0926763859362254E-14, Gaussian)
    val f2 = AbsoluteFuzz[Double](4.08248290463863E-14, Gaussian)
    Fuzziness.sameQuantity(x, f1, f2) shouldBe false
  }


  // #712: a Trapezoid records only the ratio of its two constituent half-widths, so it has no
  // scale of its own to be left behind when the magnitude it accompanies is scaled. Before, it
  // carried `a` and `b` as absolute lengths, and four separate sites scaled a magnitude while
  // none scaled the shape -- so after any conversion between relative and absolute space the
  // object contradicted itself: its stated magnitude was no longer the support `a + b`.
  behavior of "Trapezoid is scale-free (#712)"

  it should "recover its half-widths at the support it was built from" in {
    val t = Trapezoid.ofHalfWidths(2.131650750341064E-5, 4.050222762251924E-5)
    val (a, b) = t.halfWidths(2.131650750341064E-5 + 4.050222762251924E-5)
    a shouldBe 2.131650750341064E-5 +- 1E-20
    b shouldBe 4.050222762251924E-5 +- 1E-20
  }

  it should "be unchanged by a conversion between relative and absolute space" in {
    val x = 2.8956432
    val f = RelativeFuzz[Double](6.181873512592988E-5,
      Trapezoid.ofHalfWidths(2.131650750341064E-5, 4.050222762251924E-5))
    val g = f.normalize(x, relative = false).get
    // the shape is carried across unchanged BECAUSE it holds no scale
    g.shape shouldBe f.shape
    // and the magnitude it now accompanies really is the support of that shape
    val m = g.asInstanceOf[AbsoluteFuzz[Double]].magnitude
    m shouldBe 6.181873512592988E-5 * x +- 1E-18
    val (a, b) = g.shape.asInstanceOf[Trapezoid].halfWidths(m)
    a + b shouldBe m +- 1E-18
  }

  // NOTE this is the assertion that fails on the unfixed code, and by a factor of the value:
  // `normalizeShape` used to read the Trapezoid's own `sigma` and ignore the magnitude, so the
  // two orders disagreed by x = 2.8956432.
  it should "give the same sigma whichever order the style and the shape are normalized in" in {
    val x = 2.8956432
    val f = RelativeFuzz[Double](6.181873512592988E-5,
      Trapezoid.ofHalfWidths(2.131650750341064E-5, 4.050222762251924E-5))
    val shapeThenStyle = f.normalizeShape.normalize(x, relative = false).get
    val styleThenShape = f.normalize(x, relative = false).get.normalizeShape
    val m1 = shapeThenStyle.asInstanceOf[AbsoluteFuzz[Double]].magnitude
    val m2 = styleThenShape.asInstanceOf[AbsoluteFuzz[Double]].magnitude
    m2 shouldBe m1 +- 1E-18
    m1 shouldBe 7.651704390744151E-5 +- 1E-18
  }

  // NOTE the live consequence, and the one the issue was filed on: a sum FOLLOWING a product.
  // A product is stated in relative space (#680) and gives a Trapezoid; every addition converts
  // its operands to absolute space, which is where the half-widths used to be left behind, so the
  // sum understated its own uncertainty. Measured before the fix: 3.91357634162979E-5.
  it should "state the uncertainty of a sum that follows a product" in {
    val p = RelativeFuzz[Double](6.181873512592988E-5,
      Trapezoid.ofHalfWidths(2.131650750341064E-5, 4.050222762251924E-5))
    val x = 2.8956432
    val sigmaOfProduct = p.normalize(x, relative = false).get.normalizeShape
      .asInstanceOf[AbsoluteFuzz[Double]].magnitude
    val sigmaOfAddend = Box.toGaussianAbsolute(5.0E-5)
    val expected = math.sqrt(sigmaOfProduct * sigmaOfProduct + sigmaOfAddend * sigmaOfAddend)
    expected shouldBe 8.178136304603065E-5 +- 1E-18
  }

  behavior of "Rule 2 for two Boxes uses the linear threshold (#971)"

  private def boxTimesBox(a: Double, b: Double): RelativeFuzz[Double] =
    RelativeFuzz[Double](a, Box).*(RelativeFuzz[Double](b, Box), independent = true, value = 1.0).asInstanceOf[RelativeFuzz[Double]]

  it should "add the half-widths at a ratio of 150, above ten but under 200" in {
    val result = boxTimesBox(0.015, 1.0E-4)
    // DERIVED: half-widths add, 0.015 + 0.0001 = 0.0151; the flat top is their difference, 0.0149/0.015.
    result.tolerance shouldBe 0.0151 +- 1E-17
    result.shape shouldBe Trapezoid.ofHalfWidths(1.0E-4, 0.015)
  }

  it should "drop the smaller Box at a ratio of 250, and keep the larger as it was" in {
    // DERIVED: 0.025 / 1E-4 = 250 > 200, so the 1E-4 is dropped: it would widen the sum by 0.4%.
    boxTimesBox(0.025, 1.0E-4) shouldBe RelativeFuzz[Double](0.025, Box)
  }

  it should "still use a ratio of ten for a pair that combines in quadrature" in {
    val result = RelativeFuzz[Double](0.015, Gaussian).*(RelativeFuzz[Double](1.0E-3, Gaussian), independent = true, value = 1.0)
    // DERIVED: 0.015 / 0.001 = 15 > 10, so the smaller σ is dropped and the larger kept as it was.
    result shouldBe RelativeFuzz[Double](0.015, Gaussian)
  }
}
