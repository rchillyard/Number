/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import algebra.ring.Ring
import com.phasmidsoftware.number.algebra.eager.Real.realIsRing
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, RelativeFuzz}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{Assertion, Inside}

class RealPowerSpec extends AnyFlatSpec with Matchers with Inside {

  // ─── helpers ────────────────────────────────────────────────────────────────

  /** Tolerance for fuzzy-double comparisons in tests that examine raw Double values. */
  private val eps = 1e-10

  private val rr: Ring[Real] = summon[Ring[Real]]

  private def rational(n: Int, d: Int): RationalNumber = RationalNumber(Rational(n, d))

  private def rational(n: Int): RationalNumber = RationalNumber(Rational(n))

  // Checks that two Doubles are close enough given the tolerance.
  private def closeTo(a: Double, b: Double, tol: Double = eps): Assertion =
    (math.abs(a - b) < tol) shouldBe true

  // ─── pow – exact Real ────────────────────────────────────────

  behavior of "Real.pow with exact Real"

  it should "return 1 when exponent is 0" in {
    val x = Real(4, None)
    x.pow(rational(0)).flatMap(_.maybeDouble) shouldBe Some(1.0)
  }

  it should "return itself when exponent is 1" in {
    val x = Real(7, None)
    x.pow(rational(1)).flatMap(_.maybeDouble) shouldBe Some(7.0)
  }

  it should "compute integer square correctly" in {
    val x = Real(3, None)
    x.pow(rational(2)).flatMap(_.maybeDouble) shouldBe Some(9.0)
  }

  it should "compute integer cube correctly" in {
    val x = Real(2, None)
    x.pow(rational(3)).flatMap(_.maybeDouble) shouldBe Some(8.0)
  }

  it should "compute square root (1/2) correctly" in {
    val x = Real(9, None)
    val root = x.pow(rational(1, 2))
    root.isDefined shouldBe true
    closeTo(root.get.value.toDouble, 3.0)
  }

  it should "compute cube root (1/3) correctly" in {
    val x = Real(27, None)
    val root = x.pow(rational(1, 3))
    root.isDefined shouldBe true
    closeTo(root.get.value.toDouble, 3.0)
  }

  it should "compute 2^(3/2) = 2√2 correctly" in {
    val x = Real(2, None)
    val result = x.pow(rational(3, 2))
    result.isDefined shouldBe true
    closeTo(result.get.value.toDouble, math.pow(2, 1.5))
  }

  it should "compute 4^(−1/2) = 0.5 correctly" in {
    val x = Real(4, None)
    val result = x.pow(rational(-1, 2))
    result.isDefined shouldBe true
    closeTo(result.get.value.toDouble, 0.5)
  }

  it should "compute negative integer exponent correctly" in {
    val x = Real(2, None)
    val result = x.pow(rational(-3))
    result.isDefined shouldBe true
    closeTo(result.get.value.toDouble, 0.125)
  }

  it should "return 0 when base is 0 and exponent is positive" in {
    val x = Real(0, None)
    val result = x.pow(rational(5))
    result.isDefined shouldBe true
    result.get.value.toDouble shouldBe 0.0
  }

  it should "return 1 when base is 1 for any rational exponent" in {
    val x = Real(1, None)
    for (r <- Seq(rational(0), rational(1), rational(2), rational(-1), rational(1, 2))) {
      x.pow(r).flatMap(_.maybeDouble) shouldBe Some(1.0)
    }
  }

  it should "return Some (never None) for positive base" in {
    val x = Real(5, None)
    x.pow(rational(2)) shouldBe defined
    x.pow(rational(1, 3)) shouldBe defined
    x.pow(rational(-1)) shouldBe defined
  }

  // ─── pow – fuzz propagation ──────────────────────────────────

  behavior of "Real.pow fuzz propagation"

  it should "carry fuzz through squaring" in {
    // fuzz scales by |n| * x^(n-1) relatively
    val fuzzVal = 0.01
    val x = Real(4.0, Some(AbsoluteFuzz(fuzzVal, Box)))
    val result = x.pow(rational(2))
    result.isDefined shouldBe true
    // Result should be fuzzy (fuzz present)
    result.get.fuzz shouldBe defined
  }

  it should "carry fuzz through square root" in {
    val x = Real(9.0, Some(AbsoluteFuzz(0.1, Box)))
    val result = x.pow(rational(1, 2))
    result.isDefined shouldBe true
    result.get.fuzz shouldBe defined
    closeTo(result.get.value.toDouble, 3.0, 1e-9)
  }

  it should "produce an exact result when base is exact" in {
    val x = Real(4, None)
    val result = x.pow(rational(2))
    // exact base, exact exponent -> result should be exact (fuzz.isEmpty)
    result.get.fuzz shouldBe empty
  }

  // The relative fuzz of a Real, for checking the power rule.
  private def relativeFuzz(x: Real): Double = x.fuzz.flatMap(_.normalize(x.value.toDouble, relative = true)) match {
    case Some(RelativeFuzz(tolerance, _)) => tolerance
    case other => fail(s"expected a relative fuzz but got $other")
  }

  // NOTE power and pow used to get all of these wrong, in different ways (#842).
  // DERIVED: by the power rule the relative fuzz of x^k is |k| times the relative fuzz of x.
  it should "scale the relative fuzz by |k| for an absolute fuzz (#842)" in {
    val four = Real("4.00(4)") // 1%
    closeTo(relativeFuzz(four.pow(rational(1, 2)).get), 0.005) // power gave 1%, pow gave 1%
    closeTo(relativeFuzz(four.pow(rational(2)).get), 0.02) // power gave 0.5%, pow gave 0.5%
    val hundred = Real("100.0(5)") // 0.5%
    closeTo(relativeFuzz(hundred.pow(rational(-1)).get), 0.005) // power gave -0.5 absolute, pow gave 5000%
    val small = Real("0.0100(1)") // 1%
    closeTo(relativeFuzz(small.pow(rational(2)).get), 0.02) // pow gave 200%
  }

  it should "give a non-negative fuzz for a negative exponent (#842)" in {
    val x = Real(4.0, Some(AbsoluteFuzz(0.04, Box)))
    relativeFuzz(x.pow(rational(-1)).get) should be > 0.0
  }

  it should "not call an irrational power of an exact base exact (#842)" in {
    val root2 = Real(2, None).pow(rational(1, 2)).get
    root2.isExact shouldBe false
    closeTo(root2.value.toDouble, math.sqrt(2))
  }

  it should "keep an exact result exact where there is one (#842)" in {
    Real(4, None).pow(rational(1, 2)) shouldBe Some(Real(2, None))
    Real(8, None).pow(rational(-1, 3)) shouldBe Some(Real(Rational.half, None)())
  }

  it should "give exactly 1 for a fuzzy base to the power 0 (#842)" in {
    Real("4.00(4)").pow(rational(0)) shouldBe Some(Real.one)
  }

  @annotation.nowarn("cat=deprecation")
  private def deprecatedPower(x: Real, r: Rational): Option[Real] = x.power(r)

  it should "give the same result from the deprecated power (#567)" in {
    val x = Real("4.00(4)")
    deprecatedPower(x, Rational.half) shouldBe x.pow(RationalNumber.half)
    deprecatedPower(Real(-4, None), Rational.half) shouldBe None
  }

  // ─── pow, infix ───────────────────────────────────────────────────────

  behavior of "Real.pow(ExactNumber)"

  // ExactNumber is typically WholeNumber; adjust if your project exposes a different factory.
  // We use WholeNumber(n) as the canonical ExactNumber here.

  it should "compute x^2 via pow" in {
    val x = Real(5, None)
    val r: Option[Real] = x pow rational(2)
    r.isDefined shouldBe true
    closeTo(r.get.value.toDouble, 25.0)
  }

  it should "compute x^0 = 1 via pow" in {
    val x = Real(99, None)
    val r = x pow rational(0)
    r.isDefined shouldBe true
    closeTo(r.get.asDouble, 1.0)
  }

  it should "compute x^1 = x via pow" in {
    val x = Real(42, None)
    val r = x pow rational(1)
    r.isDefined shouldBe true
    closeTo(r.get.asDouble, 42.0)
  }

  it should "compute x^(−1) = 1/x via pow" in {
    val x = Real(4, None)
    val r = x pow rational(-1)
    r.isDefined shouldBe true
    closeTo(r.get.asDouble, 0.25)
  }

  it should "propagate fuzz through pow" in {
    val x = Real(3.0, Some(AbsoluteFuzz(0.05, Box)))
    val r = x pow rational(3)
    r.isDefined shouldBe true
    r.get.fuzz shouldBe defined
    closeTo(r.get.asDouble, 27.0, 1e-9)
  }
  // ─── pow on negative Real ──────────────────────────────────────────────────

  behavior of "Real.pow with negative base"

  it should "compute (-2)^2 = 4 correctly" in {
    val x = Real(-2, None)
    val result = x.pow(rational(2))
    result.isDefined shouldBe true
    closeTo(result.get.value.toDouble, 4.0)
  }

  it should "compute (-2)^3 = -8 correctly" in {
    val x = Real(-2, None)
    val result = x.pow(rational(3))
    result.isDefined shouldBe true
    closeTo(result.get.value.toDouble, -8.0)
  }

  it should "return None for negative base with fractional exponent (1/2)" in {
    // math.pow(-4, 0.5) = NaN — real square root of negative number is undefined
    val x = Real(-4, None)
    val result: Option[Real] = x.pow(rational(1, 2))
    result.isEmpty shouldBe true
  }

  it should "return None for negative base with non-integer rational exponent (2/3)" in {
    // math.pow delegates to IEEE 754 — NaN for non-integer exponents on negative base
    val x = Real(-8, None)
    val result: Option[Real] = x.pow(rational(2, 3))
    result.isEmpty shouldBe true
  }

  // ─── Ring operations not well covered ───────────────────────────────────────

  behavior of "Ring[Real] – additional coverage"

  it should "multiply fuzzy numbers and combine fuzz" in {
    val x = Real(2.0, Some(AbsoluteFuzz(0.02, Box)))
    val y = Real(3.0, Some(AbsoluteFuzz(0.03, Box)))
    val z = rr.times(x, y)
    closeTo(z.value.toDouble, 6.0)
    z.fuzz shouldBe defined
  }

  it should "add fuzzy numbers and combine fuzz" in {
    val x = Real(1.0, Some(AbsoluteFuzz(0.1, Box)))
    val y = Real(2.0, Some(AbsoluteFuzz(0.2, Box)))
    val z = rr.plus(x, y)
    closeTo(z.value.toDouble, 3.0)
    z.fuzz shouldBe defined
  }

  it should "fromInt produces exact Real" in {
    val r = rr.fromInt(7)
    r.value.toDouble shouldBe 7.0
    r.fuzz shouldBe empty
  }

  it should "inverse of 4 gives 0.25" in {
    val x = Real(4, None)
    val i = realIsRing.inverse(x)
    i.isDefined shouldBe true
    closeTo(i.get.value.toDouble, 0.25)
  }

  it should "inverse of 0 returns None" in {
    realIsRing.inverse(Real(0, None)) shouldBe None
  }

  it should "div by exact 3 propagates correctly" in {
    val x = Real(9, None)
    val y = Real(3, None)
    val z = realIsRing.div(x, y)
    closeTo(z.value.toDouble, 3.0)
  }

  it should "div by zero returns Infinity" in {
    val x = Real(1, None)
    val y = Real(0, None)
    val z = realIsRing.div(x, y)
    z.value.toDouble shouldBe Double.PositiveInfinity
  }

  // ─── Unary minus and subtraction ────────────────────────────────────────────

  behavior of "Real unary minus / subtraction"

  it should "negate preserves magnitude" in {
    val x = Real(3.14, None)
    val n = -x
    closeTo(n.value.toDouble, -3.14)
    n.fuzz shouldBe empty
  }

  it should "negate of negation is identity" in {
    val x = Real(2, None)
    (-(-x)).value shouldBe x.value
  }

  it should "subtract gives correct result" in {
    val x = Real(10, None)
    val y = Real(4, None)
    import com.phasmidsoftware.number.algebra.eager.Real.realIsRing
    val z = x - y
    closeTo(z.value.toDouble, 6.0)
  }

  // ─── isUnity / isZero / isExact ─────────────────────────────────────────────

  behavior of "Real predicates"

  it should "report isUnity correctly" in {
    Real(1, None).isUnity shouldBe true
    Real(2, None).isUnity shouldBe false
    // NOTE a fuzzy 1.0 is not unity, because it is not exact. The fuzz has to be stated: a bare
    // Real(1.0) is exact, its scale being 0 (#618).
    Real(1.0, 0.05).isUnity shouldBe false
  }

  it should "report isZero correctly" in {
    Real(0, None).isZero shouldBe true
    Real(1, None).isZero shouldBe false
  }

  it should "report isExact correctly" in {
    Real(5, None).isExact shouldBe true
    Real(5.0).isExact shouldBe true // scale 0, so exact (#618)
    Real(5.0, 0.05).isExact shouldBe false
  }

  // ─── Ordering ────────────────────────────────────────────────────────────────

  behavior of "Ring[Real] ordering"

  it should "compare correctly with fuzzy numbers straddling boundary" in {
    // Both fuzzy, overlapping: compare should return 0 (indistinguishable)
    val x = Real(1.0, Some(AbsoluteFuzz(0.5, Box)))
    val y = Real(1.1, Some(AbsoluteFuzz(0.5, Box)))
    realIsRing.compare(x, y) shouldBe 0
  }

  it should "compare correctly with well-separated fuzzy numbers" in {
    val x = Real(1.0, Some(AbsoluteFuzz(0.01, Box)))
    val y = Real(2.0, Some(AbsoluteFuzz(0.01, Box)))
    realIsRing.compare(x, y) should be < 0
    realIsRing.compare(y, x) should be > 0
  }

  // ─── convert ─────────────────────────────────────────────────────────────────

  behavior of "Real.convert"

  it should "convert Real to Real (identity)" in {
    val x = Real(3, None)
    x.convert(Real.zero) shouldBe Some(x)
  }

  it should "convert Real to RationalNumber when exact integer" in {
    val x = Real(4, None)
    x.convert(RationalNumber(Rational(0))) shouldBe defined
  }

  it should "return None when converting to incompatible type" in {
    val x = Real(3, None)
    x.convert(Angle.zero) shouldBe None
  }

  // ─── maybeDouble ─────────────────────────────────────────────────────────────

  behavior of "Real.maybeDouble"

  it should "return Some(v) for an exact Real" in {
    Real(7, None).maybeDouble shouldBe Some(7.0)
  }

  it should "return None for a fuzzy Real" in {
    Real(7.0, 0.5).maybeDouble shouldBe None
  }

  // ─── scaleByPi ───────────────────────────────────────────────────────────────

  behavior of "Real.scaleByPi"

  it should "scale 2 by pi" in {
    val x = Real(2, None)
    closeTo(x.scaleByPi.value.toDouble, 2 * math.Pi, 1e-9)
  }

  it should "scale 0 by pi to give 0" in {
    val x = Real(0, None)
    x.scaleByPi.value.toDouble shouldBe 0.0
  }

  // ─── signum ──────────────────────────────────────────────────────────────────

  behavior of "Real.signum"

  it should "return 1 for positive" in {
    Real(5, None).signum shouldBe 1
  }
  it should "return -1 for negative" in {
    Real(-3, None).signum shouldBe -1
  }
  it should "return 0 for zero" in {
    Real(0, None).signum shouldBe 0
  }

  // ─── round-trip pow identity ───────────────────────────────────────────────

  behavior of "Real.pow round-trip"

  it should "satisfy x^(1/n)^n ≈ x for n=2" in {
    val x = Real(16, None)
    val root = x.pow(rational(1, 2)).get
    val back = root.pow(rational(2)).get
    closeTo(back.value.toDouble, 16.0, 1e-9)
  }

  it should "satisfy x^(1/n)^n ≈ x for n=3" in {
    val x = Real(27, None)
    val root = x.pow(rational(1, 3)).get
    val back = root.pow(rational(3)).get
    closeTo(back.value.toDouble, 27.0, 1e-9)
  }

  it should "satisfy x^n * x^m = x^(n+m) for whole exponents" in {
    val x = Real(2, None)
    val p2 = x.pow(rational(2)).get
    val p3 = x.pow(rational(3)).get
    val p5 = x.pow(rational(5)).get
    closeTo(rr.times(p2.asInstanceOf[Real], p3.asInstanceOf[Real]).value.toDouble, p5.value.toDouble, 1e-9)
  }
}