/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.numerical.FuzzyNumber
import com.phasmidsoftware.number.core.inner.AbsoluteFuzz
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.Success

class OperationsSpec extends AnyFlatSpec with should.Matchers {

  behavior of "MonadicOperationModulate (numbers)"
  it should "work" in {
    val z = MonadicOperationModulate(-1, 1, inclusive = true, false)
    val (fInt, fRational, fDouble) = z.functions
    fInt(3) shouldBe Success(-1)
    fRational(Rational(3)) shouldBe Success(Rational.negOne)
    fDouble(3) shouldBe Success(-1.0)
  }
  it should "work with inclusive true" in {
    val z = MonadicOperationModulate(-1, 1, inclusive = true, false)
    val (fInt, _, _) = z.functions
    fInt(-1) shouldBe Success(-1)
  }
  it should "work with inclusive false" in {
    val z = MonadicOperationModulate(-1, 1, inclusive = false, false)
    val (fInt, _, _) = z.functions
    fInt(-1) shouldBe Success(-1)
  }

  behavior of "MonadicOperationModulate (angles)"
  it should "work" in {
    val z = MonadicOperationModulate(-1, 1, inclusive = true, true)
    val (fInt, fRational, fDouble) = z.functions
    fInt(3) shouldBe Success(1)
    fRational(Rational(3)) shouldBe Success(Rational.one)
    fDouble(3) shouldBe Success(1.0)
  }
  it should "work with inclusive true" in {
    val z = MonadicOperationModulate(-1, 1, inclusive = true, true)
    val (fInt, _, _) = z.functions
    fInt(-1) shouldBe Success(-1)
  }
  it should "work with inclusive false" in {
    val z = MonadicOperationModulate(-1, 1, inclusive = false, true)
    val (fInt, _, _) = z.functions
    fInt(-1) shouldBe Success(1)
  }

  behavior of "MonadicOperationNegate"
  it should "work for Int" in {
    val (fInt, _, _) = MonadicOperationNegate.functions
    fInt(3) shouldBe Success(-3)
    fInt(0) shouldBe Success(0)
    fInt(-3) shouldBe Success(3)
  }
  it should "work for Rational" in {
    val (_, fRational, _) = MonadicOperationNegate.functions
    fRational(Rational(3, 2)) shouldBe Success(Rational(-3, 2))
    fRational(Rational.zero) shouldBe Success(Rational.zero)
  }
  it should "work for Double" in {
    val (_, _, fDouble) = MonadicOperationNegate.functions
    fDouble(3.0) shouldBe Success(-3.0)
    fDouble(-3.0) shouldBe Success(3.0)
  }
  it should "have relativeFuzz of 1" in {
    MonadicOperationNegate.relativeFuzz(0.01) shouldBe 1.0
    MonadicOperationNegate.relativeFuzz(0.5) shouldBe 1.0
  }
  it should "have no precision loss" in {
    MonadicOperationNegate.fuzz shouldBe None
  }

  behavior of "MonadicOperationInvert"
  it should "work for Int" in {
    val (fInt, _, _) = MonadicOperationInvert.functions
    fInt(1) shouldBe Success(1)
    fInt(2).isFailure shouldBe true
  }
  it should "work for Rational" in {
    val (_, fRational, _) = MonadicOperationInvert.functions
    fRational(Rational(2, 3)) shouldBe Success(Rational(3, 2))
    fRational(Rational(4)) shouldBe Success(Rational(1, 4))
  }
  it should "work for Double" in {
    val (_, _, fDouble) = MonadicOperationInvert.functions
    fDouble(2.0) shouldBe Success(0.5)
    fDouble(4.0) shouldBe Success(0.25)
  }
  it should "have relativeFuzz of -1" in {
    MonadicOperationInvert.relativeFuzz(0.01) shouldBe -1.0
    MonadicOperationInvert.relativeFuzz(2.0) shouldBe -1.0
  }
  it should "have precision loss of 0" in {
    MonadicOperationInvert.fuzz shouldBe Some(0)
  }

  behavior of "MonadicOperationExp"
  it should "work for Int" in {
    val (fInt, _, _) = MonadicOperationExp.functions
    fInt(0) shouldBe Success(1)
    fInt(1).isFailure shouldBe true
  }
  it should "work for Double" in {
    val (_, _, fDouble) = MonadicOperationExp.functions
    fDouble(0.0) shouldBe Success(1.0)
    fDouble(1.0).get shouldBe math.E +- 1E-10
    fDouble(-1.0).get shouldBe 1.0 / math.E +- 1E-10
  }
  it should "have relativeFuzz equal to input" in {
    MonadicOperationExp.relativeFuzz(2.0) shouldBe 2.0
    MonadicOperationExp.relativeFuzz(0.5) shouldBe 0.5
  }
  it should "have precision loss of 1" in {
    MonadicOperationExp.fuzz shouldBe Some(1) // #906: Math.exp is within one ULP
  }

  behavior of "MonadicOperationLn"
  it should "work for Int" in {
    val (fInt, _, _) = MonadicOperationLn.functions
    fInt(1) shouldBe Success(0)
    fInt(2).isFailure shouldBe true
  }
  it should "work for Double" in {
    val (_, _, fDouble) = MonadicOperationLn.functions
    fDouble(1.0) shouldBe Success(0.0)
    fDouble(math.E).get shouldBe 1.0 +- 1E-10
  }
  it should "have correct relativeFuzz" in {
    // relativeFuzz = 1/ln(x)
    MonadicOperationLn.relativeFuzz(math.E) shouldBe 1.0 +- 1E-10
    MonadicOperationLn.relativeFuzz(math.E * math.E) shouldBe 0.5 +- 1E-10
  }
  it should "have precision loss of 1" in {
    MonadicOperationLn.fuzz shouldBe Some(1) // #906: Math.log is within one ULP
  }

  behavior of "MonadicOperationSin"
  it should "work for Int" in {
    val (fInt, _, _) = MonadicOperationSin.functions
    fInt(0) shouldBe Success(0)
    fInt(1) shouldBe Success(0) // sin(n*pi) = 0 for integer n
  }
  it should "work for exact Rational values" in {
    val (_, fRational, _) = MonadicOperationSin.functions
    fRational(Rational(1, 2)) shouldBe Success(Rational.one) // sin(pi/2) = 1
    fRational(Rational(3, 2)) shouldBe Success(Rational.negOne) // sin(3pi/2) = -1
    fRational(Rational(1, 6)) shouldBe Success(Rational.half) // sin(pi/6) = 1/2
  }
  it should "work for Double" in {
    val (_, _, fDouble) = MonadicOperationSin.functions
    fDouble(0.0).get shouldBe 0.0 +- 1E-10
    fDouble(0.5).get shouldBe 1.0 +- 1E-10 // sin(pi/2) = 1
    fDouble(1.0 / 6).get shouldBe 0.5 +- 1E-10 // sin(pi/6) = 0.5
  }
  it should "have precision loss of 3" in {
    MonadicOperationSin.fuzz shouldBe Some(3)
  }

  behavior of "relativeCurvature (#896)"
  it should "be t² f''(t) / f(t) for each operation" in {
    // DERIVED: sin(pi t) at t = 1/2 has f'' = -pi² f, so t² f''/f = -(pi/2)²
    MonadicOperationSin.relativeCurvature(0.5) shouldBe -math.pow(math.Pi / 2, 2) +- 1E-15
    // DERIVED: 1/t has t² (2/t³) / (1/t) = 2; sqrt has -¼; exp has t²
    MonadicOperationInvert.relativeCurvature(3.0) shouldBe 2.0
    MonadicOperationSqrt.relativeCurvature(3.0) shouldBe -0.25
    // DERIVED: t^(1/n) has (1/n)(1/n - 1): -¼ for n = 2, -2/9 for n = 3 (#917)
    MonadicOperationRoot(2).relativeCurvature(3.0) shouldBe -0.25
    MonadicOperationRoot(3).relativeCurvature(3.0) shouldBe -2.0 / 9 +- 1E-15
    MonadicOperationExp.relativeCurvature(3.0) shouldBe 9.0
    // DERIVED: cosh'' = cosh, so t² at t = 2
    MonadicOperationCosh.relativeCurvature(2.0) shouldBe 4.0 +- 1E-15
  }
  it should "estimate the curvature of a function given no second derivative" in {
    // NOTE the central difference of cosh' = sinh agrees with the given cosh'' to well within a fuzz's needs.
    MonadicOperationFunc(Math.cosh, Math.sinh).relativeCurvature(2.0) shouldBe 4.0 +- 1E-8
    MonadicOperationFunc(Math.sin, Math.cos).relativeCurvature(1.0) shouldBe -1.0 +- 1E-8
  }

  behavior of "converting a root to a number (#260, #917)"

  // The absolute fuzz of a fuzzy number, at one sigma.
  private def absoluteFuzz(x: FuzzyNumber): Option[Double] =
    for (t <- x.toNominalDouble; f <- x.fuzz) yield f match {
      case AbsoluteFuzz(m, _) => m
      case RelativeFuzz(r, _) => r * math.abs(t)
    }

  it should "propagate a square root's fuzz through MonadicOperationSqrt (#260)" in {
    // DERIVED: d√x = dx / (2√x), so √(2 ± 0.1) has fuzz 0.1 / (2√2) = 0.035355. This is why
    // MonadicOperationSqrt stays: a power of ½ would copy the 0.1 unchanged.
    val x = FuzzyNumber(2, SquareRoot, Some(AbsoluteFuzz(0.1, Gaussian))).scale(PureNumber)
    x.toNominalDouble.get shouldBe math.sqrt(2) +- 1E-15
    absoluteFuzz(x).get shouldBe 0.1 / (2 * math.sqrt(2)) +- 1E-4
  }

  it should "propagate a cube root's fuzz (#917)" in {
    // DERIVED: d(x^⅓) = ⅓ x^-⅔ dx, so ∛(2 ± 0.1) has fuzz 0.1 / (3 · 2^⅔) = 0.020999.
    val x = FuzzyNumber(2, CubeRoot, Some(AbsoluteFuzz(0.1, Gaussian))).scale(PureNumber)
    x.toNominalDouble.get shouldBe math.cbrt(2) +- 1E-15
    absoluteFuzz(x).get shouldBe 0.1 / (3 * math.pow(2, 2.0 / 3)) +- 1E-4
    // DERIVED: ∛(8 ± 0.1) has fuzz 0.1 / (3 · 4) = 0.008333.
    val y = FuzzyNumber(8, CubeRoot, Some(AbsoluteFuzz(0.1, Gaussian))).scale(PureNumber)
    absoluteFuzz(y).get shouldBe 0.1 / 12 +- 1E-4
  }

  it should "propagate a fourth root's fuzz (#917)" in {
    // DERIVED: d(x^¼) = ¼ x^-¾ dx, so ⁴√(16 ± 0.1) = 2 ± 0.1 / (4 · 8) = 0.003125.
    val x = FuzzyNumber(16, AnyRoot(Rational(4)), Some(AbsoluteFuzz(0.1, Gaussian))).scale(PureNumber)
    x.toNominalDouble.get shouldBe 2.0 +- 1E-15
    absoluteFuzz(x).get shouldBe 0.1 / 32 +- 1E-5
  }

  it should "keep an exact root exact (#917)" in {
    // DERIVED: 2³ = 8, (3/2)³ = 27/8, 3⁴ = 81
    FuzzyNumber(8, CubeRoot).scale(PureNumber) shouldBe FuzzyNumber(2)
    FuzzyNumber(Rational(27, 8), CubeRoot).scale(PureNumber) shouldBe FuzzyNumber(Rational(3, 2))
    FuzzyNumber(81, AnyRoot(Rational(4))).scale(PureNumber) shouldBe FuzzyNumber(3)
  }

  it should "give an inexact exact root the rounding of the Double (#917)" in {
    val x = FuzzyNumber(2, CubeRoot).scale(PureNumber)
    x.toNominalDouble.get shouldBe math.cbrt(2) +- 1E-15
    x.isExact shouldBe false
    absoluteFuzz(x).get should be < 1E-14
  }

  behavior of "MonadicOperationSinh/Cosh/Tanh"
  it should "compute sinh correctly" in {
    val (_, _, fDouble) = MonadicOperationSinh.functions
    fDouble(0.0).get shouldBe 0.0 +- 1E-10
    fDouble(1.0).get shouldBe math.sinh(1.0) +- 1E-10
  }
  it should "compute cosh correctly" in {
    val (_, _, fDouble) = MonadicOperationCosh.functions
    fDouble(0.0).get shouldBe 1.0 +- 1E-10
    fDouble(1.0).get shouldBe math.cosh(1.0) +- 1E-10
  }
  it should "compute tanh correctly" in {
    val (_, _, fDouble) = MonadicOperationTanh.functions
    fDouble(0.0).get shouldBe 0.0 +- 1E-10
    fDouble(1.0).get shouldBe math.tanh(1.0) +- 1E-10
  }

  behavior of "FuzzyNumber with monadic operators"

  // The key invariant: fuzz should be preserved (possibly transformed) through monadic ops

  it should "preserve fuzz through negate" in {
    val x = FuzzyNumber(Value.fromDouble(Some(3.0)), PureNumber, Some(AbsoluteFuzz(0.005, Box)))
    val result = FuzzyNumber.negate(x)
    result.fuzz.isDefined shouldBe true
    val z = result.toNominalDouble
    z shouldBe Some(-3.0)
    result.fuzz.flatMap(_.normalize(z.get, false)) shouldBe Some(AbsoluteFuzz(0.005, Box)) // fuzz unchanged
  }

  it should "preserve relative fuzz through negate" in {
    val x = FuzzyNumber(Value.fromDouble(Some(3.0)), PureNumber, Some(RelativeFuzz(0.01, Gaussian)))
    val result = FuzzyNumber.negate(x)
    result.fuzz shouldBe Some(RelativeFuzz(0.01, Gaussian))
    result.toNominalDouble shouldBe Some(-3.0)
  }

  it should "preserve fuzz through invert" in {
    val x = FuzzyNumber(Value.fromDouble(Some(2.0)), PureNumber, Some(RelativeFuzz(0.01, Gaussian)))
    val result: FuzzyNumber = x.invert.asNumber.get
    result.fuzz.isDefined shouldBe true
    result.toNominalDouble.get shouldBe 0.5 +- 1E-10
    // NOTE relative fuzz is preserved for inversion to first order (multiplier = -1, magnitude unchanged); and
    // since #896 the curvature term (relative curvature 2, a Gaussian's factor sqrt 2) is added in quadrature.
    // DERIVED: Sqrt[0.01^2 + (Sqrt[2] 2 0.01^2 / 2)^2] = 0.010000999950005
    result.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.010000999950005 +- 1E-15
  }

  // NOTE these two were commented out calling `doExp` and `doLog`. There is no `doExp` anywhere,
  // and `doLog` is private to `GeneralNumber`, so neither compiled. The public spellings are
  // `exp` and `log(base)`, and that is what they use now (#677).
  it should "transform relative fuzz correctly through exp" in {
    val x = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(RelativeFuzz(0.01, Gaussian)))
    val result = x.exp
    // NOTE exp does not evaluate anything: it moves the value into the NatLog representation, so
    // the nominal value is still 1.0 and it is the representation that says e^1. The original
    // expected `result.toDouble.get` to be e directly, which it never was. Scaling back to
    // PureNumber is what evaluates it, and that is where the transformed fuzz shows up too.
    result.fuzz.isDefined shouldBe true
    result.rep shouldBe NatLog
    result.toNominalDouble shouldBe Some(1.0)
    val scaled = result.scale(PureNumber)
    scaled.toNominalDouble.get shouldBe math.E +- 1E-10
    // relativeFuzz for exp: x => x, so relative fuzz = input * 1.0 = 0.01
    scaled.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.01 +- 1E-6
  }

  it should "transform relative fuzz correctly through log" in {
    val x = FuzzyNumber(Value.fromDouble(Some(math.E)), PureNumber, Some(RelativeFuzz(0.01, Gaussian)))
    val result = x.log(FuzzyNumber.e)
    result.fuzz.isDefined shouldBe true
    result.toNominalDouble.get shouldBe 1.0 +- 1E-10
    // relativeFuzz for log: x => 1/ln(x), so at x=e, multiplier = 1/ln(e) = 1
    result.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.01 +- 1E-6
  }

  it should "be symmetric for fuzzyCompare with exact number" in {
    val fuzzy = FuzzyNumber("3.1415927*") // fuzzy
    val exact = FuzzyNumber.pi // exact
    val c = 0.05
    // both directions should agree
    val r1 = fuzzy.asInstanceOf[FuzzyNumber].fuzzyCompare(exact, c)
    val r2 = exact.asInstanceOf[FuzzyNumber].fuzzyCompare(fuzzy, c)
    r1 shouldBe r2
  }

  it should "be symmetric for isSame with exact number" in {
    val fuzzy = FuzzyNumber("3.00*")
    val exact = FuzzyNumber(Rational(24577, 8192)) // exact rational ≈ 3.000122
    fuzzy.isSame(exact, 0.03) shouldBe exact.isSame(fuzzy, 0.03)
  }

  behavior of "DyadicOperation.fuzz (#702)"
  it should "cost one unit roundoff for a sum" in {
    DyadicOperationPlus.fuzz shouldBe Some(0)
    Fuzziness.createRoundingFuzz(DyadicOperationPlus.fuzz) shouldBe Some(RelativeFuzz(IEEE754.UnitRoundoff.toDouble, Box))
  }
  it should "cost one unit roundoff for a product" in {
    DyadicOperationTimes.fuzz shouldBe Some(0)
    Fuzziness.createRoundingFuzz(DyadicOperationTimes.fuzz) shouldBe Some(RelativeFuzz(IEEE754.UnitRoundoff.toDouble, Box))
  }
  it should "cost two unit roundoffs for a power" in {
    // NOTE math.pow is not among the operations IEEE 754 requires to be correctly rounded.
    DyadicOperationPower.fuzz shouldBe Some(1)
    Fuzziness.createRoundingFuzz(DyadicOperationPower.fuzz) shouldBe Some(RelativeFuzz((IEEE754.UnitRoundoff * 2).toDouble, Box))
  }
  it should "be stated in a different unit from MonadicOperation.fuzz" in {
    // NOTE the two members share a name and an Int, and do NOT share a base: the monadic one
    // counts doublings of Fuzziness.AssumedRelativeUlp (1.6E-16), this one doublings of IEEE754.UnitRoundoff
    // (2^-53). Each names its own factory. See IEEE754.UnitRoundoff for why.
    IEEE754.UnitRoundoff.toDouble shouldBe 1.1102230246251565E-16
    Fuzziness.AssumedRelativeUlp.toDouble shouldBe 1.6E-16
    Fuzziness.createFuzz(Some(0)) should not be Fuzziness.createRoundingFuzz(Some(0))
  }
}
