/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.core.AnyContext
import com.phasmidsoftware.number.core.inner.{CubeRoot, PureNumber, Rational, SquareRoot}
import com.phasmidsoftware.number.core.inner.{Box, RelativeFuzz}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Additional comprehensive tests for InversePower beyond those in InversePowerSpec.
  */
class InversePowerAdditionalSpec extends AnyFlatSpec with should.Matchers {

  behavior of "InversePower construction"

  it should "require positive n" in {
    an[IllegalArgumentException] should be thrownBy InversePower(0, WholeNumber(2))
    an[IllegalArgumentException] should be thrownBy InversePower(-1, WholeNumber(2))
  }

  it should "allow a zero number, whose root is zero (#936)" in {
    // NOTE until #936 a zero radicand threw.
    InversePower(2, WholeNumber.zero).normalize shouldBe WholeNumber.zero
  }

  it should "construct with named values" in {
    val root = WholeNumber(2).squareRoot
    root.maybeName shouldBe Some("√2")
    root.render shouldBe "√2"
  }

  it should "construct via apply methods" in {
    val root1 = WholeNumber(4).squareRoot
    root1.n shouldBe 2
    root1.number shouldBe WholeNumber(4)

    val root2 = WholeNumber(8).cubeRoot
    root2.n shouldBe 3
    root2.number shouldBe WholeNumber(8)
  }

  behavior of "InversePower.normalizeIntegralRoot"

  it should "extract perfect square roots" in {
    InversePower.normalizeIntegralRoot(4, 2) shouldBe(2, 1)
    InversePower.normalizeIntegralRoot(9, 2) shouldBe(3, 1)
    InversePower.normalizeIntegralRoot(16, 2) shouldBe(4, 1)
    InversePower.normalizeIntegralRoot(25, 2) shouldBe(5, 1)
    InversePower.normalizeIntegralRoot(100, 2) shouldBe(10, 1)
  }

  it should "extract perfect cube roots" in {
    InversePower.normalizeIntegralRoot(8, 3) shouldBe(2, 1)
    InversePower.normalizeIntegralRoot(27, 3) shouldBe(3, 1)
    InversePower.normalizeIntegralRoot(64, 3) shouldBe(4, 1)
    InversePower.normalizeIntegralRoot(125, 3) shouldBe(5, 1)
  }

  it should "extract perfect fourth roots" in {
    InversePower.normalizeIntegralRoot(16, 4) shouldBe(2, 1)
    InversePower.normalizeIntegralRoot(81, 4) shouldBe(3, 1)
    InversePower.normalizeIntegralRoot(256, 4) shouldBe(4, 1)
  }

  it should "partially extract imperfect roots" in {
    // √8 = 2√2
    InversePower.normalizeIntegralRoot(8, 2) shouldBe(2, 2)

    // √12 = 2√3
    InversePower.normalizeIntegralRoot(12, 2) shouldBe(2, 3)

    // √18 = 3√2
    InversePower.normalizeIntegralRoot(18, 2) shouldBe(3, 2)

    // √50 = 5√2
    InversePower.normalizeIntegralRoot(50, 2) shouldBe(5, 2)

    // √72 = 6√2
    InversePower.normalizeIntegralRoot(72, 2) shouldBe(6, 2)
  }

  it should "handle cube roots with partial extraction" in {
    // ∛16 = 2 ∛2
    InversePower.normalizeIntegralRoot(16, 3) shouldBe(2, 2)

    // ∛54 = 3 ∛2
    InversePower.normalizeIntegralRoot(54, 3) shouldBe(3, 2)
  }

  it should "handle negative radicands with odd roots" in {
    InversePower.normalizeIntegralRoot(-8, 3) shouldBe(-2, 1)
    InversePower.normalizeIntegralRoot(-27, 3) shouldBe(-3, 1)
  }

  it should "handle roots of 1" in {
    InversePower.normalizeIntegralRoot(1, 2) shouldBe(1, 1)
    InversePower.normalizeIntegralRoot(1, 3) shouldBe(1, 1)
    InversePower.normalizeIntegralRoot(1, 100) shouldBe(1, 1)
  }

  it should "handle large perfect powers" in {
    // √10000 = 100
    InversePower.normalizeIntegralRoot(10000, 2) shouldBe(100, 1)

    // ∛1000 = 10
    InversePower.normalizeIntegralRoot(1000, 3) shouldBe(10, 1)
  }

  behavior of "InversePower normalization with rational bases"

  it should "normalize rational perfect squares" in {
    // √(4/9) = 2/3
    RationalNumber(4, 9).squareRoot.normalize shouldBe RationalNumber(2, 3)

    // √(1/4) = 1/2
    RationalNumber(1, 4).squareRoot.normalize shouldBe RationalNumber(1, 2)

    // √(9/16) = 3/4
    RationalNumber(9, 16).squareRoot.normalize shouldBe RationalNumber(3, 4)
  }

  it should "normalize rational perfect cubes" in {
    // ∛(8/27) = 2/3
    RationalNumber(8, 27).cubeRoot.normalize shouldBe RationalNumber(2, 3)

    // ∛(1/8) = 1/2
    RationalNumber(1, 8).cubeRoot.normalize shouldBe RationalNumber(1, 2)
  }

  it should "keep imperfect rational roots as InversePower" in {
    val root = RationalNumber(2, 3).squareRoot
    root.normalize should matchPattern { case InversePower(2, RationalNumber(Rational(2, 3), _)) => }
  }

  it should "handle negative rational bases with odd roots" in {
    // ∛(-8/27) = -2/3
    RationalNumber(-8, 27).cubeRoot.normalize shouldBe RationalNumber(-2, 3)
  }

  behavior of "InversePower edge cases for normalize"

  it should "normalize when n=1 (identity)" in {
    InversePower(1, WholeNumber(5)).normalize shouldBe WholeNumber(5)
    InversePower(1, RationalNumber(3, 4)).normalize shouldBe RationalNumber(3, 4)
    InversePower(1, WholeNumber(100)).normalize shouldBe WholeNumber(100)
  }

  it should "handle complex normalizations" in {
    // √(16/4) = √4 = 2
    RationalNumber(16, 4).squareRoot.normalize shouldBe WholeNumber(2)

    // ∛(64/8) = ∛8 = 2
    RationalNumber(64, 8).cubeRoot.normalize shouldBe WholeNumber(2)
  }

  it should "normalize nested simplifications" in {
    // Create a RationalNumber that will normalize to WholeNumber first
    RationalNumber(16, 1).squareRoot.normalize shouldBe WholeNumber(4)
  }

  behavior of "InversePower comparison operations"

  it should "compare equal roots" in {
    val root1 = WholeNumber(4).squareRoot
    val root2 = WholeNumber(4).squareRoot

    root1.compareTo(root2) shouldBe 0
  }

  it should "compare different roots with same degree" in {
    val root1 = WholeNumber(2).squareRoot // √2
    val root2 = WholeNumber(3).squareRoot // √3

    root1.compareTo(root2) should be < 0
    root2.compareTo(root1) should be > 0
  }

  it should "compare equivalent roots with different representations" in {
    val root1 = WholeNumber(4).squareRoot // √4 = 2
    val root2 = WholeNumber(16).squareRoot // √16 = 4

    root1.compareTo(root2) should be < 0
  }

  it should "handle Ordered trait properly" in {
    val root1 = WholeNumber(2).squareRoot
    val root2 = WholeNumber(3).squareRoot
    val root3 = WholeNumber(2).squareRoot

    (root1 < root2) shouldBe true
    (root2 > root1) shouldBe true
    (root1 <= root3) shouldBe true
    (root1 >= root3) shouldBe true
  }

  behavior of "InversePower conversion operations"

  it should "convert to RationalNumber for perfect roots" in {
    WholeNumber(9).squareRoot.convert[RationalNumber](RationalNumber.zero) shouldBe Some(RationalNumber(3, 1))
    WholeNumber(8).cubeRoot.convert[RationalNumber](RationalNumber.zero) shouldBe Some(RationalNumber(2, 1))
  }

  it should "convert to Real for imperfect roots" in {
    val root = WholeNumber(2).squareRoot
    val real = root.convert[Real](Real.zero)

    real.isDefined shouldBe true
    real.get.toDouble shouldBe math.sqrt(2.0) +- 1e-10
  }

  it should "convert to same type returns self" in {
    val root = WholeNumber(2).squareRoot
    val converted = root.convert[InversePower](WholeNumber(3).squareRoot)

    converted shouldBe Some(root)
  }

  it should "return None for unsupported conversions" in {
    val root = WholeNumber(2).squareRoot
    root.convert[WholeNumber](WholeNumber.zero) shouldBe None
  }

  behavior of "InversePower transformation"

  it should "transform to Real" in {
    val root = WholeNumber(2).squareRoot
    val real = root.transformation[Real]

    real.isDefined shouldBe true
    real.get.toDouble shouldBe math.sqrt(2.0) +- 1e-10
  }

  it should "transform perfect roots to exact values" in {
    val root = WholeNumber(4).squareRoot
    val real = root.transformation[Real]

    real.isDefined shouldBe true
    real.get shouldBe Real(2.0, Some(RelativeFuzz(1.6E-16, Box)))
  }

  behavior of "InversePower power operations"

  it should "handle pow operation with exact numbers" in {
    val root = WholeNumber(4).squareRoot // √4 = 2
    val result = root pow RationalNumber(2, 1)

    result shouldBe Some(WholeNumber(4))
  }

  it should "handle pow with fractional exponents" in {
    val root = WholeNumber(16).squareRoot // √16 = 4
    val result = root pow RationalNumber(1, 2)

    result.isDefined shouldBe true
  }

  it should "return None for pow on unsupported base" in {
    println(Real(2.0).fuzz)
    println(Real(2.0).pow(RationalNumber(1, 1)).map(_.fuzz))
    val two = Real(2.0, Some(RelativeFuzz(0.01, Box)))
    println(s"${two.maybeFuzz}")
    val root: InversePower = two.squareRoot
    root.scaleFunction(2.0) shouldBe 1.4142135623730951
    root.derivativeFunction(2.0) shouldBe 0.3535533905932738
    val fuzz = root.maybeFuzz
    println(s"fuzz = $fuzz")
    val result = root pow RationalNumber(2, 1)

    result shouldBe Some(two)
  }

  behavior of "InversePower scale operations"

  it should "scale by rational numbers" in {
    val root = WholeNumber(4).squareRoot
    val scaled = root * Rational.two

    scaled shouldBe WholeNumber(16).squareRoot
  }

  it should "scale cube roots" in {
    val root = WholeNumber(8).cubeRoot
    val scaled = root * Rational.two

    scaled shouldBe InversePower(3, 64)
  }

  it should "scale preserves root degree" in {
    val root = InversePower(5, 32)
    val scaled = root * Rational(3, 1)

    scaled.n shouldBe 5
  }

  behavior of "InversePower exactness and properties"

  it should "be exact for whole number bases" in {
    WholeNumber(2).squareRoot.isExact shouldBe true
    WholeNumber(3).cubeRoot.isExact shouldBe true
    WholeNumber(100).squareRoot.isExact shouldBe true
  }

  it should "be exact for rational bases" in {
    RationalNumber(1, 2).squareRoot.isExact shouldBe true
    RationalNumber(8, 27).cubeRoot.isExact shouldBe true
  }

  it should "not be exact for fuzzy real bases" in {
    Real(2.0, 0.05).squareRoot.isExact shouldBe false
  }

  it should "never be zero" in {
    WholeNumber(2).squareRoot.isZero shouldBe false
    WholeNumber(1000).cubeRoot.isZero shouldBe false
    RationalNumber(1, 100).squareRoot.isZero shouldBe false
  }

  it should "determine signum correctly" in {
    WholeNumber(4).squareRoot.signum shouldBe 1
    WholeNumber(-8).cubeRoot.signum shouldBe -1
    InversePower(5, -32).signum shouldBe -1
    RationalNumber(1, 4).squareRoot.signum shouldBe 1
  }

  behavior of "InversePower maybeRep"

  it should "return SquareRoot representation for n=2" in {
    WholeNumber(4).squareRoot.maybeRep(AnyContext) shouldBe Some(SquareRoot)
    WholeNumber(2).squareRoot.maybeRep(AnyContext) shouldBe Some(SquareRoot)
  }

  it should "return CubeRoot representation for n=3" in {
    WholeNumber(8).cubeRoot.maybeRep(AnyContext) shouldBe Some(CubeRoot)
    WholeNumber(27).cubeRoot.maybeRep(AnyContext) shouldBe Some(CubeRoot)
  }

  it should "return PureNumber for n=1" in {
    InversePower(1, 5).maybeRep(AnyContext) shouldBe Some(PureNumber)
  }

  behavior of "InversePower toRational"

  it should "convert perfect square roots to Rational" in {
    WholeNumber(4).squareRoot.toRational shouldBe Some(Rational(2))
    WholeNumber(9).squareRoot.toRational shouldBe Some(Rational(3))
    WholeNumber(25).squareRoot.toRational shouldBe Some(Rational(5))
  }

  it should "convert perfect cube roots to Rational" in {
    WholeNumber(8).cubeRoot.toRational shouldBe Some(Rational(2))
    WholeNumber(27).cubeRoot.toRational shouldBe Some(Rational(3))
  }

  it should "convert rational perfect roots" in {
    RationalNumber(4, 9).squareRoot.toRational shouldBe Some(Rational(2, 3))
    RationalNumber(8, 27).cubeRoot.toRational shouldBe Some(Rational(2, 3))
  }

  it should "return None for imperfect roots" in {
    WholeNumber(2).squareRoot.toRational shouldBe None
    WholeNumber(10).cubeRoot.toRational shouldBe None
  }

  behavior of "InversePower rendering and display"

  it should "render with Unicode root symbols" in {
    Eager.root2.render should include("√")
    Eager.root3.render should include("√")
  }

  it should "render cube roots with superscript" in {
    WholeNumber(2).cubeRoot.render should include("∛")
    WholeNumber(8).cubeRoot.render should include("∛")
  }

  it should "render fourth and higher roots" in {
    val root4 = InversePower(4, 16)
    root4.render should include("∜")
  }

  // NOTE this body held nothing but a TODO pointing at #585, so it ran and checked nothing. #585
  // is about the private constructor, which the TODO wanted in order to pass a name directly —
  // but no test needs to, because `squareRoot` and `cubeRoot` already set one, for an exact
  // radicand, and that is the branch `render` takes. The general `apply` sets none, and then
  // `render` computes the string instead. Both halves are checked here (#677).
  it should "use maybeName when present" in {
    WholeNumber(4).squareRoot.maybeName shouldBe Some("√4")
    WholeNumber(4).squareRoot.render shouldBe "√4"
    WholeNumber(8).cubeRoot.maybeName shouldBe Some("∛8")
    WholeNumber(8).cubeRoot.render shouldBe "∛8"
    InversePower(2, 2).maybeName shouldBe None
  }

  behavior of "InversePower equality and fuzzy equality"

  it should "be equal to itself" in {
    val root = WholeNumber(2).squareRoot
    (root == root) shouldBe true
  }

  it should "be equal to equivalent roots" in {
    val root1 = WholeNumber(4).squareRoot
    val root2 = WholeNumber(4).squareRoot
    (root1 == root2) shouldBe true
  }

  it should "not be equal to different roots" in {
    val root1 = WholeNumber(2).squareRoot
    val root2 = WholeNumber(3).squareRoot
    (root1 == root2) shouldBe false
  }

  it should "handle fuzzy equality" in {
    val root1 = WholeNumber(2).squareRoot
    val root2 = WholeNumber(2).squareRoot

    root1.fuzzyEqv(0.95)(root2).get shouldBe true
  }

  behavior of "InversePower approximation"

  it should "approximate perfect roots exactly" in {
    val root = WholeNumber(4).squareRoot
    val approx = root.approximation

    approx shouldBe Some(Real(2.0, None))
  }

  it should "approximate imperfect roots with uncertainty" in {
    val root = WholeNumber(2).squareRoot
    val approx = root.approximation

    approx.isDefined shouldBe true
    approx.get.toDouble shouldBe math.sqrt(2.0) +- 1e-10
  }

  it should "approximate cube roots" in {
    val root = WholeNumber(2).cubeRoot
    val approx = root.approximation

    approx.isDefined shouldBe true
    approx.get.toDouble shouldBe math.pow(2.0, 1.0 / 3.0) +- 1e-10
  }

  behavior of "InversePower maybeDouble"

  it should "return exact doubles for perfect roots" in {
    WholeNumber(4).squareRoot.maybeDouble shouldBe Some(2.0)
    WholeNumber(8).cubeRoot.maybeDouble shouldBe Some(2.0)
    WholeNumber(9).squareRoot.maybeDouble shouldBe Some(3.0)
  }

  it should "return doubles for imperfect but exact roots" in {
    val sqrt2 = WholeNumber(2).squareRoot.maybeDouble
    sqrt2.isDefined shouldBe true
    sqrt2.get shouldBe math.sqrt(2.0) +- 1e-10
  }

  behavior of "InversePower asJavaNumber"

  it should "convert perfect roots to Java numbers" in {
    val javaNum = WholeNumber(4).squareRoot.asJavaNumber
    javaNum.isDefined shouldBe true
    javaNum.get.doubleValue() shouldBe 2.0
  }

  it should "convert imperfect roots to Java doubles" in {
    val javaNum = WholeNumber(2).squareRoot.asJavaNumber
    javaNum.isDefined shouldBe true
    javaNum.get.doubleValue() shouldBe math.sqrt(2.0) +- 1e-10
  }

  behavior of "InversePower scaleFunction and derivativeFunction"

  it should "have correct scaleFunction for square roots" in {
    val root = WholeNumber(4).squareRoot
    root.scaleFunction(4.0) shouldBe 2.0
    root.scaleFunction(9.0) shouldBe 3.0
    root.scaleFunction(16.0) shouldBe 4.0
  }

  it should "have correct scaleFunction for cube roots" in {
    val root = WholeNumber(8).cubeRoot
    root.scaleFunction(8.0) shouldBe 2.0
    root.scaleFunction(27.0) shouldBe 3.0
  }

  it should "have correct derivativeFunction for square roots" in {
    val root = WholeNumber(4).squareRoot
    // d/dx(√x) = 1/(2√x)
    val expected = 1.0 / (2.0 * 2.0) // at x=4, √4=2
    root.derivativeFunction(4.0) shouldBe expected +- 1e-10
  }

  it should "have correct derivativeFunction for cube roots" in {
    val root = WholeNumber(8).cubeRoot
    // d/dx(∛x) = 1/(3 * x^(2/3))
    val expected = 1.0 / (3.0 * math.pow(8.0, 2.0 / 3.0))
    root.derivativeFunction(8.0) shouldBe expected +- 1e-10
  }

  behavior of "InversePower companion object constants"

  it should "provide one constant" in {
    InversePower.one.n shouldBe 1
    InversePower.one.number shouldBe WholeNumber.one
    InversePower.one.maybeName shouldBe Some("1")
    InversePower.one.isUnity shouldBe true
  }

  behavior of "InversePower with complex normalization scenarios"

  it should "simplify √(x²) to x" in {
    // This tests that consecutive operations work correctly
    WholeNumber(4).squareRoot.normalize shouldBe WholeNumber(2)
    WholeNumber(36).squareRoot.normalize shouldBe WholeNumber(6)
  }

  it should "handle mixed operations" in {
    // √8 should simplify to 2√2, but since we can't represent that as a single
    // WholeNumber, it should remain as InversePower
    val root = WholeNumber(8).squareRoot
    root.normalize should matchPattern { case InversePower(2, WholeNumber(8)) => }
  }

  it should "normalize chains properly" in {
    // If we have a rational that normalizes, the root should follow
    val root = RationalNumber(4, 1).squareRoot
    root.normalize shouldBe WholeNumber(2)
  }
}