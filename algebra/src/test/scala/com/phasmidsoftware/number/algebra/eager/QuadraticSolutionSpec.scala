/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.eager.QuadraticSolution.{phi, psi}
import com.phasmidsoftware.number.algebra.eager.Solution.quadraticOffsetCoefficient
import com.phasmidsoftware.number.algebra.core.AnyContext
import com.phasmidsoftware.number.core.inner.{Composite, PureNumber, Rational}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Success

/**
  * Test suite for QuadraticSolution class.
  *
  * Tests cover:
  * - Real roots (both perfect square and irrational discriminants)
  * - Complex roots (negative discriminant with imaginary flag)
  * - Both branches (k=0 and k=1)
  * - Normalization behavior
  * - Conjugate operations
  * - Equality (exact and fuzzy)
  * - Rendering
  * - Edge cases (zero discriminant, zero offset, etc.)
  */
class QuadraticSolutionSpec extends AnyFlatSpec with Matchers {

  behavior of "QuadraticSolution construction"

  it should "create a quadratic solution with real roots (branch 0)" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = (RationalNumber(Rational(5, 4))).squareRoot
    val solution = QuadraticSolution(base, offset, 1, false)

    solution.base shouldBe base
    solution.offset shouldBe offset
    solution.coefficient shouldBe 1
    solution.imaginary shouldBe false
  }

  it should "create a quadratic solution with real roots (branch 1)" in {
    val base = RationalNumber(Rational(3, 2))
    val offset = (RationalNumber(Rational(2))).squareRoot
    val solution = QuadraticSolution(base, offset, -1, false)

    solution.base shouldBe base
    solution.offset shouldBe offset
    solution.coefficient shouldBe -1
    solution.imaginary shouldBe false
  }

  it should "create a quadratic solution with imaginary roots (branch 0)" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = (RationalNumber(Rational(3, 4))).squareRoot
    val solution: QuadraticSolution = QuadraticSolution(base, offset, 1, true)

    solution.base shouldBe base
    solution.offset shouldBe offset
    solution.coefficient shouldBe 1
    solution.imaginary shouldBe true
  }

  it should "create a quadratic solution with imaginary roots (branch 1)" in {
    val base = RationalNumber(Rational(-1, 2))
    val offset = (RationalNumber(Rational(7, 4))).squareRoot
    val solution = QuadraticSolution(base, offset, -1, imaginary = true)

    solution.imaginary shouldBe true
    solution.coefficient shouldBe -1
  }

  it should "create phi constant correctly" in {
    phi.base shouldBe RationalNumber.half
    phi.offset shouldBe (RationalNumber(Rational(5, 4))).squareRoot
    phi.coefficient shouldBe 1
    phi.imaginary shouldBe false
    phi.maybeName shouldBe Some("𝛗")
  }

  it should "create psi constant correctly" in {
    psi.base shouldBe RationalNumber.half
    psi.offset shouldBe (RationalNumber(Rational(5, 4))).squareRoot
    psi.coefficient shouldBe -1
    psi.imaginary shouldBe false
    psi.maybeName shouldBe Some("𝛙")
  }

  behavior of "QuadraticSolution.conjugate"

  it should "compute conjugate by inverting branch (0 -> 1)" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = (RationalNumber(Rational(5, 4))).squareRoot
    val solution = QuadraticSolution(base, offset, 1, false)
    val conjugate = solution.conjugate

    conjugate.base shouldBe base
    conjugate.offset shouldBe offset
    conjugate.coefficient shouldBe -1
    conjugate.imaginary shouldBe false
  }

  it should "compute conjugate by inverting branch (1 -> 0)" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = (RationalNumber(Rational(5, 4))).squareRoot
    val solution = QuadraticSolution(base, offset, -1, false)
    val conjugate = solution.conjugate

    conjugate.coefficient shouldBe 1
  }

  it should "preserve imaginary flag in conjugate" in {
    val solution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, imaginary = true)(None)
    val conjugate = solution.conjugate

    conjugate.imaginary shouldBe true
  }

  it should "conjugate of conjugate returns original" in {
    val solution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    val conjugateConjugate = solution.conjugate.conjugate

    conjugateConjugate.coefficient shouldBe solution.coefficient
  }

  behavior of "QuadraticSolution.negate"

  it should "negate base and flip branch" in {
    val base = RationalNumber(Rational(3, 2))
    val offset = RationalNumber(2).squareRoot
    val solution = QuadraticSolution(base, offset, 1, false)
    val negated = solution.negate

    negated.base shouldBe base.negate
    negated.coefficient shouldBe -1
  }

  it should "negate and conjugate correctly for branch 1" in {
    val base = RationalNumber(Rational(3, 2))
    val offset = RationalNumber(2).squareRoot
    val solution = QuadraticSolution(base, offset, -1, false)
    val negated = solution.negate

    negated.base shouldBe base.negate
    negated.coefficient shouldBe 1
  }

  behavior of "QuadraticSolution.normalize"

  it should "normalize to offset when base is zero" in {
    val base = RationalNumber.zero
    val offset = RationalNumber(Rational(5))
    val solution = QuadraticSolution(base, offset, 1, false)
    val normalized = solution.normalize

    // When base is zero, result should be offset scaled by branched coefficient
    // For branch 0: branched(0) = -1/2, so result is -5/2
    normalized shouldBe a[Scalar]
  }

  it should "normalize to base when offset is zero" in {
    val base = RationalNumber(Rational(7, 2))
    val offset = RationalNumber.zero
    val solution = QuadraticSolution(base, offset, 1, false)
    val normalized = solution.normalize

    normalized shouldBe base
  }

  it should "not normalize when both base and offset are non-zero" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = (RationalNumber(Rational(5, 4))).squareRoot
    val solution = QuadraticSolution(base, offset, 1, false)
    val normalized = solution.normalize

    normalized shouldBe solution
  }

  behavior of "QuadraticSolution boolean predicates"

  it should "identify zero solution correctly" in {
    val zero = QuadraticSolution(RationalNumber.zero, RationalNumber.zero, 1, false)
    zero.isZero shouldBe true
  }

  it should "not identify non-zero solution as zero" in {
    val nonZero = QuadraticSolution(RationalNumber(Rational(1)), RationalNumber.zero, 1, false)
    nonZero.isZero shouldBe false
  }

  it should "identify pure number when offset is zero" in {
    val pure = QuadraticSolution(RationalNumber(Rational(5)), RationalNumber.zero, 1, false)
    pure.isPureNumber shouldBe true
  }

  it should "not identify as pure number when offset is non-zero" in {
    val notPure = QuadraticSolution(RationalNumber(Rational(5)), RationalNumber(2).squareRoot, 1, false)
    notPure.isPureNumber shouldBe false
  }

  it should "identify unity correctly" in {
    val unity = QuadraticSolution(RationalNumber.one, RationalNumber.zero, 1, false)
    unity.isUnity shouldBe true
  }

  it should "not identify non-unity as unity" in {
    val notUnity1 = QuadraticSolution(RationalNumber(Rational(2)), RationalNumber.zero, 1, false)
    notUnity1.isUnity shouldBe false

    val notUnity2 = QuadraticSolution(RationalNumber.one, RationalNumber(2).squareRoot, 1, false)
    notUnity2.isUnity shouldBe false
  }

  it should "always report as exact" in {
    val solution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    solution.isExact shouldBe true
  }

  behavior of "QuadraticSolution.branched"
  it should "compute correct coefficient for branch 0" in {
    val coefficient = quadraticOffsetCoefficient(0, 2)

    // Branch 0 should give +1 (positive root)
    coefficient shouldBe 1
  }

  behavior of "QuadraticSolution.add(Rational)"

  it should "add rational to base when base is pure number" in {
    val base = RationalNumber(Rational(3, 2))
    val offset = RationalNumber.zero
    val solution = QuadraticSolution(base, offset, 1, false)
    val addend = Rational(1, 2)

    val result = solution.add(addend)

    result shouldBe a[QuadraticSolution]
    // New base should be 3/2 + 1/2 = 2
    result.asInstanceOf[QuadraticSolution].base shouldBe WholeNumber(2)
  }

  behavior of "QuadraticSolution.add(Solution)"

  it should "add phi to psi" in {
    phi.add(psi).toOption.flatMap(x => x.toMonotone) shouldBe Some(WholeNumber.one)
  }

  behavior of "QuadraticSolution.add(Number)"

  it should "add an exact number to the base" in {
    // NOTE derived by hand: phi + 1 = 3/2 + sqrt(5/4).
    phi.add(WholeNumber.one).map(_.asInstanceOf[QuadraticSolution].base) shouldBe Success(RationalNumber(Rational(3, 2)))
  }

  it should "decline an inexact number, rather than throw or build a fuzzy base (#805)" in {
    phi.add(Real.𝛾).isFailure shouldBe true
  }

  behavior of "QuadraticSolution.multiply(Solution)"

  it should "multiply phi by psi" in {
    phi.multiply(psi) shouldBe Some(WholeNumber.minusOne)
  }
  it should "* phi by psi" in {
    phi.*(psi) shouldBe WholeNumber.minusOne
  }
  it should "multiply phi by phi" in {
    phi.*(phi) shouldBe phi.add(1)
  }
  it should "square phi" in {
    phi.*(phi) shouldBe phi.add(1)
  }
  it should "square psi" in {
    psi.*(psi) shouldBe psi.add(1)
  }

  behavior of "QuadraticSolution.*(Rational)"

  it should "scale both base and offset when both are scalars" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = RationalNumber(Rational(3, 2))
    val solution = QuadraticSolution(base, offset, 1, false)
    val scale = Rational.two
    val result = solution * scale
    result shouldBe a[QuadraticSolution]
    val scaled = result.asInstanceOf[QuadraticSolution]
    scaled.base shouldBe WholeNumber.one
    scaled.offset shouldBe WholeNumber(3)
    scaled.coefficient shouldBe 1
  }

  it should "preserve branch when scaling" in {
    val solution = QuadraticSolution(RationalNumber(Rational(1)), RationalNumber(Rational(2)), -1, false)
    val scaled = solution * Rational(3)
    scaled.asInstanceOf[QuadraticSolution].coefficient shouldBe -1
  }

  behavior of "QuadraticSolution equality"

  it should "be equal to itself" in {
    val solution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    solution.eqv(solution).get shouldBe true
  }

  it should "be equal to another solution with same base, offset, and branch" in {
    val solution1 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    val solution2 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    solution1.eqv(solution2).get shouldBe true
  }

  it should "not be equal if branches differ" in {
    val solution1 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    val solution2 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, -1, false)
    solution1.eqv(solution2).get shouldBe false
  }

  it should "not be equal if bases differ" in {
    val solution1 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    val solution2 = QuadraticSolution(RationalNumber.one, RationalNumber(2).squareRoot, 1, false)
    solution1.eqv(solution2).get shouldBe false
  }

  it should "not be equal if offsets differ" in {
    val solution1 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    val solution2 = QuadraticSolution(RationalNumber.half, RationalNumber(3).squareRoot, 1, false)
    solution1.eqv(solution2).get shouldBe false
  }

  behavior of "QuadraticSolution fuzzy equality"

  it should "be fuzzy equal to itself" in {
    val solution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    solution.fuzzyEqv(0.01)(solution).get shouldBe true
  }

  it should "be fuzzy equal to similar solution" in {
    val solution1 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    val solution2 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    solution1.fuzzyEqv(0.01)(solution2).get shouldBe true
  }

  it should "not be fuzzy equal if branches differ" in {
    val solution1 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    val solution2 = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, -1, false)
    solution1.fuzzyEqv(0.01)(solution2).get shouldBe false
  }

  behavior of "QuadraticSolution.render"

  it should "render phi with its name" in {
    phi.render shouldBe "𝛗"
  }

  it should "render psi with its name" in {
    psi.render shouldBe "𝛙"
  }

  it should "render normalized form when offset is zero" in {
    val solution = QuadraticSolution(RationalNumber(Rational(5)), RationalNumber.zero, 1, false)
    val rendered = solution.render
    // Should normalize to just the base
    rendered shouldBe "5"
  }

  it should "render with + for branch 0" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = RationalNumber(2).squareRoot
    val solution = QuadraticSolution(base, offset, 1, false)
    val rendered = solution.render
    rendered should include("+")
  }

  it should "render with - for branch 1" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = RationalNumber(2).squareRoot
    val solution = QuadraticSolution(base, offset, -1, false)
    val rendered = solution.render
    rendered should include("-")
  }

  it should "render complex solutions with appropriate prefix" in {
    val solution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, imaginary = true)
    val rendered = solution.render
    rendered should startWith("Complex quadratic solution:")
  }

  behavior of "QuadraticSolution edge cases"

  it should "handle zero base and zero offset" in {
    val solution = QuadraticSolution(RationalNumber.zero, RationalNumber.zero, 1, false)
    solution.isZero shouldBe true
    solution.isPureNumber shouldBe true
    solution.isUnity shouldBe false
  }

  it should "handle unity base with zero offset" in {
    val solution = QuadraticSolution(RationalNumber.one, RationalNumber.zero, 1, false)
    solution.isZero shouldBe false
    solution.isPureNumber shouldBe true
    solution.isUnity shouldBe true
  }

  it should "handle large rational values" in {
    val base = WholeNumber(10000)
    val offset = WholeNumber(10000).squareRoot
    val solution = QuadraticSolution(base, offset, 1, false)
    solution.base shouldBe base
    solution.offset shouldBe WholeNumber(100)
  }

  it should "handle negative base values" in {
    val base = RationalNumber(Rational(-3, 2))
    val offset = RationalNumber(2).squareRoot
    val solution = QuadraticSolution(base, offset, 1, false)
    solution.base shouldBe base
    solution.signum should be < 0
  }

  behavior of "QuadraticSolution.approximation"

  it should "provide approximation for non-exact solutions" in {
    val solution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    val approx = solution.approximate
    approx shouldBe a[Real]
  }

  it should "handle approximation for pure number solutions" in {
    val solution = QuadraticSolution(RationalNumber(Rational(5)), RationalNumber.zero, 1, false)
    val approx = solution.approximation(force = false)
    approx shouldBe empty

    // Pure numbers might not need approximation
    // Test that it doesn't throw
    noException should be thrownBy solution.approximate
  }

  behavior of "QuadraticSolution with imaginary flag integration"

  it should "distinguish between real and imaginary solutions in rendering" in {
    val realSolution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, false)
    val imaginarySolution: QuadraticSolution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, imaginary = true)
    realSolution.render should not startWith "Complex"
    imaginarySolution.render should startWith("Complex")
  }

  it should "preserve imaginary flag through conjugate" in {
    val solution = QuadraticSolution(RationalNumber.half, RationalNumber(2).squareRoot, 1, imaginary = true)
    val conjugate = solution.conjugate
    conjugate.imaginary shouldBe true
  }

  it should "preserve imaginary flag through scaling" in {
    val solution: QuadraticSolution = QuadraticSolution(RationalNumber.half, RationalNumber(Rational(2)), 1, imaginary = true)
    solution.*(Rational(2)).asInstanceOf[QuadraticSolution].imaginary shouldBe true
  }

  behavior of "QuadraticSolution toString"

  it should "not delegate to render" in {
    val solution = phi
    solution.toString shouldBe "QuadraticSolution(RationalNumber(½),InversePower(2,RationalNumber(1.25)),1,false)"
  }

  behavior of "QuadraticSolution with a rational offset (#914)"

  // NOTE each solution below is exactly what QuadraticEquation(p, q).solve(branch) gives for x² + px + q = 0:
  // base -p/2, offset √(p²/4 - q), which squareRoot reduces to a number when the roots are rational.
  // DERIVED: the roots, by factoring.
  private val rootsOfXSquaredMinusOne = (QuadraticSolution(WholeNumber(0), WholeNumber(1), 1, false)(None), QuadraticSolution(WholeNumber(0), WholeNumber(1), -1, false)(None)) // 1, -1
  private val rootsOfXSquaredMinusTwoX = (QuadraticSolution(WholeNumber(1), WholeNumber(1), 1, false)(None), QuadraticSolution(WholeNumber(1), WholeNumber(1), -1, false)(None)) // 2, 0
  private val rootsOfXSquaredMinusThreeXPlusTwo = (QuadraticSolution(RationalNumber(3, 2), RationalNumber(1, 2), 1, false)(None), QuadraticSolution(RationalNumber(3, 2), RationalNumber(1, 2), -1, false)(None)) // 2, 1

  it should "be zero only for a zero root" in {
    rootsOfXSquaredMinusOne._1.isZero shouldBe false
    rootsOfXSquaredMinusOne._2.isZero shouldBe false
    rootsOfXSquaredMinusTwoX._1.isZero shouldBe false
    rootsOfXSquaredMinusTwoX._2.isZero shouldBe true
    phi.isZero shouldBe false
  }

  it should "be unity only for a unit root" in {
    rootsOfXSquaredMinusOne._1.isUnity shouldBe true
    rootsOfXSquaredMinusOne._2.isUnity shouldBe false
    rootsOfXSquaredMinusTwoX._1.isUnity shouldBe false
    rootsOfXSquaredMinusTwoX._2.isUnity shouldBe false
    rootsOfXSquaredMinusThreeXPlusTwo._1.isUnity shouldBe false
    rootsOfXSquaredMinusThreeXPlusTwo._2.isUnity shouldBe true
    phi.isUnity shouldBe false
  }

  it should "be a pure number for a rational root, but not for phi" in {
    rootsOfXSquaredMinusOne._1.isPureNumber shouldBe true
    phi.isPureNumber shouldBe false
  }

  it should "have the root for its monotone form" in {
    rootsOfXSquaredMinusTwoX._1.toMonotone shouldBe Some(WholeNumber(2))
    rootsOfXSquaredMinusThreeXPlusTwo._2.toMonotone shouldBe Some(WholeNumber(1))
  }

  behavior of "QuadraticSolution representation and imaginary offsets (#915)"

  // DERIVED: 2 - 1 = 1, a root of x² - 4x + 3.
  private val one: QuadraticSolution = QuadraticSolution(WholeNumber(2), WholeNumber(1), -1, false)(None)
  private val i: QuadraticSolution = QuadraticSolution(WholeNumber(0), WholeNumber(1), 1, true)(None)
  private val iRootTwo: QuadraticSolution = QuadraticSolution(WholeNumber(0), WholeNumber(2).squareRoot, 1, true)(None)

  it should "describe a rational root as a pure number" in {
    one.maybeRep(AnyContext) shouldBe Some(PureNumber)
    rootsOfXSquaredMinusThreeXPlusTwo._1.maybeRep(AnyContext) shouldBe Some(PureNumber)
  }

  it should "still describe phi as composite" in {
    phi.maybeRep(AnyContext) shouldBe Some(Composite)
  }

  it should "not describe an imaginary offset as real" in {
    i.maybeRep(AnyContext) shouldBe Some(Composite)
    iRootTwo.maybeRep(AnyContext) shouldBe Some(Composite)
  }

  // NOTE until 1.16.0 an imaginary solution normalized to itself; it is an ExactComplex now, and still not real (#1089).
  it should "not normalize an imaginary solution to a real number" in {
    i.normalize shouldBe ExactComplex.i
    iRootTwo.normalize.render shouldBe "i√2"
    i.copy(base = WholeNumber(3))(None).normalize.render shouldBe "(3+i)"
    for (x <- Seq(i, iRootTwo, i.copy(base = WholeNumber(3))(None))) x.normalize should matchPattern { case c: ExactComplex if c.isComplex => }
  }

  it should "normalize an imaginary solution whose offset term vanishes to its base" in {
    QuadraticSolution(WholeNumber(3), WholeNumber(0), 1, true)(None).normalize shouldBe WholeNumber(3)
    QuadraticSolution(WholeNumber(3), WholeNumber(1), 0, true)(None).normalize shouldBe WholeNumber(3)
  }

  it should "have no monotone form for an imaginary offset" in {
    i.toMonotone shouldBe None
    iRootTwo.toMonotone shouldBe None
  }

}


/**
  * Test suite for QuadraticSolution class.
  *
  * Tests cover:
  * - Real roots (both perfect square and irrational discriminants)
  * - Complex roots (negative discriminant with imaginary flag)
  * - Both branches (k=0 and k=1)
  * - Normalization behavior
  * - Conjugate operations
  * - Equality (exact and fuzzy)
  * - Rendering
  * - Edge cases (zero discriminant, zero offset, etc.)
  */
class LinearSolutionSpec extends AnyFlatSpec with Matchers {

  behavior of "LinearSolution construction"

  it should "construct" in {
    val solution = LinearSolution(RationalNumber(Rational(3, 2)))
    solution.base shouldBe RationalNumber(Rational(3, 2))
  }

  behavior of "LinearSolution.negate"

  it should "negate base and flip branch" in {
    val base = RationalNumber(Rational(3, 2))
    val solution = LinearSolution(base)
    val negated = solution.negate
    negated.base shouldBe base.negate
  }

  it should "negate and conjugate correctly for branch 1" in {
    val base = RationalNumber(Rational(3, 2))
    val solution = LinearSolution(base)
    val negated = solution.negate
    negated.base shouldBe base.negate
  }

  behavior of "LinearSolution.conjugate"

  // #527: the conjugate is the other root of the minimal polynomial. A linear polynomial has one
  // root, so a LinearSolution is its own conjugate, as a real number is its own complex conjugate.
  it should "be its own conjugate (#527)" in {
    val solution = LinearSolution(RationalNumber(Rational(3, 2)))
    solution.conjugate shouldBe solution
    solution.conjugate.conjugate shouldBe solution
  }

  behavior of "LinearSolution.normalize"

  it should "normalize to offset when base is zero" in {
    val base = RationalNumber.zero
    val solution = LinearSolution(base)
    val normalized = solution.normalize

    // When base is zero, result should be offset scaled by branched coefficient
    // For branch 0: branched(0) = -1/2, so result is -5/2
    normalized shouldBe a[Scalar]
  }

  it should "normalize to base when offset is zero" in {
    val base = RationalNumber(Rational(7, 2))
    val solution = LinearSolution(base)
    val normalized = solution.normalize

    normalized shouldBe base
  }

  behavior of "LinearSolution boolean predicates"

  it should "identify zero solution correctly" in {
    val zero = LinearSolution(RationalNumber.zero)
    zero.isZero shouldBe true
  }

  it should "not identify non-zero solution as zero" in {
    val nonZero = LinearSolution(RationalNumber(Rational(1)))
    nonZero.isZero shouldBe false
  }

  // NOTE isPureNumber was a constant true on LinearSolution until 1.14.0 (#526).
  it should "be a pure number only when its value is one" in {
    LinearSolution(RationalNumber(Rational(5))).isPureNumber shouldBe true
    LinearSolution(RationalNumber.zero).isPureNumber shouldBe true
    LinearSolution(Angle.pi).isPureNumber shouldBe false
  }

  it should "have the representation of its value" in {
    LinearSolution(RationalNumber(Rational(5))).maybeRep(AnyContext) shouldBe Some(PureNumber)
    LinearSolution(RationalNumber.zero).maybeRep(AnyContext) shouldBe Some(PureNumber)
  }

  it should "identify unity correctly" in {
    val unity = LinearSolution(RationalNumber.one)
    unity.isUnity shouldBe true
  }

  it should "not identify non-unity as unity" in {
    val notUnity1 = LinearSolution(RationalNumber(Rational(2)))
    notUnity1.isUnity shouldBe false
  }

  it should "always report as exact" in {
    val solution = LinearSolution(RationalNumber.half)
    solution.isExact shouldBe true
  }

  behavior of "LinearSolution.add(Rational)"

  it should "add rational to base when base is pure number" in {
    val base = RationalNumber(Rational(3, 2))
    val solution = LinearSolution(base)
    val addend = Rational(1, 2)

    val result = solution.add(addend)

    result shouldBe a[LinearSolution]
    // New base should be 3/2 + 1/2 = 2
    result.asInstanceOf[LinearSolution].base shouldBe WholeNumber(2)
  }

  behavior of "LinearSolution.add(Solution)"

  it should "add half to half" in {
    val expected = Success(LinearSolution(WholeNumber.one))
    LinearSolution(RationalNumber.half).add(LinearSolution(RationalNumber.half)) shouldBe expected
  }

  behavior of "LinearSolution.multiply(Solution)"

  it should "multiply two by half" in {
    val expected = Success(LinearSolution(WholeNumber.one))
    LinearSolution(WholeNumber(2)).multiply(LinearSolution(RationalNumber.half)) shouldBe expected
  }

  behavior of "LinearSolution.*(Rational)"

  it should "scale both base and offset when both are scalars" in {
    val base = RationalNumber(Rational(3, 2))
    val solution = LinearSolution(base)
    val scale = Rational.two
    val result = solution * scale
    result shouldBe a[LinearSolution]
    val scaled = result.asInstanceOf[LinearSolution]
    scaled.base shouldBe WholeNumber.three
  }

  behavior of "LinearSolution equality"

  it should "be equal to itself" in {
    val solution = LinearSolution(RationalNumber.half)
    solution.eqv(solution).get shouldBe true
  }

  it should "be equal to another solution with same base, offset, and branch" in {
    val solution1 = LinearSolution(RationalNumber.half)
    val solution2 = LinearSolution(RationalNumber.half)
    solution1.eqv(solution2).get shouldBe true
  }

  it should "not be equal if bases differ" in {
    val solution1 = LinearSolution(RationalNumber.half)
    val solution2 = LinearSolution(RationalNumber.one)
    solution1.eqv(solution2).get shouldBe false
  }

  behavior of "LinearSolution fuzzy equality"

  it should "be fuzzy equal to itself" in {
    val solution = LinearSolution(RationalNumber.half)
    solution.fuzzyEqv(0.01)(solution).get shouldBe true
  }

  it should "be fuzzy equal to similar solution" in {
    val solution1 = LinearSolution(RationalNumber.half)
    val solution2 = LinearSolution(RationalNumber.half)
    solution1.fuzzyEqv(0.01)(solution2).get shouldBe true
  }

  behavior of "LinearSolution.render"

  it should "render normalized form when offset is zero" in {
    val solution = LinearSolution(RationalNumber(Rational(5)))
    val rendered = solution.render
    // Should normalize to just the base
    rendered shouldBe "5"
  }

  behavior of "LinearSolution edge cases"

  it should "handle zero base and zero offset" in {
    val solution = LinearSolution(RationalNumber.zero)
    solution.isZero shouldBe true
    solution.isPureNumber shouldBe true
    solution.isUnity shouldBe false
  }

  it should "handle unity base with zero offset" in {
    val solution = LinearSolution(RationalNumber.one)
    solution.isZero shouldBe false
    solution.isPureNumber shouldBe true
    solution.isUnity shouldBe true
  }

  it should "handle negative base values" in {
    val base = RationalNumber(Rational(-3, 2))
    val solution = LinearSolution(base)
    solution.base shouldBe base
    solution.signum should be < 0
  }

  behavior of "LinearSolution.approximation"

  it should "provide approximation for non-exact solutions" in {
    val solution = LinearSolution(Real("0.3333333333*"))
    val approx = solution.approximate
    approx shouldBe a[Real]
  }

  behavior of "LinearSolution toString"

  it should "not delegate to render" in {
    val solution = LinearSolution(RationalNumber.half)
    solution.toString shouldBe "LinearSolution(RationalNumber(½))"
  }

  behavior of "QuadraticSolution scaled by a Rational"

  // 𝛗 = (1 + √5)/2 and 𝛙 = (1 - √5)/2.
  private val Phi = 1.6180339887498949
  private val Psi = -0.6180339887498949

  private def coefficientOf(x: Algebraic): Int = x match {
    case q: QuadraticSolution => q.coefficient
    case _ => fail(s"expected a QuadraticSolution but got $x")
  }

  it should "negate the coefficient when scaled by a negative Rational" in {
    val negated = phi * Rational(-1)
    coefficientOf(negated) shouldBe -1
    negated.approximate.toDouble shouldBe -Phi +- 1E-10
  }

  it should "negate the coefficient of 𝛙 when scaled by a negative Rational" in {
    val negated = psi * Rational(-1)
    coefficientOf(negated) shouldBe 1
    negated.approximate.toDouble shouldBe -Psi +- 1E-10
  }

  it should "scale by a negative fraction without losing the irrational part" in {
    val halved = phi * Rational(-1, 2)
    coefficientOf(halved) shouldBe -1
    halved.approximate.toDouble shouldBe (-Phi / 2) +- 1E-10
  }

  it should "preserve the coefficient when scaled by a positive Rational" in {
    val doubled = phi * Rational(2)
    coefficientOf(doubled) shouldBe 1
    doubled.approximate.toDouble shouldBe (Phi * 2) +- 1E-10
  }

  it should "not leave a dangling operator in the rendering after a negative scale" in {
    (phi * Rational(-1)).render should not include "- )"
  }

  behavior of "QuadraticSolution.render with a coefficient other than ±1"

  it should "show the magnitude of the coefficient" in {
    val solution = QuadraticSolution(RationalNumber.half, (RationalNumber(Rational(5, 4))).squareRoot, 3, false)
    // DERIVED: ½ + 3√(5/4) = ½ + 3√5/2 = (1 + 3√5)/2; over a common denominator since #1085, where it was "(½ + 3·√1.25)".
    solution.render shouldBe "(1 + 3√5)/2"
  }

  it should "show a negative coefficient with a minus sign and its magnitude" in {
    val solution = QuadraticSolution(RationalNumber.half, (RationalNumber(Rational(5, 4))).squareRoot, -3, false)
    // DERIVED: ½ - 3√5/2 = (1 - 3√5)/2.
    solution.render shouldBe "(1 - 3√5)/2"
  }

  it should "render a zero coefficient as the base alone" in {
    val base = RationalNumber.half
    val solution = QuadraticSolution(base, (RationalNumber(Rational(5, 4))).squareRoot, 0, false)
    solution.render shouldBe base.render
  }

  behavior of "the difference of the two branches (#655)"

  // 𝛗 = (1 + √5)/2 and 𝛙 = (1 - √5)/2, so 𝛗 - 𝛙 = √5 and 𝛙 - 𝛗 = -√5.
  // Both used to come back as zero: negating a solution conjugates it, so 𝛗 and -𝛙 are two
  // solutions with the SAME offset and the SAME coefficient, and the cancelling case in `add`
  // caught them anyway and threw the offset away. See
  // https://github.com/rchillyard/Number/issues/655.
  private lazy val phiMinusPsi: Algebraic = phi.add(psi.negate).get
  private lazy val psiMinusPhi: Algebraic = psi.add(phi.negate).get
  private val Root5 = 2.23606797749979

  it should "give the square root of five for phi minus psi" in {
    phiMinusPsi.approximate.toDouble shouldBe Root5 +- 1E-10
    coefficientOf(phiMinusPsi) shouldBe 1
    phiMinusPsi.toMonotone.map(_.render) shouldBe Some("√5")
    phiMinusPsi.render shouldBe "√5"
  }

  it should "give minus the square root of five for psi minus phi" in {
    psiMinusPhi.approximate.toDouble shouldBe -Root5 +- 1E-10
    coefficientOf(psiMinusPhi) shouldBe -1
  }

  // The remaining three tests are all about the SAME solution: QuadraticSolution(0, √5, -1).
  // It has no monotone form, because an InversePower is a principal root — it has no `negate` (#497)
  // and scaling it by -1 squares the sign away — so the minus sign has nowhere to go but the
  // coefficient. Dropping it was the second half of #655. See also #523.
  it should "not reduce the negative difference by dropping its coefficient" in {
    psiMinusPhi.normalize shouldBe psiMinusPhi
  }

  it should "have no monotone form for the negative difference" in {
    psiMinusPhi.toMonotone shouldBe None
  }

  it should "render the negative difference without recursing" in {
    // NOTE this was "(0 - √5)": a zero base is not shown, as it is not in the LaTeX.
    psiMinusPhi.render shouldBe "-√5"
    QuadraticSolution(WholeNumber(0), InversePower(2, WholeNumber(5)), -2)().render shouldBe "-2·√5"
  }

  it should "negate a linear solution whose value is a surd as 0 + (-1)·√5 (#497)" in {
    val surd = InversePower(2, WholeNumber(5))
    // DERIVED: -(√5) has no InversePower form, so it is the quadratic solution with base 0 and coefficient -1.
    LinearSolution(surd)().negate shouldBe QuadraticSolution(WholeNumber.zero, surd, -1, false)
  }

  it should "not build a quadratic solution whose base is not a Scalar (#1018)" in {
    // Until 1.16.0 the base was any Structure, and negate made a surd base fuzzy (#1011).
    "new QuadraticSolution(InversePower(2, WholeNumber(2)), WholeNumber.one, 1)(None)" shouldNot typeCheck
    "QuadraticSolution(InversePower(2, WholeNumber(2)), WholeNumber.one, 1, false)" shouldNot typeCheck
  }

  it should "negate a quadratic solution exactly (#1018)" in {
    // DERIVED: -(1 + √2) = -1 - √2, the base negated and the coefficient flipped.
    val q = QuadraticSolution(WholeNumber.one, InversePower(2, WholeNumber(2)), 1, false)
    q.negate shouldBe QuadraticSolution(WholeNumber(-1), InversePower(2, WholeNumber(2)), -1, false)
    q.negate.isExact shouldBe true
    q.negate.negate shouldBe q
    // DERIVED: a Scalar negates to a Scalar, so the base needs no conversion.
    val minusTwo: Scalar = (WholeNumber(2): Scalar).negate
    minusTwo shouldBe WholeNumber(-2)
  }

  it should "still cancel the surd when the two branches are added" in {
    val sum = phi.add(psi).get
    coefficientOf(sum) shouldBe 0
    sum.toMonotone shouldBe Some(WholeNumber.one)
  }

  behavior of "Option and Try methods (#921)"
  it should "give None from QuadraticSolution.multiply for an unsupported pair, not throw" in {
    val i = QuadraticSolution(WholeNumber(0), WholeNumber(1), 1, true)
    phi.multiply(i) shouldBe None
  }
  it should "give a Failure from Eager.multiply when LinearSolution * Rational is unsupported, not throw" in {
    (LinearSolution(WholeNumber(2).squareRoot): Eager).multiply(RationalNumber(3)).isFailure shouldBe true
  }

  behavior of "QuadraticSolution.add(Rational), done in algebra (#521)"

  it should "add a rational to an exact base exactly" in {
    // DERIVED: (½ + √5) + ½ = 1 + √5; (1 - √2) + ⅓ = ⅓·4 - √2.
    val root5 = InversePower(2, WholeNumber(5))
    QuadraticSolution(RationalNumber(Rational(1, 2)), root5, 1, false).add(Rational(1, 2)) shouldBe QuadraticSolution(WholeNumber(1), root5, 1, false)
    val root2 = InversePower(2, WholeNumber(2))
    QuadraticSolution(WholeNumber(1), root2, -1, false).add(Rational(1, 3)) shouldBe QuadraticSolution(RationalNumber(Rational(4, 3)), root2, -1, false)
  }
  it should "keep the fuzz of a Real base" in {
    // NOTE until 1.16.0 the sum went through core's Value and dropped the fuzz, so the result was exact.
    val root5 = InversePower(2, WholeNumber(5))
    val sum = QuadraticSolution(Real(1.5, 0.1), root5, 1, false).add(Rational(1, 2))
    sum match {
      case QuadraticSolution(r: Real, _, _, _) =>
        r.value shouldBe Rational(2)
        r.fuzz.isDefined shouldBe true
      case x => fail(s"not a QuadraticSolution with a Real base: $x")
    }
  }
}
