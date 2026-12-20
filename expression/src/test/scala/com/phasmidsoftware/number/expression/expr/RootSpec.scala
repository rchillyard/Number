/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager.*
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.expression.algebraic.{LinearEquation, QuadraticEquation}
import com.phasmidsoftware.number.expression.expr.Root.{phi, psi}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Test suite for Root trait and its implementations (QuadraticRoot, LinearRoot).
  *
  * Tests cover:
  * - Construction and basic properties
  * - Predefined mathematical constants (phi, psi, rootTwo, etc.)
  * - Solution computation
  * - Branch handling
  * - Arithmetic operations (power, reciprocal, negate, squareRoot)
  * - Addition of roots
  * - Normalization and evaluation
  * - Equality and hashCode
  */
class RootSpec extends AnyFlatSpec with Matchers {

  behavior of "Root factory method"

  it should "create QuadraticRoot for quadratic equation" in {
    val equation = QuadraticEquation(Rational(0), Rational(-4))
    val root = Root(equation, 0)

    root shouldBe a[QuadraticRoot]
    root.equation shouldBe equation
    root.branch shouldBe 0
  }

  it should "create LinearRoot for linear equation" in {
    val equation = LinearEquation(Rational(3))
    val root = Root(equation, 0)

    root shouldBe a[LinearRoot]
    root.equation shouldBe equation
    root.branch shouldBe 0
  }

  it should "ignore branch parameter for linear equations" in {
    val equation = LinearEquation(Rational(3))
    val root1 = Root(equation, 0)
    val root2 = Root(equation, 5)

    root1.branch shouldBe 0
    root2.branch shouldBe 0
  }

  it should "add linear equations" in {
    val equation: LinearEquation = LinearEquation(-3)
    val solution = equation.solve(0).normalize
    solution shouldBe WholeNumber(3)
    val root: LinearRoot = LinearRoot(equation)
    val sumOfRoots = root.add(LinearRoot(LinearEquation(2)))
    sumOfRoots match {
      case Some(LinearRoot(equ)) =>
        equ shouldBe LinearEquation(-1)
        equ.solve(0).normalize shouldBe Eager.one
      case _ =>
        fail("not supported")
    }
  }

  behavior of "QuadraticRoot construction"

  it should "create root from equation and branch" in {
    val equation = QuadraticEquation(Rational(0), Rational(-4))
    val root = QuadraticRoot(equation, 0)

    root.equation shouldBe equation
    root.branch shouldBe 0
    root.branches shouldBe 2
  }

  it should "create root for branch 1" in {
    val equation = QuadraticEquation(Rational(0), Rational(-4))
    val root = QuadraticRoot(equation, 1)

    root.branch shouldBe 1
  }

  it should "create root from QuadraticSolution" in {
    val solution = QuadraticSolution(
      RationalNumber.half,
      RationalNumber(Rational(2)),
      0,
      imaginary = false
    )
    val root = QuadraticRoot(solution)

    root shouldBe a[QuadraticRoot]
    root.branch shouldBe 0
  }

  behavior of "QuadraticRoot predefined constants"

  it should "define phi (golden ratio)" in {
    val phi = Root.phi

    phi shouldBe a[QuadraticRoot]
    phi.equation shouldBe QuadraticEquation.goldenRatioEquation
    phi.branch shouldBe 0
    phi.branches shouldBe 2
  }

  it should "define psi (conjugate of golden ratio)" in {
    val psi = Root.psi

    psi shouldBe a[QuadraticRoot]
    psi.equation shouldBe QuadraticEquation.goldenRatioEquation
    psi.branch shouldBe 1
  }

  it should "define rootTwo (√2)" in {
    val rootTwo = Root.rootTwo

    rootTwo shouldBe a[QuadraticRoot]
    rootTwo.equation shouldBe QuadraticEquation.rootTwoEquation
    rootTwo.branch shouldBe 0
  }

  it should "define negRootTwo (-√2)" in {
    val negRootTwo = Root.negRootTwo

    negRootTwo shouldBe a[QuadraticRoot]
    negRootTwo.equation shouldBe QuadraticEquation.rootTwoEquation
    negRootTwo.branch shouldBe 1
  }

  it should "define one" in {
    val one = Root.one

    one shouldBe a[QuadraticRoot]
    one.branch shouldBe 0
  }

  it should "define zero" in {
    val zero = Root.zero

    zero shouldBe a[QuadraticRoot]
    zero.branch shouldBe 0
  }

  behavior of "QuadraticRoot.solution"

  it should "compute solution lazily for phi" in {
    val phi = Root.phi
    val solution = phi.solution

    solution shouldBe a[QuadraticSolution]
  }

  it should "compute correct solution for x² - 4 = 0, branch 0" in {
    val equation = QuadraticEquation(Rational(0), Rational(-4))
    val root = QuadraticRoot(equation, 0)
    val solution = root.solution

    solution shouldBe a[QuadraticSolution]
    // Solution should be 2 (positive root)
  }

  it should "compute correct solution for x² - 4 = 0, branch 1" in {
    val equation = QuadraticEquation(Rational(0), Rational(-4))
    val root = QuadraticRoot(equation, 1)
    val solution = root.solution

    solution shouldBe a[QuadraticSolution]
    // Solution should be -2 (negative root)
  }

  it should "compute solution for complex roots" in {
    val equation = QuadraticEquation(Rational(0), Rational(4)) // x² + 4 = 0
    val root = QuadraticRoot(equation, 0)
    val solution = root.solution

    // Solution should be complex (2i or -2i)
    solution shouldBe a[Solution]
  }

  behavior of "QuadraticRoot.branches and branched"

  it should "return 2 branches for quadratic equations" in {
    val root = Root.phi
    root.branches shouldBe 2
  }

  it should "get specific branch using branched(index)" in {
    val equation = QuadraticEquation(Rational(0), Rational(-4))
    val root = QuadraticRoot(equation, 0)

    val branch0 = root.branched(0)
    val branch1 = root.branched(1)

    branch0.branch shouldBe 0
    branch1.branch shouldBe 1
    branch0.equation shouldBe equation
    branch1.equation shouldBe equation
  }

  it should "keep its name only on its own branch (#466)" in {
    val root = Root.squareRoot(Rational(3))
    root.branched(0) shouldBe theSameInstanceAs(root)
    root.branched(1).maybeName shouldBe None
    Root.phi.branched(1) shouldBe Root.psi
  }

  behavior of "QuadraticRoot.negate"

  it should "be the other root of the reflected equation, not a Literal (#465)" in {
    // NOTE derived by hand: -√3 is the negative root of x² - 3; -φ is the negative root of x² + x - 1.
    Root.squareRoot(Rational(3)).negate shouldBe Root.squareRoot(Rational(3), 1)
    Root.phi.negate shouldBe QuadraticRoot(QuadraticEquation(Rational(1), Rational(-1)), 1)
    Root.phi.negate.materialize shouldBe Root.phi.solution.negate
  }

  behavior of "ExpressionAlgebra with a quadratic root and a rational (#789)"

  it should "add a rational by shifting the equation" in {
    // NOTE derived by hand: √5 + 1 is the positive root of (x - 1)² - 5 = x² - 2x - 4; φ + 1 = φ² is the positive root of x² - 3x + 1.
    ExpressionAlgebra.sum(Root.squareRoot(Rational(5)), One) shouldBe QuadraticRoot(QuadraticEquation(Rational(-2), Rational(-4)), 0)
    ExpressionAlgebra.sum(One, Root.phi) shouldBe QuadraticRoot(QuadraticEquation(Rational(-3), Rational(1)), 0)
  }

  it should "multiply by a rational by scaling the equation" in {
    // NOTE derived by hand: 2√3 = √12; -1 · √3 is the other root of x² - 3; (1 + √5) · ½ = φ.
    ExpressionAlgebra.product(Two, Root.squareRoot(Rational(3))) shouldBe Root.squareRoot(Rational(12))
    ExpressionAlgebra.product(MinusOne, Root.squareRoot(Rational(3))) shouldBe Root.squareRoot(Rational(3), 1)
    ExpressionAlgebra.product(ExpressionAlgebra.sum(One, ExpressionAlgebra.squareRoot(Literal(WholeNumber(5)))), Half) shouldBe Root.phi
  }

  it should "negate a folded root as a root, and leave a bare square root a tree" in {
    // NOTE derived by hand: -(1 + √5) is the negative root of x² + 2x - 4.
    val sqrt5 = ExpressionAlgebra.squareRoot(Literal(WholeNumber(5)))
    ExpressionAlgebra.negate(ExpressionAlgebra.sum(One, sqrt5)) shouldBe QuadraticRoot(QuadraticEquation(Rational(2), Rational(-4)), 1)
    ExpressionAlgebra.negate(sqrt5) shouldBe UniFunction(sqrt5, Negate)
  }

  it should "multiply two roots with the same surd" in {
    // NOTE derived by hand: (√3 + 1)(√3 - 1) = 2; (1 + √5)/2 · (1 - √5)/2 = -1.
    val sqrt3 = ExpressionAlgebra.squareRoot(Literal(WholeNumber(3)))
    ExpressionAlgebra.product(ExpressionAlgebra.sum(sqrt3, One), ExpressionAlgebra.sum(sqrt3, MinusOne)) shouldBe Two
    ExpressionAlgebra.product(Root.phi, Root.psi) shouldBe MinusOne
  }

  behavior of "QuadraticRoot.isExact"

  it should "always be exact" in {
    Root.phi.isExact shouldBe true
    Root.rootTwo.isExact shouldBe true
    Root.zero.isExact shouldBe true
  }

  behavior of "QuadraticRoot.render"

  it should "render phi with special character" in {
    val rendered = Root.phi.render
    // Should render as the phi symbol or the solution representation
    rendered should not be empty
  }

  it should "render psi with special character" in {
    val rendered = Root.psi.render
    rendered should not be empty
  }

  it should "render generic quadratic root" in {
    val equation = QuadraticEquation(Rational(2), Rational(-3))
    val root = QuadraticRoot(equation, 0)
    val rendered = root.render

    rendered should not be empty
  }

  behavior of "QuadraticRoot.toString"

  it should "use special symbol for phi" in {
    Root.phi.toString shouldBe "\uD835\uDED7" // Mathematical sans-serif small phi
  }

  it should "use special symbol for psi" in {
    Root.psi.toString shouldBe "\uD835\uDED9" // Mathematical sans-serif small psi
  }

  it should "use descriptive string for generic roots" in {
    val equation = QuadraticEquation(Rational(2), Rational(-3))
    val root = QuadraticRoot(equation, 0)

    root.toString should include("QuadraticRoot")
  }

  behavior of "QuadraticRoot.power"

  it should "return One for power of 0" in {
    val root = Root.rootTwo
    val result = root.power(Rational.zero)

    result shouldBe One
  }

  it should "return self for power of 1" in {
    val root = Root.rootTwo
    val result = root.power(Rational.one)

    result shouldBe root
  }

  it should "compute square (power of 2)" in {
    val root = Root.rootTwo
    val result = root.power(Rational(2))

    // √2 squared should be 2
    result shouldBe a[Expression]
  }

  it should "compute higher powers" in {
    val root = Root.rootTwo
    val result = root.power(Rational(3))

    result shouldBe a[Expression]
  }

  it should "handle negative powers using reciprocal" in {
    val root = Root.rootTwo
    val result = root.power(Rational(-1))

    // (√2)^-1 = 1/√2
    result shouldBe a[Expression]
  }

  it should "compute square root (power of 1/2)" in {
    val equation = QuadraticEquation(Rational(0), Rational(-4))
    val root = QuadraticRoot(equation, 0) // This is 2
    val result = root.power(Rational.half)

    // 2^(1/2) = √2
    // NOTE until #943 this checked only that the result was an Expression; its value was infinity.
    result.approximation(true).get.toDouble shouldBe math.sqrt(2) +- 1E-12
  }

  behavior of "AbstractRoot.power (#943)"

  // A power with no simpler form is the unsimplified power, not a throw or a wrong root.
  def valueOf(x: Expression): Double = x.approximation(true).get.toDouble

  it should "give the square root of phi" in {
    // DERIVED √φ = 1.2720196495...; until #943 this gave 1/φ
    valueOf(Root.phi.power(Rational.half)) shouldBe 1.2720196495140689 +- 1E-12
    Root.phi.power(Rational.half) shouldBe BiFunction(Root.phi, Literal(RationalNumber(Rational.half)), Power)
  }

  it should "give the square root of the square root of 2" in {
    // DERIVED 2^(1/4) = 1.1892071150...; until #943 this gave infinity
    valueOf(Root.rootTwo.power(Rational.half)) shouldBe 1.189207115002721 +- 1E-12
  }

  it should "give a cube root and a power of three halves" in {
    // DERIVED φ^(1/3) = 1.1739849967..., φ^(3/2) = 2.0581710272...
    valueOf(Root.phi.power(Rational(1, 3))) shouldBe 1.1739849967053284 +- 1E-12
    valueOf(Root.phi.power(Rational(3, 2))) shouldBe 2.0581710272714924 +- 1E-12
  }

  it should "give a power of five halves" in {
    // DERIVED φ^(5/2) = 3.3301906767...; until #943 this gave φ
    valueOf(Root.phi.power(Rational(5, 2))) shouldBe 3.3301906767855614 +- 1E-12
  }

  it should "give a negative fractional power" in {
    // DERIVED φ^(-1/3) = 0.8517996420...
    valueOf(Root.phi.power(Rational(-1, 3))) shouldBe 0.851799642079243 +- 1E-12
  }

  it should "simplify a fractional power of phi without looping" in {
    import com.phasmidsoftware.number.expression.expr.Expression.ExpressionOps
    org.scalatest.concurrent.TimeLimits.failAfter(org.scalatest.time.Span(10, org.scalatest.time.Seconds)) {
      valueOf((Root.phi ∧ Rational(1, 3)).simplify) shouldBe 1.1739849967053284 +- 1E-12
      // until #943 this simplified to 1/φ
      valueOf((Root.phi ∧ Rational.half).simplify) shouldBe 1.2720196495140689 +- 1E-12
    }
  }

  behavior of "LinearRoot.squareRoot (#943)"

  it should "give the square root of a rational root" in {
    // until #943 this threw
    valueOf(Root.half.squareRoot(true)) shouldBe math.sqrt(0.5) +- 1E-12
    valueOf(Root.half.squareRoot(false)) shouldBe -math.sqrt(0.5) +- 1E-12
    valueOf(Root.half.power(Rational.half)) shouldBe math.sqrt(0.5) +- 1E-12
  }

  it should "give the square root of a negative rational root as a power" in {
    LinearRoot(LinearEquation(Rational(4))).squareRoot(true) shouldBe
      BiFunction(LinearRoot(LinearEquation(Rational(4))), Literal(RationalNumber(Rational.half)), Power)
  }

  behavior of "QuadraticRoot.reciprocal"

  it should "compute reciprocal for quadratic roots" in {
    val root = Root.rootTwo
    val reciprocal = root.reciprocal

    // 1/√2 = √2/2
    reciprocal shouldBe a[Expression]
  }

  it should "compute reciprocal for phi" in {
    val phi = Root.phi
    val reciprocal = phi.reciprocal

    // 1/φ = φ - 1 (special property of golden ratio)
    reciprocal shouldBe a[Expression]
  }

  behavior of "QuadraticRoot.negate"

  it should "negate a root" in {
    val root = Root.rootTwo
    val negated = root.negate

    negated shouldBe a[Expression]
    // Should be -√2
  }

  it should "negate phi" in {
    val phi = Root.phi
    val negated = phi.negate

    negated shouldBe a[Expression]
  }

  behavior of "QuadraticRoot.squareRoot"

  it should "compute positive square root" in {
    val equation = QuadraticEquation(Rational(0), Rational(-4))
    val root = QuadraticRoot(equation, 0) // This is 2
    val sqrtResult = root.squareRoot(plus = true)

    sqrtResult shouldBe a[Expression]
  }

  it should "compute negative square root" in {
    val equation = QuadraticEquation(Rational(0), Rational(-4))
    val root = QuadraticRoot(equation, 0)
    val sqrtResult = root.squareRoot(plus = false)

    sqrtResult shouldBe a[Expression]
  }

  behavior of "QuadraticRoot.add"

  // Issue #147
  it should "add two quadratic roots with compatible solutions" in {
    val root1 = Root.rootTwo
    val root2 = Root.rootTwo
    val sum = root1.add(root2)
    sum match {
      case Some(result) =>
        result shouldBe a[QuadraticRoot]
        // NOTE the VALUE is asserted, not merely the type. Until #655 this test passed while
        // returning a root of x² = 0, that is, zero: the cancelling case in
        // QuadraticSolution.add caught a pair of surds that reinforce and threw the offset
        // away. √2 + √2 is 2√2, which is √8.
        result.approximation(force = true).map(_.toDouble) match {
          case Some(d) => d shouldBe (2 * math.sqrt(2)) +- 1E-10
          case None => fail("no approximation")
        }
      case None => fail("not supported")
    }
  }

  it should "return None for incompatible root addition" in {
    val quadRoot = Root.phi
    val linearRoot = Root.half
    val sum = quadRoot.add(linearRoot)

    sum shouldBe None
  }

  behavior of "QuadraticRoot.pure"

  it should "create new root with different equation" in {
    val root = Root.phi
    val newEquation = QuadraticEquation(Rational(2), Rational(-3))
    val newRoot = root.pure(newEquation, 1)

    newRoot shouldBe a[QuadraticRoot]
    newRoot.equation shouldBe newEquation
    newRoot.branch shouldBe 1
  }

  behavior of "QuadraticRoot equality and hashCode"

  it should "be equal to itself" in {
    val root = Root.phi
    root shouldBe root
  }

  it should "be equal to another root with same equation and branch" in {
    val root1 = QuadraticRoot(QuadraticEquation.goldenRatioEquation, 0)
    val root2 = QuadraticRoot(QuadraticEquation.goldenRatioEquation, 0)

    root1 shouldBe root2
  }

  it should "not be equal if branches differ" in {
    val root1 = QuadraticRoot(QuadraticEquation.goldenRatioEquation, 0)
    val root2 = QuadraticRoot(QuadraticEquation.goldenRatioEquation, 1)

    root1 should not be root2
  }

  it should "not be equal if equations differ" in {
    val root1 = QuadraticRoot(QuadraticEquation.goldenRatioEquation, 0)
    val root2 = QuadraticRoot(QuadraticEquation.rootTwoEquation, 0)

    root1 should not be root2
  }

  it should "have consistent hashCode" in {
    val root1 = QuadraticRoot(QuadraticEquation.goldenRatioEquation, 0)
    val root2 = QuadraticRoot(QuadraticEquation.goldenRatioEquation, 0)

    root1.hashCode shouldBe root2.hashCode
  }

  behavior of "LinearRoot construction"

  it should "create linear root from equation" in {
    val equation = LinearEquation(Rational(5))
    val root = LinearRoot(equation)

    root.equation shouldBe equation
    root.branch shouldBe 0
    root.branches shouldBe 1
  }

  it should "define half constant" in {
    val half = Root.half

    half shouldBe a[LinearRoot]
    half.branch shouldBe 0
  }

  behavior of "LinearRoot properties"

  it should "always have branch 0" in {
    val root = Root.half
    root.branch shouldBe 0
  }

  it should "have 1 branch" in {
    val root = Root.half
    root.branches shouldBe 1
  }

  it should "branched returns itself" in {
    val root = Root.half
    root.branched(0) shouldBe root
    root.branched(5) shouldBe root // Any index returns the same root
  }

  it should "always be exact" in {
    Root.half.isExact shouldBe true
  }

  behavior of "LinearRoot.solution"

  it should "compute solution for linear equation" in {
    val equation = LinearEquation(Rational(-3)) // x = 3
    val root = LinearRoot(equation)
    val solution = root.solution

    solution shouldBe a[LinearSolution]
  }

  it should "compute solution for half" in {
    val half = Root.half
    val solution = half.solution

    solution shouldBe a[LinearSolution]
  }

  behavior of "LinearRoot.pure"

  it should "create new linear root with different equation" in {
    val root = Root.half
    val newEquation = LinearEquation(Rational(7))
    val newRoot = root.pure(newEquation, 0)

    newRoot shouldBe a[LinearRoot]
    newRoot.equation shouldBe newEquation
  }

  it should "ignore branch parameter" in {
    val root = Root.half
    val newEquation = LinearEquation(Rational(7))
    val newRoot = root.pure(newEquation, 99)

    newRoot.branch shouldBe 0
  }

  behavior of "Root.maybeRep"

  it should "determine representation for linear solutions" in {
    val root = Root.half
    val representation = root.maybeRep(AnyContext)

    representation shouldBe defined
  }

  behavior of "Root.approximation"

  it should "provide approximation for phi" in {
    val phi = Root.phi
    val approx = phi.approximation(force = true)

    approx shouldBe defined
    // φ ≈ 1.618...
    approx.get.toDouble should be(1.618 +- 0.01)
  }

  it should "provide approximation for rootTwo" in {
    val rootTwo = Root.rootTwo
    val approx = rootTwo.approximation(force = true)

    approx shouldBe defined
    // √2 ≈ 1.414...
    approx.get.toDouble should be(1.414 +- 0.01)
  }

  it should "provide approximation for half" in {
    val half = Root.half
    val approx = half.approximation(force = true)

    approx shouldBe defined
    approx.get.toDouble shouldBe 0.5 +- 1e-10
  }

  behavior of "Root.maybeDouble"

  it should "provide double value for exact solutions" in {
    val half = Root.half
    val maybeDouble = half.maybeDouble

    maybeDouble shouldBe defined
    maybeDouble.get shouldBe 0.5 +- 1e-10
  }

  behavior of "Root edge cases"

  it should "handle zero root" in {
    val zero = Root.zero

    zero shouldBe a[QuadraticRoot]
    zero.branch shouldBe 0
  }

  it should "handle one root" in {
    val one = Root.one

    one shouldBe a[QuadraticRoot]
    one.branch shouldBe 0
  }

  it should "handle equations with complex solutions" in {
    val equation = QuadraticEquation(Rational(0), Rational(1)) // x² + 1 = 0
    val root = QuadraticRoot(equation, 0)

    // Should handle complex roots gracefully
    noException should be thrownBy root.solution
  }

  behavior of "Root.evaluate and evaluateAsIs"

  it should "evaluate root when solution is exact" in {
    val half = Root.half
    val evaluated = half.evaluateAsIs

    evaluated shouldBe defined
  }

  it should "evaluate phi" in {
    val phi = Root.phi
    val evaluated = phi.evaluateAsIs

    // Phi should be evaluatable
    evaluated shouldBe defined
  }

  behavior of "Root arithmetic combinations"

  it should "compute phi squared" in {
    val phi = Root.phi
    val phiSquared = phi.power(Rational(2))

    // φ² = φ + 1 (special property of golden ratio)
    phiSquared shouldBe a[Expression]
  }


  it should "compute reciprocal of rootTwo" in {
    val rootTwo = Root.rootTwo
    val reciprocal = rootTwo.reciprocal

    // 1/√2 = √2/2
    reciprocal shouldBe a[Expression]
  }

  it should "negate and square rootTwo" in {
    val rootTwo = Root.rootTwo
    val negated = rootTwo.negate
    val squared = rootTwo.power(Rational(2))
//
    negated shouldBe a[Expression]
    squared shouldBe a[Expression]
  }

  it should "evaluate phi + psi" in {
    val expression: Expression = phi :+ psi
    val materialized = expression.materialize
    materialized.eqv(Eager.one).get shouldBe true
    // NOTE restored from a commented-out TODO (#398). φ + ψ combines to a root of
    // x² - 2x + 1 = (x - 1)², a double root, which simplify now reduces to 1 (#849).
    expression.simplify shouldBe One
  }

  // DERIVED: x² - 2x + 1 = (x - 1)², so both branches are 1.
  it should "simplify both branches of a double root to the rational root (#849)" in {
    QuadraticRoot(QuadraticEquation(Rational(-2), Rational.one), 0).simplify shouldBe One
    QuadraticRoot(QuadraticEquation(Rational(-2), Rational.one), 1).simplify shouldBe One
  }

  // DERIVED: x² - 3x + 2 = (x - 1)(x - 2); branch 0 takes +√(D/4), so it is 2, branch 1 is 1.
  it should "simplify the roots of a quadratic with a square discriminant to rationals (#849)" in {
    QuadraticRoot(QuadraticEquation(Rational(-3), Rational(2)), 0).simplify shouldBe Two
    QuadraticRoot(QuadraticEquation(Rational(-3), Rational(2)), 1).simplify shouldBe One
  }

  // DERIVED: x² - x - 1 has D = 5, not a square, so its roots (φ, ψ) stay symbolic.
  it should "leave a root with a non-square discriminant alone (#849)" in {
    val root = QuadraticRoot(QuadraticEquation(Rational.negOne, Rational.negOne), 0)
    root.simplify shouldBe root
  }

  behavior of "Root.simplify"
  it should "simplify Root.√(3) ∧ 2" in {
    val root3squared = Root.√(3) ∧ 2
    val simplify = root3squared.simplify
    simplify shouldBe Literal(3)
  }
  it should "simplify " in {
    val root3 = Root.√(3)
    val simplify = root3.simplify
    simplify shouldBe root3
    simplify.materialize shouldBe Eager.root3
    val root3Plus1 = root3 + 1
    val root3Minus1 = root3 - 1
    val two = root3Plus1 * root3Minus1
    val simplified = two.simplify
    simplified shouldBe a[Aggregate]
    two.materialize shouldBe Eager.two

  }

}