/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.core.RestrictedContext
import com.phasmidsoftware.number.algebra.eager.*
import com.phasmidsoftware.number.core.inner.PureNumber
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Rational, RelativeFuzz}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Comprehensive test suite for the CompositeExpression trait hierarchy.
  * Tests cover:
  * - UniFunction (monadic functions)
  * - BiFunction (dyadic functions)
  * - Aggregate (n-ary operations)
  */
class CompositeExpressionSpec extends AnyFlatSpec with Matchers {

  private val pureNumberContext = RestrictedContext(PureNumber)
  private val pi: Expression = Real("3.14*")

  // ============================================================================
  // UniFunction Tests - Basic Properties
  // ============================================================================

  behavior of "UniFunction - Basic Properties"

  it should "not be atomic" in {
    val target = UniFunction(One, Negate)
    target.isAtomic shouldBe false
  }

  it should "have correct depth" in {
    val target = UniFunction(One, Negate)
    target.depth shouldBe 2 // 1 + depth(One)

    val nested = UniFunction(UniFunction(One, Negate), Reciprocal)
    nested.depth shouldBe 3 // 1 + depth(UniFunction)
  }

  it should "preserve exactness from operand" in {
    val target = UniFunction(One, Negate)
    target.isExact shouldBe true

    val fuzzy = UniFunction(pi, Negate)
    fuzzy.isExact shouldBe false
  }

  it should "provide terms correctly" in {
    val target = UniFunction(Two, Negate)
    target.terms shouldBe Seq(Two)
  }

  it should "render correctly" in {
    val target = UniFunction(Pi, Sine)
    target.renderAsExpression should include("sin")
    target.renderAsExpression should include("𝛑")
  }

  // ============================================================================
  // UniFunction Tests - Evaluation
  // ============================================================================

  behavior of "UniFunction - Evaluation"

  it should "evaluate Negate correctly" in {
    val target = UniFunction(One, Negate)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber(-1))
  }

  it should "evaluate Reciprocal correctly" in {
    val target = UniFunction(Two, Reciprocal)
    target.evaluate(pureNumberContext) shouldBe Some(RationalNumber.half)
  }

  it should "evaluate nested functions correctly" in {
    val target = UniFunction(UniFunction(One, Negate), Negate)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber.one)
  }

  it should "materialize Exp and Ln as inverses" in {
    // NOTE: `Real.𝛾`, not `Eager(Constants.gamma)`. The core constant is Double-backed -- under #682
    // a fuzzy `Number` holds a `Double` -- so converting it into the algebra yields seventeen digits
    // carrying a stated uncertainty of 5.0E-51. `Real.𝛾` holds all fifty (#689). They are no longer
    // the same number, and the fifty-digit one is the one this identity should return.
    val target = UniFunction(UniFunction(EulerMascheroni, Exp), Ln)
    target.materialize shouldBe Real.𝛾
  }

  // ============================================================================
  // UniFunction Tests - Simplification
  // ============================================================================

  behavior of "UniFunction - Simplification"

  it should "simplify complementary functions" in {
    val target = UniFunction(UniFunction(Two, Ln), Exp)
    target.simplify shouldBe Two
  }

  it should "simplify ln(exp(x)) to x" in {
    val target = UniFunction(UniFunction(Two, Exp), Ln)
    target.simplify shouldBe Two
  }

  it should "simplify reciprocal of reciprocal" in {
    val target = UniFunction(UniFunction(Two, Reciprocal), Reciprocal)
    target.simplify shouldBe Two
  }

  it should "simplify negate of negate" in {
    val target = UniFunction(UniFunction(Two, Negate), Negate)
    target.simplify shouldBe Two
  }

  it should "simplify ValueExpression monadic functions" in {
    val target = UniFunction(Pi, Sine)
    target.simplify shouldBe Zero
  }

  it should "simplify cos(π) to -1" in {
    val target = UniFunction(Pi, Cosine)
    target.simplify shouldBe MinusOne
  }

  it should "simplify ln(e) to 1" in {
    val target = UniFunction(E, Ln)
    target.simplify shouldBe One
  }

  it should "simplify exp(0) to 1" in {
    val target = UniFunction(Zero, Exp)
    target.simplify shouldBe One
  }

  it should "simplify reciprocal of root" in {
    val target = UniFunction(Root.phi, Reciprocal)
    target.simplify should not be target // Should be simplified
  }

  it should "simplify negation of root" in {
    val target = UniFunction(Root.phi, Negate)
    target.simplify should not be target // Should be simplified
  }

  it should "handle reciprocal of ln as log_e" in {
    val target = UniFunction(UniFunction(Two, Ln), Reciprocal)
    target.simplify shouldBe a[BiFunction]
  }

  // ============================================================================
  // UniFunction Tests - Equality and Hashing
  // ============================================================================

  behavior of "UniFunction - Equality"

  it should "be equal for same operand and function" in {
    val uni1 = UniFunction(Two, Negate)
    val uni2 = UniFunction(Two, Negate)
    uni1 shouldBe uni2
  }

  it should "not be equal for different operands" in {
    val uni1 = UniFunction(One, Negate)
    val uni2 = UniFunction(Two, Negate)
    uni1 should not be uni2
  }

  it should "not be equal for different functions" in {
    val uni1 = UniFunction(Two, Negate)
    val uni2 = UniFunction(Two, Reciprocal)
    uni1 should not be uni2
  }

  it should "have consistent hashCode" in {
    val uni1 = UniFunction(Two, Negate)
    val uni2 = UniFunction(Two, Negate)
    uni1.hashCode shouldBe uni2.hashCode
  }

  // ============================================================================
  // BiFunction Tests - Basic Properties
  // ============================================================================

  behavior of "BiFunction - Basic Properties"

  it should "not be atomic" in {
    val target = BiFunction(One, Two, Sum)
    target.isAtomic shouldBe false
  }

  it should "have correct depth" in {
    val target1 = BiFunction(One, Two, Sum)
    target1.depth shouldBe 2 // 1 + max(depth(One), depth(Two))

    val target2 = BiFunction(UniFunction(One, Negate), Two, Product)
    target2.depth shouldBe 3 // 1 + max(2, 1)
  }

  it should "be exact when both operands are exact" in {
    val target = BiFunction(One, Two, Sum)
    target.isExact shouldBe true
  }

  it should "not be exact when either operand is fuzzy" in {
    val target1 = BiFunction(pi, Two, Sum)
    target1.isExact shouldBe false

    val target2 = BiFunction(One, pi, Sum)
    target2.isExact shouldBe false
  }

  it should "provide terms correctly" in {
    val target = BiFunction(One, Two, Sum)
    target.terms shouldBe Seq(One, Two)
  }

  it should "render correctly" in {
    val target = BiFunction(Pi, E, Sum)
    target.renderAsExpression should include("𝛑")
    target.renderAsExpression should include("e")
  }

  // ============================================================================
  // BiFunction Tests - Evaluation (Sum)
  // ============================================================================

  behavior of "BiFunction - Evaluation (Sum)"

  it should "evaluate sum correctly" in {
    val target = BiFunction(One, Two, Sum)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber(3))
  }

  it should "evaluate sum with zero" in {
    val target = BiFunction(Two, Zero, Sum)
    target.simplify shouldBe Two
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber.two)
  }

  it should "evaluate negative sum" in {
    val target = BiFunction(MinusOne, One, Sum)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber.zero)
  }

  // ============================================================================
  // BiFunction Tests - Evaluation (Product)
  // NOTE done (#478). Every test below names the expression under test `target`, as the tests above
  // do, so that a reader can find the subject without reading the assertion first; inputs and
  // intermediate results keep names that say what they are (`x`, `inner`, `simplified`, `expected`).
  // Seven tests are left alone because they have two subjects rather than one and `target` could
  // only name half of each: the four BiFunction equality tests, "have consistent hashCode",
  // "evaluate product with minus one", and the two identities in "preserve mathematical identities".
  // ============================================================================

  behavior of "BiFunction - Evaluation (Product)"

  it should "evaluate product correctly" in {
    val target = BiFunction(Two, Two, Product)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber(4))
  }

  it should "evaluate product with zero" in {
    val target = BiFunction(Two, Zero, Product)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber.zero)
  }

  it should "evaluate product with one" in {
    val target = BiFunction(Two, One, Product)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber.two)
  }

  it should "evaluate product with minus one" in {
    val prodNeg1 = BiFunction(Two, MinusOne, Product)
    prodNeg1.evaluate(pureNumberContext) shouldBe Some(WholeNumber(-2))
    val prodNeg2 = BiFunction(MinusOne, Two, Product)
    prodNeg2.evaluate(pureNumberContext) shouldBe Some(WholeNumber(-2))
  }

  // ============================================================================
  // BiFunction Tests - Evaluation (Power)
  // ============================================================================

  behavior of "BiFunction - Evaluation (Power)"

  it should "evaluate power correctly" in {
    val target = BiFunction(Two, Two, Power)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber(4))
  }

  it should "evaluate power with zero exponent" in {
    val target = BiFunction(Two, Zero, Power)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber.one)
  }

  it should "evaluate power with one exponent" in {
    val target = BiFunction(Two, One, Power)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber.two)
  }

  it should "evaluate negative power" in {
    val target = BiFunction(Two, MinusOne, Power)
    target.evaluate(pureNumberContext) shouldBe Some(RationalNumber.half)
  }

  // ============================================================================
  // BiFunction Tests - Simplification (Sum)
  // ============================================================================

  behavior of "BiFunction - Simplification (Sum)"

  it should "simplify x + 0 to x" in {
    val target = BiFunction(EulerMascheroni, Zero, Sum)
    target.simplify shouldBe EulerMascheroni
  }

  it should "simplify 0 + x to x" in {
    val target = BiFunction(Zero, Pi, Sum)
    target.simplify shouldBe Pi
  }

  it should "simplify x + x to 2*x for transcendental" in {
    val x = EulerMascheroni
    val target = BiFunction(x, x, Sum)
    val simplified = target.simplify
    simplified shouldBe a[BiFunction]
    simplified.asInstanceOf[BiFunction].f shouldBe Product
    simplified.asInstanceOf[BiFunction].a shouldBe x
    simplified.asInstanceOf[BiFunction].b shouldBe Two
  }

  it should "evaluate (named) constant sum completely" in {
    val target = BiFunction(Two, Two, Sum)
    target.materialize shouldBe WholeNumber(4)
    target.simplify shouldBe Literal(4)
  }

  it should "evaluate (unnamed) constant sum completely" in {
    val target = BiFunction(Literal(WholeNumber(2)), Literal(3), Sum)
    target.materialize shouldBe WholeNumber(5)
    target.simplify shouldBe Literal(5)
  }

  // ============================================================================
  // BiFunction Tests - Simplification (Product)
  // ============================================================================

  behavior of "BiFunction - Simplification (Product)"

  it should "simplify x * 0 to 0" in {
    val target = BiFunction(Pi, Zero, Product)
    target.simplify shouldBe Zero
  }

  it should "simplify 0 * x to 0" in {
    val target = BiFunction(Zero, EulerMascheroni, Product)
    target.simplify shouldBe Zero
  }

  it should "simplify x * 1 to x" in {
    val target = BiFunction(Pi, One, Product)
    target.simplify shouldBe Pi
  }

  it should "simplify 1 * x to x" in {
    val target = BiFunction(One, EulerMascheroni, Product)
    target.simplify shouldBe EulerMascheroni
  }

  it should "simplify x * (-1) to -x" in {
    val target = BiFunction(Pi, MinusOne, Product)
    val actual = target.simplify
    val expected = UniFunction(Pi, Negate)
    actual shouldBe expected
  }

  it should "simplify -x to -x" in {
    val target = UniFunction(Pi, Negate)
    target.simplify shouldBe UniFunction(Pi, Negate)
  }

  it should "simplify (-1) * x to -x" in {
    val target = BiFunction(MinusOne, EulerMascheroni, Product)
    val simplified = target.simplify
    simplified shouldBe a[UniFunction]
    simplified.asInstanceOf[UniFunction].f shouldBe Negate
    simplified.asInstanceOf[UniFunction].x shouldBe EulerMascheroni
  }

  it should "simplify x * x to x² for transcendental" in {
    val x = Pi
    val target = BiFunction(x, x, Product)
    val simplified = target.simplify
    simplified shouldBe a[BiFunction]
    val bf = simplified.asInstanceOf[BiFunction]
    bf.f shouldBe Power
    bf.a shouldBe x
    bf.b shouldBe Two
  }

  it should "evaluate constant product completely" in {
    val target = BiFunction(Two, Literal(WholeNumber(3)), Product)
    target.simplify shouldBe Literal(6)
  }

  it should "combine powers of same base" in {
    val x = Root.phi
    val x2 = BiFunction(x, Two, Power)
    val x3 = BiFunction(x, Two plus One, Power)
    val target = BiFunction(x2, x3, Product)
    val simplified = target.simplify
    simplified shouldBe a[BiFunction]
    simplified shouldBe (x + 1) * ((x + 1) * x)
  }

  // ============================================================================
  // BiFunction Tests - Simplification (Power)
  // ============================================================================

  behavior of "BiFunction - Simplification (Power)"

  it should "simplify x^0 to 1" in {
    val target = BiFunction(Pi, Zero, Power)
    target.simplify shouldBe One
  }

  it should "simplify x^1 to x" in {
    val target = BiFunction(EulerMascheroni, One, Power)
    target.simplify shouldBe EulerMascheroni
  }

  it should "simplify x^(-1) to reciprocal" in {
    val target = BiFunction(Pi, MinusOne, Power)
    val simplified = target.simplify
    simplified shouldBe a[UniFunction]
    val uf = simplified.asInstanceOf[UniFunction]
    uf.f shouldBe Reciprocal
    uf.x shouldBe Pi
  }

  it should "simplify (x^a)^b to x^(a*b) for root" in {
    val x = Root.phi
    val inner = BiFunction(x, Two, Power)
    val target = BiFunction(inner, Two, Power)
    val simplified = target.simplify
    simplified shouldBe a[BiFunction]
    // Should be phi^4
    val bf = simplified.asInstanceOf[BiFunction]
    bf.f shouldBe Power
    bf.a shouldBe Root.phi + 1
    bf.b shouldBe Literal(2)
  }

  it should "evaluate constant power completely" in {
    val target = BiFunction(Two, Two plus One, Power)
    target.simplify shouldBe Literal(8)
  }

  it should "simplify φ^2 using golden ratio identity" in {
    val target = BiFunction(Root.phi, Two, Power)
    val simplified = target.simplify
    // Should simplify using φ² = φ + 1
    simplified should not be target
    simplified shouldBe a[BiFunction]
  }

  it should "simplify e^(iπ) to -1 (Euler's identity)" in {
    val target = BiFunction(E, BiFunction(I, Pi, Product), Power)
    target.simplify shouldBe MinusOne
  }

  it should "simplify e^(πi) to -1 (Euler's identity, reversed)" in {
    val target = BiFunction(E, BiFunction(Pi, I, Product), Power)
    target.simplify shouldBe MinusOne
  }

  it should "simplify x^(log_x(y)) to y" in {
    val logExpr = BiFunction(Pi, E, Log) // log_e(π) = ln(π)
    val target = BiFunction(E, logExpr, Power)
    target.simplify shouldBe Pi
  }
  
  // ============================================================================
  // BiFunction Tests - Simplification (Log)
  // ============================================================================

  behavior of "BiFunction - Simplification (Log)"

  it should "simplify log_x(1) to 0" in {
    val target = BiFunction(One, Pi, Log)
    target.simplify shouldBe Zero
  }

  it should "simplify log_x(x) to 1" in {
    val target = BiFunction(Pi, Pi, Log)
    target.simplify shouldBe One
  }

  it should "simplify log_e(x) to ln(x)" in {
    val target = BiFunction(EulerMascheroni, E, Log)
    val simplified = target.simplify
    simplified shouldBe a[UniFunction]
    val uf = simplified.asInstanceOf[UniFunction]
    uf.f shouldBe Ln
    uf.x shouldBe EulerMascheroni
  }

  // ============================================================================
  // BiFunction Tests - Equality
  // ============================================================================

  behavior of "BiFunction - Equality"

  it should "be equal for same operands and function" in {
    val bi1 = BiFunction(One, Two, Sum)
    val bi2 = BiFunction(One, Two, Sum)
    bi1 shouldBe bi2
  }

  it should "be equal for commutative operations with swapped operands" in {
    val bi1 = BiFunction(One, Two, Sum)
    val bi2 = BiFunction(Two, One, Sum)
    bi1 shouldBe bi2 // Sum is commutative

    val prod1 = BiFunction(One, Two, Product)
    val prod2 = BiFunction(Two, One, Product)
    prod1 shouldBe prod2 // Product is commutative
  }

  it should "not be equal for non-commutative operations with swapped operands" in {
    val pow1 = BiFunction(One, Two, Power)
    val pow2 = BiFunction(Two, One, Power)
    pow1 should not be pow2 // Power is not commutative
  }

  it should "not be equal for different functions" in {
    val sum = BiFunction(One, Two, Sum)
    val prod = BiFunction(One, Two, Product)
    sum should not be prod
  }

  it should "have consistent hashCode" in {
    val bi1 = BiFunction(One, Two, Sum)
    val bi2 = BiFunction(One, Two, Sum)
    bi1.hashCode shouldBe bi2.hashCode
  }

  // ============================================================================
  // Aggregate Tests - Basic Properties
  // ============================================================================

  behavior of "Aggregate - Basic Properties"

  it should "render correctly" in {
    val target = Aggregate.total(One, 1)
    target.toString shouldBe "Aggregate{+,1,1}"
    target.render shouldBe "2"
    target.materialize.render shouldBe "2"
  }

  it should "test simplifyOperands" in {
    val target = Aggregate.total(Two * MinusOne, Two + One, MinusOne * 5, WholeNumber.two)
    target.operandsMatcher(target) shouldBe Expression.em.Match(Aggregate.total(-2, 3, -5, 2))
  }

  it should "not be atomic" in {
    val target = Aggregate.total(One, Two, Two plus One)
    target.isAtomic shouldBe false
  }

  it should "have correct depth" in {
    val target = Aggregate.total(One, Two, Two plus One)
    target.depth shouldBe 3 // 1 + max depth of terms
  }

  it should "provide terms correctly" in {
    val target = Aggregate.total(One, Two, Two plus One)
    target.terms.length shouldBe 3
  }

  it should "be exact when all operands are exact" in {
    val target = Aggregate.total(One, Two, Two plus One)
    target.isExact shouldBe true
  }

  it should "not be exact when any operand is fuzzy" in {
    val target = Aggregate.total(One, Two, pi)
    target.isExact shouldBe false
  }

  // ============================================================================
  // Aggregate Tests - Construction
  // ============================================================================

  behavior of "Aggregate - Construction"

  it should "create sum aggregate" in {
    val target = Aggregate.total(One, Two, Two plus One)
    target.function shouldBe Sum
    target.xs.length shouldBe 3
  }

  it should "create product aggregate" in {
    val target = Aggregate.product(One, Two, Two plus One)
    target.function shouldBe Product
    target.xs.length shouldBe 3
  }

  it should "create empty aggregate" in {
    val target = Aggregate.empty(Sum)
    target.xs shouldBe empty
  }

  it should "throw exception for create with empty sequence" in {
    an[IllegalArgumentException] should be thrownBy Aggregate.create(Sum, Seq.empty)
  }

  // ============================================================================
  // Aggregate Tests - Evaluation
  // ============================================================================

  behavior of "Aggregate - Evaluation"

  it should "evaluate sum correctly" in {
    val target = Aggregate.total(One, Two, Two)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber(5))
  }

  it should "evaluate product correctly" in {
    val target = Aggregate.product(Two, Two, Two)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber(8))
  }

  it should "handle identity elements in sum" in {
    val target = Aggregate.total(Zero, Two, Zero)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber.two)
  }

  it should "handle identity elements in product" in {
    val target = Aggregate.product(One, Two, One)
    target.evaluate(pureNumberContext) shouldBe Some(WholeNumber.two)
  }

  // ============================================================================
  // Aggregate Tests - Manipulation
  // ============================================================================

  behavior of "Aggregate - Manipulation"

  it should "add expression to aggregate" in {
    val target = Aggregate.total(One, Two)
    val newAgg = target.append(Two plus One)
    newAgg.xs.length shouldBe 3
  }

  it should "add multiple expressions to aggregate" in {
    val target = Aggregate.total(One, Two)
    val newAgg = target.appendAll(Seq(Two plus One, Two * Two))
    newAgg.xs.length shouldBe 4
  }

  // ============================================================================
  // Aggregate Tests - Angle Handling
  // ============================================================================

  behavior of "Aggregate - Angle Handling"

  it should "detect angles in sequence" in {
    val angle = Literal(Angle.pi)
    val target = Seq(One, angle, Two)
    Aggregate.hasAngles(target) shouldBe true
  }

  it should "detect absence of angles" in {
    val target = Seq(One, Two, Two plus One)
    Aggregate.hasAngles(target) shouldBe false
  }

  it should "detect reciprocal angles" in {
    val angle = Literal(Angle.pi)
    val recAngle = UniFunction(angle, Reciprocal)
    val target = Seq(One, recAngle, Two)
    Aggregate.hasReciprocalAngles(target) shouldBe true
  }

  it should "process angles correctly" in {
    val angle = Literal(Angle.pi)
    val target = Seq(One, angle, Two)
    val processed = Aggregate.getAnglesEtc(target)
    // Should expand angle into coefficient and π
    processed.length should be > target.length
  }

  behavior of "protection"

  it should "protect 2 * 𝛑 from evaluation" in {
    val target = BiFunction(Two, Pi, Product)
    target.simplify shouldBe target
  }
  it should "not protect 1 + 2 from evaluation" in {
    val target = BiFunction(One, Two, Sum)
    target.simplify shouldBe Literal(3)
  }

  // ============================================================================
  // Aggregate Tests - Simplification
  // ============================================================================

  behavior of "Aggregate - Simplification"

  it should "combine constant terms in sum" in {
    val target = Aggregate.total(One, Two, Two)
    // Should combine to 5
    target.simplify shouldBe Literal(5)
  }

  it should "combine constant terms in product" in {
    val target = Aggregate.product(Two, Two, Two)
    // Should combine to 8
    target.simplify shouldBe Literal(8)
  }

  it should "preserve symbolic terms in sum" in {
    val target = Aggregate.total(Pi, EulerMascheroni, E)
    // Should remain as aggregate or simplified aggregate
    target.simplify shouldBe an[Aggregate]
  }

  // ============================================================================
  // CompositeExpression Common Object Tests
  // ============================================================================

  behavior of "CompositeExpression object"

  it should "create single element as expression" in {
    val target = CompositeExpression(Sum, Seq(One))
    target shouldBe One
  }

  it should "create two elements as BiFunction" in {
    val target = CompositeExpression(Sum, Seq(One, Two))
    target shouldBe a[BiFunction]
  }

  it should "create multiple elements as Aggregate" in {
    val target = CompositeExpression(Sum, Seq(One, Two, Two plus One))
    target shouldBe an[Aggregate]
  }

  it should "build with the function it is given, not always Sum (#458)" in {
    CompositeExpression(Product, Seq(One, Two)) shouldBe BiFunction(One, Two, Product)
    CompositeExpression(Product, Seq(One, Two, Pi)) shouldBe Aggregate(Product, Seq(One, Two, Pi))
  }

  it should "throw exception for empty sequence" in {
    an[IllegalArgumentException] should be thrownBy CompositeExpression(Sum, Seq.empty)
  }

  // ============================================================================
  // Integration Tests
  // ============================================================================

  behavior of "CompositeExpression - Integration"

  it should "simplify complex nested expression with constants" in {
    // (1 + 2) * 3
    val inner = BiFunction(One, Two, Sum)
    val target = BiFunction(inner, Two plus One, Product)
    target.simplify shouldBe Literal(9)
  }

  it should "simplify ((x^2)^3) correctly for constants" in {
    val inner = BiFunction(Two, Two, Power)
    val target = BiFunction(inner, Two plus One, Power)
    // Should be 2^6 = 64
    target.simplify shouldBe Literal(64)
  }

  it should "simplify nested powers for transcendentals" in {
    val x = Root.phi
    val inner = BiFunction(x, Two, Power)
    val target = BiFunction(inner, Two, Power)
    // Should be phi^4 (symbolic)
    target.simplify shouldBe a[BiFunction]
  }

  it should "handle mixed exact and fuzzy operations" in {
    val fuzzy = Real(2.0, Some(AbsoluteFuzz(0.1, Box)))
    val target: BiFunction = BiFunction(fuzzy, Two, Product)
    target.isExact shouldBe false
    target.evaluate(pureNumberContext) should be(empty)
    // NOTE #479's CONSIDER asked for an absolute fuzz here, and #680 has since answered that:
    // a multiplication is performed, and stated, in RELATIVE space, so relative is right and the
    // CONSIDER was not. An earlier version of this NOTE agreed with the CONSIDER; it was wrong on
    // the style and right on the magnitude, which is the half that survived.
    //
    // 2.0 +- 0.1 is 5% relative; multiplying by an exact 2 leaves the relative fuzz alone; so the
    // answer is RelativeFuzz(0.05), i.e. an absolute 0.2 at a value of 4. This gave
    // RelativeFuzz(0.1) -- twice as wide -- and the coincidence that hid it is that the input's
    // ABSOLUTE 0.1 reappeared verbatim as the result's RELATIVE 0.1.
    //
    // NOTE the cause was NOT in any multiply, and the NOTE here used to say it was: `Real.times`
    // gave the right answer all along (`Real(2 +- 0.1) * Real(2)` is RelativeFuzz(0.05), asserted
    // in RealSpec). The product never ran. `simplify` rewrote `x * 2` to `x ^ 2` through
    // `BiFunction(a, b, Product) if a == b`, because an `Expression`'s `==` is
    // `value === that.value` and `Number.eqv` compared the two values with both fuzzes discarded,
    // so the fuzzy 2.0 was equal to the exact Two. Squaring doubles a relative fuzz: 0.05 twice
    // over is the 0.1 that was observed, and the value 4 was right only because x's nominal
    // value happens to be 2. The test below guards the rewrite as well as the arithmetic.
    target.simplify match {
      case BiFunction(_, _, Product) => succeed
      case other => fail(s"x * 2 must not simplify to a power (#479): $other")
    }
    target.materialize shouldBe Real(4.0, Some(RelativeFuzz(0.05, Box)))
  }

  // NOTE this is the equality underneath the rewrite above, asserted where it bites, and it is
  // the whole of the division #724 settled: `==` compares the REPRESENTATION and `===` the
  // QUANTITY. The fuzzy literal differs from `Two` on both counts; the exact one differs only on
  // the representation, `Two` holding a `WholeNumber`. The last line is #479's own guard: it is a
  // MIXED pair, so it goes to `Number.eqv` and not to the `(Real, Real)` case #704 fixed.
  it should "separate representation from quantity for a literal and a constant (#479, #724)" in {
    val fuzzy = Literal(Real(2.0, Some(AbsoluteFuzz(0.1, Box))))
    val exact = Literal(Real(Rational(2)))
    (fuzzy == Two) shouldBe false
    (Two == fuzzy) shouldBe false
    (exact == Two) shouldBe false
    Eq[Expression].eqv(exact, Two) shouldBe true
    Eq[Expression].eqv(fuzzy, Two) shouldBe false
  }

  it should "preserve mathematical identities through simplification" in {
    // exp(ln(x)) = x
    val inner = UniFunction(EulerMascheroni, Ln)
    val outer = UniFunction(inner, Exp)
    val simplified = outer.simplify
    // Should simplify back to EulerMascheroni
    simplified.materialize shouldBe Real.𝛾

    // ln(exp(x)) = x
    val inner2 = UniFunction(EulerMascheroni, Exp)
    val outer2 = UniFunction(inner2, Ln)
    outer2.simplify.materialize shouldBe Real.𝛾
  }

}