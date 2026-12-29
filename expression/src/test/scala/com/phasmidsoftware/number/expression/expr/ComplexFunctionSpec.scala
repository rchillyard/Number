/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra
import com.phasmidsoftware.number.algebra.eager.{Complex, Eager, ExactComplex, InversePower, RationalNumber, WholeNumber}
import com.phasmidsoftware.number.core.inner.{PureNumber, Rational}
import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, FuzzyNumber}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Tests for sin, cos, sinh, cosh, exp, and log applied to complex arguments.
  *
  * Many of these tests are // pending until complex argument support is verified
  * or implemented in the expression layer.
  *
  * Key identities under test:
  * sin(ix)  =  i·sinh(x)
  * cos(ix)  =  cosh(x)
  * sinh(ix) =  i·sin(x)
  * cosh(ix) =  cos(x)
  * exp(iπ)  = -1         (Euler's identity)
  * log(-1)  =  iπ
  */
class ComplexFunctionSpec extends AnyFlatSpec with should.Matchers {

  // i·π/2 expressed in the expression layer
  private lazy val iPi = BiFunction(I, Pi, Product)
  private lazy val iPiBy2 = BiFunction(I, BiFunction(Pi, Half, Product), Product)

  behavior of "exp for complex arguments"

  it should "evaluate exp(iπ) = -1 (Euler's identity)" in {
    (E ∧ iPi).simplify shouldBe MinusOne
  }

  it should "evaluate exp(iπ/2) = i" in {
    val expression = (E ∧ iPiBy2).simplify
    val materialized = expression.materialize
    // NOTE until 1.16.0 this was the InversePower √-1; an exact imaginary value materializes as an ExactComplex (#1089).
    materialized shouldBe ExactComplex.i
  }

  it should "evaluate exp(i) approximately" in {
    val simplified = (E ∧ I).simplify
    val materialized = simplified.materialize
    materialized shouldBe a[Complex]
    println(materialized)
    val expected = ComplexCartesian(FuzzyNumber("0.5403*"), FuzzyNumber("0.8415*"))
    val c = materialized.asInstanceOf[Complex].complex
    val difference = (c subtract expected).asComplex.asCartesian
    // NOTE these were 0.064 and 0.685, coverages; a threshold confidence is the tail, 1 - coverage (#887).
    difference.real.thresholdConfidence.get shouldBe (0.936 +- 0.005)
    difference.imag.thresholdConfidence.get shouldBe (0.315 +- 0.005)
    c.isSame(expected, 0.05) shouldBe true
    val result: Eager = simplified.fuzzy
    result.toDouble shouldBe (1.0) +- 1e-10
  }

  behavior of "log for complex arguments"

  it should "evaluate log(-1) = iπ" in {
    MinusOne.ln.simplify shouldBe (I * Pi).simplify
  }

  it should "evaluate log(i) = iπ/2" in {
    I.ln.simplify shouldBe (I * Pi * Half).simplify
  }

  // NOTE #740. A real operand with a complex result used to make materialize throw
  // "logic error on ln(-2.0*)": UniFunction.approximationComplex looked for a complex OPERAND.
  // DERIVED: ln(-2) = ln 2 + iπ. Wolfram: N[Log[2], 20] = 0.69314718055994530942
  it should "materialize ln of a negative real to a complex (#740)" in {
    for (x <- Seq(Literal(algebra.eager.Real(-2)), Literal(algebra.eager.Real(-2.0, Some(com.phasmidsoftware.number.core.inner.AbsoluteFuzz(1E-10, com.phasmidsoftware.number.core.inner.Box)))))) {
      val materialized = x.ln.materialize
      materialized shouldBe a[Complex]
      val c = materialized.asInstanceOf[Complex].complex.asCartesian
      // NOTE scale to PureNumber first: the imaginary part is π held as Number(1, Radian), whose
      // nominal value is 1 (the trap of #694).
      c.real.scale(PureNumber).toNominalDouble.get shouldBe 0.6931471805599453 +- 1E-9
      c.imag.scale(PureNumber).toNominalDouble.get shouldBe math.Pi +- 1E-9
    }
  }

  // NOTE #825. ln(i) simplifies to the Aggregate i * 𝛑 * ½, which had no complex approximation,
  // so materialize threw "logic error". DERIVED: ln(i) = iπ/2, π/2 = 1.5707963267948966.
  it should "materialize ln(i) to iπ/2 (#825)" in {
    for (x <- Seq(I.ln, (I * Pi) / Two)) {
      val materialized = x.materialize
      materialized shouldBe a[Complex]
      val c = materialized.asInstanceOf[Complex].complex.asCartesian
      c.real.scale(PureNumber).toNominalDouble.get shouldBe 0.0 +- 1E-12
      c.imag.scale(PureNumber).toNominalDouble.get shouldBe math.Pi / 2 +- 1E-12
    }
  }

  behavior of "rendering a product (#825)"

  it should "render ln(i) as ½i𝛑" in {
    I.ln.render shouldBe "½i𝛑"
    ((I * Pi) / Two).render shouldBe "½i𝛑"
  }

  it should "juxtapose a number, i and 𝛑, in that order" in {
    (Pi / Two).render shouldBe "½𝛑"
    (I * Pi).render shouldBe "i𝛑"
    (Pi * I).render shouldBe "i𝛑"
    (I * Two).render shouldBe "2i"
    Aggregate(Product, Seq(Pi, I, Half)).render shouldBe "½i𝛑"
  }

  it should "put a surd after the number and before i and 𝛑" in {
    val sqrt2 = BiFunction(Two, Half, Power)
    val sqrt3 = BiFunction(Literal(algebra.eager.WholeNumber(3)), Half, Power)
    BiFunction(Pi, sqrt2, Product).render shouldBe "√2𝛑"
    BiFunction(I, sqrt2, Product).render shouldBe "√2i"
    Aggregate(Product, Seq(Pi, I, sqrt3)).render shouldBe "√3i𝛑"
    Aggregate(Product, Seq(Pi, sqrt3, I, Half)).render shouldBe "½√3i𝛑"
    BiFunction(BiFunction(Pi, One, Sum), sqrt2, Product).render shouldBe "√2·(𝛑 + 1)"
    // NOTE render simplifies first, and √2·√3 is √6 since #1068; this was "√2·√3". Roots of different degree stay apart.
    BiFunction(sqrt2, sqrt3, Product).render shouldBe "√6"
    BiFunction(sqrt2, BiFunction(Literal(algebra.eager.WholeNumber(3)), Literal(algebra.eager.RationalNumber(com.phasmidsoftware.number.core.inner.Rational(1, 3))), Power), Product).render shouldBe "√2·∛3"
  }

  it should "treat a cube root as a surd" in {
    val cbrt5 = BiFunction(Literal(algebra.eager.WholeNumber(5)), Literal(algebra.eager.RationalNumber(com.phasmidsoftware.number.core.inner.Rational(1, 3))), Power)
    BiFunction(E, cbrt5, Product).render shouldBe "∛5·e"
    Aggregate(Product, Seq(Pi, cbrt5, Two)).render shouldBe "2∛5𝛑"
  }

  it should "omit a coefficient of 1" in {
    BiFunction(One, Pi, Product).render shouldBe "𝛑"
  }

  it should "join other factors with a middle dot and no parentheses of its own" in {
    BiFunction(BiFunction(Pi, One, Sum), Two, Product).render shouldBe "2·(𝛑 + 1)"
    BiFunction(E, Pi, Product).render shouldBe "𝛑·e"
  }

  it should "parenthesize a product that is the operand of a power, in render and toString" in {
    val x = BiFunction(Two, BiFunction(I, Pi, Product), Power)
    x.render shouldBe "(2 ∧ (i𝛑))"
    x.toString shouldBe "(2 ^ (i𝛑))"
  }

  it should "render a sum in infix, not the brace notation" in {
    Aggregate(Sum, Seq(One, Two, Pi)).render should not include "{"
  }

  it should "leave a real result of a real operand to approximation (#740)" in {
    UniFunction(Literal(algebra.eager.Real(-2)), Exp).approximationComplex(true) shouldBe None
  }

  behavior of "a root times a factor (#830, #834)"

  private def cartesian(x: Expression): (Double, Double) = {
    val c = x.materialize.toField.asComplex.asCartesian
    (c.real.scale(PureNumber).toNominalDouble.get, c.imag.scale(PureNumber).toNominalDouble.get)
  }

  private lazy val root3 = Literal(InversePower(2, WholeNumber(3)))

  // NOTE √3 · i used to fold i into the radicand as √-3, while i · √3 stayed a product (#830).
  // NOTE until 1.16.0 both rendered as √3i, a product that materialized to 1.732…i; the exact value is i√3 (#1089).
  it should "not fold i into a square root, in either order" in {
    BiFunction(root3, I, Product).render shouldBe "i√3"
    BiFunction(I, root3, Product).render shouldBe "i√3"
    BiFunction(root3, I, Product).materialize.isExact shouldBe true
    // DERIVED: √3 = 1.7320508075688772.
    for (x <- Seq(BiFunction(root3, I, Product), BiFunction(I, root3, Product))) {
      val (re, im) = cartesian(x)
      re shouldBe 0.0 +- 1E-12
      im shouldBe 1.7320508075688772 +- 1E-12
    }
  }

  // NOTE √-3 · 𝛑 materialized to NaN: √-3 was not recognized as imaginary, because -3 has no exact root (#830).
  it should "materialize an imaginary root that is not a perfect square" in {
    val x = BiFunction(Literal(InversePower(2, WholeNumber(-3))), Pi, Product)
    // DERIVED: √3·π = 5.441398092702653.
    val (re, im) = cartesian(x)
    re shouldBe 0.0 +- 1E-12
    im shouldBe 5.441398092702653 +- 1E-12
  }

  // NOTE √3 · (−2) used to simplify to √12, dropping the sign of the factor (#834).
  it should "keep the sign of a negative factor of an even root" in {
    val minusTwo = Literal(WholeNumber(-2))
    // DERIVED: −2√3 = −3.4641016151377544.
    for (x <- Seq(BiFunction(root3, minusTwo, Product), BiFunction(minusTwo, root3, Product)))
      cartesian(x)._1 shouldBe -3.4641016151377544 +- 1E-12
  }

  it should "still fold a root of the same degree" in {
    BiFunction(Literal(InversePower(2, WholeNumber(2))), root3, Product).simplify shouldBe Literal(InversePower(2, WholeNumber(6)))
    BiFunction(root3, root3, Product).simplify.render shouldBe "3"
  }

  // NOTE 2 · √3 simplified to √12 and ∛2 · (−2) to ∛−16 until #828.
  it should "keep a coefficient outside a root (#828)" in {
    val half = Literal(RationalNumber(Rational.half))
    val cbrt2 = Literal(InversePower(3, WholeNumber(2)))
    BiFunction(Two, root3, Product).simplify.render shouldBe "2√3"
    BiFunction(root3, Two, Product).simplify.render shouldBe "2√3"
    BiFunction(half, root3, Product).simplify.render shouldBe "½√3"
    BiFunction(half, I, Product).simplify.render shouldBe "½i"
    BiFunction(cbrt2, Literal(WholeNumber(-2)), Product).simplify.render shouldBe "-2∛2"
    // DERIVED: ½√3 = √¾, exact; −2∛2 = −2.5198420997897464.
    BiFunction(half, root3, Product).materialize shouldBe InversePower(2, RationalNumber(Rational(3, 4)))
    cartesian(BiFunction(cbrt2, Literal(WholeNumber(-2)), Product))._1 shouldBe -2.5198420997897464 +- 1E-12
  }

  it should "combine two roots of the same degree in a product, so that 2·√3·√3 is the exact 6 (#828)" in {
    BiFunction(BiFunction(Two, root3, Product), root3, Product).simplify.render shouldBe "6"
    BiFunction(BiFunction(Two, root3, Product), root3, Product).materialize shouldBe WholeNumber(6)
  }

  behavior of "sin for complex arguments"

  it should "evaluate sin(i) = i·sinh(1)" in {
    val p = Expression.matchSimpler
    p(I.sin).get shouldBe (I * UniFunction(One, Sinh))
  }

  it should "satisfy sin(ix) = i·sinh(x)" in {
    val x = Two
    val result = Expression.matchSimpler(UniFunction(BiFunction(I, x, Product), Sine))
    result.get shouldBe I * UniFunction(x, Sinh)
  }

  it should "evaluate sin(1 + i) approximately" in {
    // sin(1+i) ≈ 1.2985 + 0.6350i
    val exp: Expression = UniFunction(One + I, Sine)
    System.err.println(Expression.simplifyExpand(exp))
    val z = One + I
    val result = UniFunction(z, Sine).materialize
    result shouldBe a[Complex]
    result.asInstanceOf[Complex].complex.isSame(ComplexCartesian(FuzzyNumber("1.29845[90]"), FuzzyNumber("0.635*"))) shouldBe true
  }

  behavior of "cos for complex arguments"

  it should "evaluate cos(i) = cosh(1)" in {
    val result = I.cos
    val materialized = result.materialize
    materialized.fuzzy.toDouble shouldBe Math.cosh(1.0) +- 1e-4
    result.fuzzy.toDouble shouldBe Math.cosh(1.0) +- 1e-10
  }

  it should "satisfy cos(ix) = cosh(x)" in {
    val x = Two
    val lhs = (I * x).cos
    val rhs = x.cosh
    lhs.simplify shouldBe rhs.simplify
  }

  it should "evaluate cos(1 + i) approximately" in {
    val z = One + I
    val materialized = z.cos.materialize
    materialized shouldBe a[Complex]
    materialized.asInstanceOf[Complex].complex.isSame(ComplexCartesian("0.83373(50)", "-0.98889(50)")) shouldBe true
  }

  behavior of "sinh for complex arguments"

  it should "evaluate sinh(iπ/2) = i" in {
    // sinh(iπ/2) = i·sin(π/2) = i
    val result = iPiBy2.sinh.simplify
    result shouldBe I
  }

  it should "evaluate sinh(iπ) = 0" in {
    val result = iPi.sinh.simplify
    result shouldBe Zero
  }

  it should "satisfy sinh(ix) = i·sin(x)" in {
    val x = Two
    val result = Expression.matchSimpler(UniFunction(BiFunction(I, x, Product), Sinh))
    result.get shouldBe I * UniFunction(x, Sine)
  }

  it should "evaluate sinh(1 + i) approximately" in {
    val z = One + I
    val materialized = z.sinh.materialize
    materialized shouldBe a[Complex]
    val complex = materialized.asInstanceOf[Complex].complex
    // DERIVED: sinh(1+i) = sinh(1)·cos(1) + i·cosh(1)·sin(1)
    complex.isSame(ComplexCartesian(FuzzyNumber(0.6349639147847361), FuzzyNumber(1.2984575814159773))) shouldBe true
    // NOTE the result is good to about 1E-15, so a value rounded to four places is not the same (#604).
    // This test used to compare with 0.6350(20) and 1.2985(20), a tolerance wide enough to absorb that rounding.
    complex.isSame(ComplexCartesian(FuzzyNumber(0.6350), FuzzyNumber(1.2985))) shouldBe false
  }

  behavior of "cosh for complex arguments"

  it should "evaluate cosh(iπ) = -1" in {
    val result = iPi.cosh.simplify
    result shouldBe MinusOne
  }

  it should "evaluate cosh(iπ/2) = 0" in {
    val result = iPiBy2.cosh.simplify
    result shouldBe Zero
  }

  it should "satisfy cosh(ix) = cos(x)" in {
    val x = Two
    val result = Expression.matchSimpler(UniFunction(BiFunction(I, x, Product), Cosh))
    result.get shouldBe UniFunction(x, Cosine)
  }

  it should "evaluate cosh(1 + i) approximately" in {
    val z = One + I
    val materialized = z.cosh.materialize
    materialized shouldBe a[Complex]
    val complex = materialized.asInstanceOf[Complex].complex
    // DERIVED: cosh(1+i) = cosh(1)·cos(1) + i·sinh(1)·sin(1)
    complex.isSame(ComplexCartesian(FuzzyNumber(0.833730025131149), FuzzyNumber(0.9888977057628651))) shouldBe true
    // NOTE the result is good to about 1E-15, so a value rounded to four places is not the same (#604).
    // This test used to compare with 0.8337(20) and 0.9889(20), a tolerance wide enough to absorb that rounding.
    complex.isSame(ComplexCartesian(FuzzyNumber(0.8337), FuzzyNumber(0.9889))) shouldBe false
  }

  behavior of "cross-checks between circular and hyperbolic functions"

  it should "satisfy sin²(z) + cos²(z) = 1 for z = 1 + i" in {
    val z = One + I
    val s = z.sin
    val c = z.cos
    val ss = s * s
    val cc = c * c
    (ss + cc).simplify shouldBe One
  }

  it should "satisfy cosh²(z) - sinh²(z) = 1 for z = 1 + i" in {
    val z = One + I
    val c = z.cosh
    val s = z.sinh
    import Expression.ExpressionOps
    val cc = BiFunction(c, Two, Power)
    val ss = BiFunction(s, Two, Power)
    (cc - ss).simplify shouldBe One
  }
}