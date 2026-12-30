/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, FuzzyNumber}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * An exact complex number made from algebra's own types (#1089).
  */
class ExactComplexSpec extends AnyFlatSpec with should.Matchers {

  private val i: Structure = InversePower(2, -1)
  private val root3: Structure = InversePower(2, 3)
  private val rootMinus3: Structure = InversePower(2, -3)

  private def exact(e: Eager): ExactComplex = ExactComplex.lift(e).get

  behavior of "Surd (the arithmetic of ExactComplex)"

  it should "write a root with a square-free radicand" in {
    // DERIVED: √12 = 2√3, √¾ = ½√3, √(2/3) = √6/3, √4 = 2.
    Surd.root(Rational(12)) shouldBe Some(Surd(Rational.zero, Rational(2), 3))
    Surd.root(Rational(3, 4)) shouldBe Some(Surd(Rational.zero, Rational.half, 3))
    Surd.root(Rational(2, 3)) shouldBe Some(Surd(Rational.zero, Rational(1, 3), 6))
    Surd.root(Rational(4)) shouldBe Some(Surd.rational(Rational(2)))
    Surd.root(Rational(-3)) shouldBe None
  }

  it should "add and multiply in one field, and decline across two" in {
    val a = Surd(Rational.one, Rational.one, 3) // 1 + √3
    val b = Surd(Rational.one, Rational.one.negate, 3) // 1 - √3
    // DERIVED: (1 + √3) + (1 - √3) = 2; (1 + √3)(1 - √3) = 1 - 3 = -2.
    a + b shouldBe Some(Surd.rational(Rational(2)))
    a * b shouldBe Some(Surd.rational(Rational(-2)))
    a + Surd(Rational.zero, Rational.one, 2) shouldBe None
  }

  it should "invert, and know its sign" in {
    // DERIVED: 1/(1 + √3) = (1 - √3)/(1 - 3) = -½ + ½√3, which is positive (√3 > 1).
    val a = Surd(Rational.one, Rational.one, 3)
    val inverse = a.invert.get
    inverse shouldBe Surd(Rational.half.negate, Rational.half, 3)
    inverse.signum shouldBe 1
    // DERIVED: 1 - √3 < 0, and 2 - √3 > 0.
    Surd(Rational.one, Rational.one.negate, 3).signum shouldBe -1
    Surd(Rational(2), Rational.one.negate, 3).signum shouldBe 1
  }

  behavior of "ExactComplex.lift"

  it should "lift an imaginary root, an imaginary quadratic value and a real" in {
    exact(i) shouldBe ExactComplex.i
    exact(rootMinus3).render shouldBe "i√3"
    // NOTE 1 + sqrt(-3) evaluates to a quadratic value with a negative radicand in its offset.
    exact(QuadraticSolution(WholeNumber(1), rootMinus3, 1, false)(None)).render shouldBe "(1+i√3)"
    exact(QuadraticSolution(WholeNumber(1), root3, -1, true)(None)).render shouldBe "(1-i√3)"
    exact(root3).isComplex shouldBe false
    ExactComplex.lift(Real(1.5)) shouldBe None
  }

  it should "lift an exact Cartesian FuzzyComplex, and not a fuzzy one" in {
    exact(FuzzyComplex(ComplexCartesian(1, 2))).render shouldBe "(1+2i)"
    ExactComplex.lift(FuzzyComplex(ComplexCartesian(FuzzyNumber("1.5(1)"), FuzzyNumber(2)))) shouldBe None
  }

  behavior of "ExactComplex arithmetic"

  it should "multiply i by √3 exactly, in either order" in {
    // DERIVED: i·√3 = i√3.
    exact(i).times(exact(root3)).map(_.render) shouldBe Some("i√3")
    exact(root3).times(exact(i)).map(_.render) shouldBe Some("i√3")
    (i: Eager).multiply(root3).map(_.render).get shouldBe "i√3"
    (root3: Eager).multiply(i).map(_.isExact).get shouldBe true
  }

  it should "give a real product as a real value" in {
    // DERIVED: i·√-3 = i·i√3 = -√3; (1 + i√3)(1 - i√3) = 1 + 3 = 4.
    (i: Eager).multiply(rootMinus3).get.render shouldBe "-√3"
    val z = exact(QuadraticSolution(WholeNumber(1), root3, 1, true)(None))
    z.times(z.conjugate).map(_.normalize) shouldBe Some(WholeNumber(4))
  }

  it should "add, subtract and divide exactly" in {
    val z = exact(QuadraticSolution(WholeNumber(1), root3, 1, true)(None)) // 1 + i√3
    // DERIVED: (1 + i√3) + (1 - i√3) = 2; (1 + i√3) - i√3 = 1.
    z.plus(z.conjugate).map(_.normalize) shouldBe Some(WholeNumber(2))
    (z: Eager).subtract(exact(rootMinus3)).get shouldBe WholeNumber(1)
    // DERIVED: 1/(1 + i) = (1 - i)/2; 2i/(1 + i) = 2i(1 - i)/2 = 1 + i.
    val onePlusI = ExactComplex.create(WholeNumber(1), WholeNumber(1)).get
    onePlusI.reciprocal.map(_.render) shouldBe Some("(½-½i)")
    (ExactComplex.create(WholeNumber(0), WholeNumber(2)).get: Eager).divide(onePlusI).get.render shouldBe "(1+i)"
  }

  it should "decline parts in two different fields" in {
    // NOTE i√2 + √3 is exact, since each part is in one field; i√2 + i√3 is not.
    val a = exact(InversePower(2, -2))
    a.plus(exact(root3)).map(_.render) shouldBe Some("(√3+i√2)")
    a.plus(exact(rootMinus3)) shouldBe None
  }

  it should "negate, conjugate and rotate" in {
    val z = ExactComplex.create(WholeNumber(1), InversePower(2, 3)).get
    z.negate.render shouldBe "(-1-i√3)"
    z.conjugate.render shouldBe "(1-i√3)"
    // DERIVED: i(1 + i√3) = -√3 + i.
    z.rotate.render shouldBe "(-√3+i)"
  }

  behavior of "ExactComplex as a value"

  it should "normalize to its real part when it has no imaginary part" in {
    ExactComplex.create(WholeNumber(3), WholeNumber(0)).get.normalize shouldBe WholeNumber(3)
    ExactComplex.i.normalize shouldBe ExactComplex.i
  }

  it should "be exact, and equal only to the same value" in {
    val z = ExactComplex.create(WholeNumber(1), InversePower(2, 3)).get
    z.isExact shouldBe true
    z.eqv(exact(QuadraticSolution(WholeNumber(1), rootMinus3, 1, false)(None))).get shouldBe true
    z.eqv(z.conjugate).get shouldBe false
    z.eqv(WholeNumber(1)).get shouldBe false
  }

  it should "render as the plain grammar reads it" in {
    // NOTE a whole coefficient of a root is written before the i; any other goes under the root.
    ExactComplex.create(WholeNumber(0), InversePower(2, 12)).get.render shouldBe "2i√3"
    ExactComplex.create(RationalNumber(Rational.half), QuadraticSolution(WholeNumber(0), InversePower(2, RationalNumber(Rational(3, 4))), -1, false)(None)).get.render shouldBe "(½-i√¾)"
    ExactComplex.create(WholeNumber(0), RationalNumber(Rational.half)).get.render shouldBe "½i"
    ExactComplex.i.negate.render shouldBe "-i"
  }

  it should "render as LaTeX" in {
    val z: Complex = ExactComplex.create(WholeNumber(1), InversePower(2, 3)).get
    z.toLatex shouldBe "1 + i\\sqrt{3}"
    (ExactComplex.i.negate: Complex).toLatex shouldBe "-i"
  }

  it should "give core's value, exactly where core can hold it" in {
    // NOTE core holds i√3 exactly, as ComplexCartesian(0, √3) (#1089); a negative root it does not.
    exact(rootMinus3).complex.isExact shouldBe true
    exact(rootMinus3).fuzzy should matchPattern { case _: FuzzyComplex => }
  }
}
