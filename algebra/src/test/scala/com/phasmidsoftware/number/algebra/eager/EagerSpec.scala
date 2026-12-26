/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.core.FuzzyEq.~=
import com.phasmidsoftware.number.algebra.eager.Angle.𝛑
import com.phasmidsoftware.number.algebra.eager.WholeNumber.convIntWholeNumber
import com.phasmidsoftware.number.algebra.eager.{Angle, Eager, Functional, NaturalExponential, RationalNumber, Real, WholeNumber}
import com.phasmidsoftware.number.algebra.util.AlgebraException
import com.phasmidsoftware.number.core.numerical.ComplexCartesian
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class EagerSpec extends AnyFlatSpec with should.Matchers {

  behavior of "~="

  it should "~= Real/Real" in {
    val x: Eager = Real(1.0)
    val y: Eager = Real(1.0)
    x == y shouldBe true
    x.~=(y) shouldBe true
  }
  it should "~= Angle/Angle" in {
    val x: Eager = Angle(Real(1.0))
    val y: Eager = Angle(Real(1.0))
    x == y shouldBe true
    x.~=(y) shouldBe true
  }
  it should "~= WholeNumber/WholeNumber" in {
    val x: Eager = WholeNumber(1)
    val y: Eager = WholeNumber(1)
    x == y shouldBe true
    x.~=(y) shouldBe true
  }
  it should "~= RationalNumber/RationalNumber" in {
    val x: Eager = RationalNumber(1)
    val y: Eager = RationalNumber(1)
    x == y shouldBe true
    x.~=(y) shouldBe true
  }
  it should "~= RationalNumber/WholeNumber" in {
    val x: Eager = RationalNumber(1)
    val y: Eager = WholeNumber(1)
    x == y shouldBe false
    x.~=(y) shouldBe true
  }
  it should "~= Functional/Functional" in {
    val x: Functional = NaturalExponential(1)
    val y: Functional = NaturalExponential(1)
    x == y shouldBe true
    x.~=(y) shouldBe true
  }
  it should "~= Real/WholeNumber" in {
    val x: Eager = Real(1)
    val y: Eager = WholeNumber(1)
    x == y shouldBe false
    x.~=(y) shouldBe true
  }
  it should "~= Real/RationalNumber" in {
    val x: Eager = Real(1)
    val y: Eager = RationalNumber(1)
    x == y shouldBe false
    x.~=(y) shouldBe true
  }
  it should "~= RationalNumber/Real" in {
    val y: Eager = Real(1)
    val x: Eager = RationalNumber(1)
    x == y shouldBe false
    x.~=(y) shouldBe true
  }
  it should "~= Real/Functional (1)" in {
    val x: Eager = Real(scala.math.Pi)
    val y: Eager = Angle(Real(1.0))
    x == y shouldBe false
    x.~=(y) shouldBe true
  }
  it should "~= Real/Functional (2)" in {
    val x: Eager = Real(math.E)
    val y: Eager = NaturalExponential(1)
    x == y shouldBe false
    x.~=(y) shouldBe true
  }
  it should "~= Functional/Real" in {
    val y: Eager = Real(scala.math.Pi)
    val x: Eager = Angle(Real(1.0))
    x == y shouldBe false
    x.~=(y) shouldBe true
  }
  it should "~= Functional/WholeNumber" in {
    val x: Eager = Angle(Real(1.0 / math.Pi))
    val y: Eager = WholeNumber(1)
    x == y shouldBe false
    x.~=(y) shouldBe true
  }
  it should "~= WholeNumber/Functional" in {
    val y: Eager = Angle(Real(1.0 / math.Pi))
    val x: Eager = WholeNumber(1)
    x == y shouldBe false
    x.~=(y) shouldBe true
  }

  behavior of "HasImaginary"
  it should "work for i" in {
    Eager.i match {
      case HasImaginary(IsUnity(x)) =>
        x.isExact shouldBe true
      case _ =>
        fail("should be HasImaginary")
    }
  }
  it should "work for 2i" in {
    Eager.imaginary(2) match {
      case HasImaginary(x) =>
        x.isExact shouldBe true
        x should ===(WholeNumber(2))
      case _ =>
        fail("should be HasImaginary")
    }
  }
  it should "work for 2.i" in {
    import Eager.IntToImaginary
    val y = 2.i // to give 2i
    y match {
      case HasImaginary(x) =>
        x.isExact shouldBe true
        x should ===(WholeNumber(2))
      case _ =>
        fail("should be HasImaginary")
    }
  }
  it should "not work for -2i" in {
    an[AlgebraException] should be thrownBy (Eager.imaginary(-2))
  }
  it should "not provide an exact value i𝛑" in {
    Eager.imaginary(𝛑) match {
      case HasImaginary(x) =>
        x.isExact shouldBe false
        x.toDouble shouldBe math.Pi +- 1E-8
      case _ =>
        fail("should be HasImaginary")
    }
  }

  behavior of "asComplex"
  it should "work for i" in {
    Eager.i.asComplex shouldBe Some(Complex(ComplexCartesian(0, 1)))
  }
  it should "work for i𝛑" in {
    val inversePower = Eager.imaginary(𝛑)
    val asComplex = inversePower.asComplex
    asComplex.isDefined shouldBe true
    asComplex.get.complex.isSame(ComplexCartesian(0, math.Pi)) shouldBe true
  }
  it should "work for 2i" in {
    Eager.imaginary(2).asComplex shouldBe Some(Complex(ComplexCartesian(0, 2)))
  }

  // NOTE a commented-out block of fourteen tests headed `behavior of "SUM"` was deleted here
  // in #677. Uncommented, thirteen of the fourteen were character-for-character the live `~=`
  // table at the top of this same file, and the fourteenth was that table's first test with its
  // two assertions replaced by a doubly-commented `x.sum(y) shouldBe true`. So it was a copy of
  // the table, made to be rewritten against a `sum` method, and then abandoned: `Eager` has no
  // `sum`, and nothing in any main source does. Nothing was being checked that is not checked
  // above, which is the same shape as `core/.../mill/ShuntingYardParserSpec`.

  behavior of "Eager from degrees, percentages and binary logarithms (#940)"

  it should "make an Angle from degrees" in {
    // DERIVED: 30° is π/6.
    Eager("30°") shouldBe Angle.degrees(30)
    Eager("30°") should matchPattern { case a: Angle if a.degrees => }
  }

  it should "make a percentage from a percent" in {
    // DERIVED: 50% is 1/2, and 12.5% is 1/8.
    Eager("50%") shouldBe RationalNumber.percentage(com.phasmidsoftware.number.core.inner.Rational(50))
    Eager("50%") should matchPattern { case r: RationalNumber if r.percentage && r.r == com.phasmidsoftware.number.core.inner.Rational.half => }
    Real("50%").value shouldBe com.phasmidsoftware.number.core.inner.Rational.half
    Real("12.5%").value shouldBe com.phasmidsoftware.number.core.inner.Rational(1, 8)
  }

  it should "make a fuzzy percent its plain value, since a Real cannot be a percentage" in {
    // DERIVED: 50.0(1)% is 0.500(1).
    Eager("50.0(1)%") should matchPattern { case r: Real if r.fuzz.isDefined && math.abs(r.asDouble - 0.5) < 1E-12 => }
  }

  it should "make a BinaryExponential from a Log2 number" in {
    Structure.createStructure(com.phasmidsoftware.number.core.inner.Value.fromInt(3), com.phasmidsoftware.number.core.inner.Log2, None) shouldBe BinaryExponential(WholeNumber(3))
  }

  behavior of "renderInStyle and toLatexInStyle (#1024)"

  import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Rational}
  import com.phasmidsoftware.number.core.inner.RationalStyle.{Auto, Decimal, Fraction}

  it should "render a RationalNumber in each style, from an Eager" in {
    // DERIVED: 22/7 = 3.<142857>; 1/8 = 0.125.
    val piApprox: Eager = RationalNumber(Rational(22, 7))
    piApprox.renderInStyle(Fraction) shouldBe "22/7"
    piApprox.renderInStyle(Decimal) shouldBe "3.<142857>"
    piApprox.renderInStyle(Auto) shouldBe "22/7"
    piApprox.renderInStyle(Auto, fractionWidth = 3) shouldBe "3.<142857>"
    val eighth: Eager = RationalNumber(Rational(1, 8))
    eighth.renderInStyle(Fraction) shouldBe "⅛"
    eighth.renderInStyle(Fraction, vulgar = false) shouldBe "1/8"
    eighth.renderInStyle(Decimal, vulgar = false) shouldBe "0.125"
  }

  it should "write the LaTeX in the same style" in {
    val piApprox: Eager = RationalNumber(Rational(22, 7))
    piApprox.toLatexInStyle(Fraction) shouldBe "\\tfrac{22}{7}"
    piApprox.toLatexInStyle(Decimal) shouldBe "3.\\overline{142857}"
    RationalNumber(Rational(-1, 8)).toLatexInStyle(Decimal, vulgar = false) shouldBe "-0.125"
  }

  it should "apply to a Real with no fuzz" in {
    val third: Eager = new Real(Rational(1, 3), None)()
    third.renderInStyle(Decimal, vulgar = false) shouldBe "0.<3>"
    third.renderInStyle(Fraction, vulgar = false) shouldBe "1/3"
    third.toLatexInStyle(Fraction, vulgar = false) shouldBe "\\tfrac{1}{3}"
  }

  it should "leave everything else as render writes it" in {
    val seven: Eager = WholeNumber(7)
    seven.renderInStyle(Decimal) shouldBe "7"
    seven.toLatexInStyle(Fraction) shouldBe "7"
    val percent: Eager = new RationalNumber(Rational(1, 8), percentage = true)()
    percent.renderInStyle(Fraction) shouldBe percent.render
    val named: Eager = new RationalNumber(Rational(22, 7))(Some("piApprox"))
    named.renderInStyle(Decimal) shouldBe "piApprox"
    val fuzzy: Eager = new Real(Rational(1, 3), Some(AbsoluteFuzz(0.01, Box)))()
    fuzzy.renderInStyle(Fraction) shouldBe fuzzy.render
  }
}
