/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import algebra.ring.Field
import com.phasmidsoftware.number.algebra.eager.RationalNumber.rationalNumberIsField
import com.phasmidsoftware.number.algebra.eager.{Number, RationalNumber, Real}
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.inner.Rational.r
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RationalNumberSpec extends AnyFlatSpec with Matchers with AssertionHelpers {

  private val rf: Field[RationalNumber] = summon[Field[RationalNumber]]

  behavior of "RationalNumber"

  import com.phasmidsoftware.number.core.inner.Rational.RationalOps

  it should "apply" in {
    RationalNumber(42) shouldBe RationalNumber(Rational(42))
    RationalNumber(22, 7) shouldBe RationalNumber(Rational(22, 7))
    val r = 22 :/ 7
    RationalNumber(r) shouldBe RationalNumber(Rational(22, 7))
    RationalNumber(r"22/7") shouldBe RationalNumber(Rational(22, 7))
  }
  it should "assertEq" in {
    assertEq(RationalNumber(42), RationalNumber(42))
    assertEq(new RationalNumber(42 :/ 100, true)(), new RationalNumber(42 :/ 100, true)())
    assertEq(RationalNumber(42 :/ 100), new RationalNumber(42 :/ 100, true)())
  }
  it should "render" in {
    RationalNumber(42).render shouldBe "42"
    RationalNumber.percentage(7).render shouldBe "7%"
    RationalNumber.percentage(42).render shouldBe "42%"
    RationalNumber.percentage(r"85/2").render shouldBe "42.5%"
    RationalNumber.percentage(r"171/4").render shouldBe "42.75%"
  }
  it should "toString" in {
    RationalNumber(42).toString shouldBe "RationalNumber(42)"
    RationalNumber(42, true)().toString shouldBe "RationalNumber(42(%))"
  }
  it should "parse" in {
    val maybeTheAnswer: Option[Number] = RationalNumber.parse("42")
    maybeTheAnswer shouldBe Some(RationalNumber(42))
    RationalNumber.parse("84/2") shouldBe Some(RationalNumber(42))
    RationalNumber.parse("14/2%") shouldBe Some(RationalNumber(Rational(7, 100), true)())
    RationalNumber.parse("7%") shouldBe Some(RationalNumber(Rational(7, 100), true)())
  }
  it should "percentage" in {
    RationalNumber.percentage(42) shouldBe RationalNumber(Rational(21, 50), true)()
  }
  // NOTE three commented-out tests stood here until 1.12.0, all written against the `Can.plus`
  // retired in #512. One of them was a defect report nobody filed: it asserted
  // `Angle.pi plus Angle.piBy2 shouldBe Some(-Angle.piBy2)`, which is the correct answer, and the
  // code threw. It now lives in `AngleSpec` as a commutativity regression test.
  //
  // The other two added a `RationalNumber` or a `Real` to an `Angle`, which `+` cannot express:
  // `Can.plus` took any `Structure`, where `+` takes the `U` of `CanAdd[T, U]` and every
  // implementor fixes `U` to its own type. Nothing in production did cross-`Structure` addition,
  // and these two never ran, so nothing is lost here that was working -- but the capability is
  // genuinely narrower, and the givens that would support it (`Convertible[Real, Angle]`,
  // `Convertible[Angle, Real]`) are now unreachable. That is the subject of #509.

  // Basic arithmetic operations
  it should "perform addition correctly" in {
    val x: RationalNumber = RationalNumber(1)
    val y: RationalNumber = RationalNumber(2)
    x + y shouldBe RationalNumber(3)
  }

  it should "perform subtraction correctly" in {
    val x = RationalNumber(5)
    val y = RationalNumber(3)
    x - y shouldBe RationalNumber(2)
  }

  it should "perform multiplication correctly" in {
    val x = RationalNumber(2)
    val y = RationalNumber(3)
    x * y shouldBe RationalNumber(6)
  }

  it should "perform division correctly" in {
    val x = RationalNumber(6)
    val y = RationalNumber(2)
    x / y shouldBe RationalNumber(3)
  }

  it should "perform reciprocal correctly" in {
    val x = RationalNumber(6)
    x.reciprocal shouldBe RationalNumber(Rational(1, 6))
  }

  // Comparison operations
  it should "compare numbers correctly" in {
    val x = RationalNumber(1)
    val y = RationalNumber(2)
    x.compare(y) shouldBe -1
    y.compare(x) shouldBe 1
    x.compare(x) shouldBe 0
  }

  // Conversion operations
  it should "convert to different number types" in {
    val x = RationalNumber(5)
    x.convert(Real.zero) shouldBe Some(Real(5, None))
//    x.convert(Angle.zero) shouldBe None
  }

  // NOTE a `Real` has held a `Rational` since #689, so a `RationalNumber` can be converted to
  // one exactly. This used to go via `r.toDouble` with an explicit fuzz of `None`, so 1/3 arrived
  // as 3333333333333333/10000000000000000 claiming to be exact (#707).
  it should "convert to a Real exactly (#707)" in {
    val x = RationalNumber(Rational(1, 3))
    x.convert(Real.zero) shouldBe Some(Real(Rational(1, 3)))
  }

  // Edge cases and special values
  it should "handle zero correctly" in {
    val x = RationalNumber(0)
    x.isZero shouldBe true
  }

  behavior of "Field[RationalNumber]"

  it should "plus" in {
    rf.plus(-RationalNumber(3, 5), RationalNumber(8, 5)) shouldBe RationalNumber.one
  }
  it should "negate" in {
    rf.negate(RationalNumber(3, 5)) shouldBe RationalNumber(-3, 5)
  }
}
