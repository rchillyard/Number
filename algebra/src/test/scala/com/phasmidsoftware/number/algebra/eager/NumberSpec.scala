/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.core.FuzzyEq.~=
import com.phasmidsoftware.number.algebra.eager
import com.phasmidsoftware.number.algebra.eager.{Angle, RationalNumber, Real, Scalar, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class NumberSpec extends AnyFlatSpec with Matchers {

  behavior of "Number"

  private val one = Real(1)
  private val two = Real(2)
  private val three = Real(3)
  private val pi: Scalar = Angle.pi

  // An exact number on the left of a Real used to throw (#805).
  it should "add an exact number and a Real in either order (#805)" in {
    val half = Real(0.5)
    val sum: eager.Number = WholeNumber(1) + half
    sum shouldBe half + WholeNumber(1)
    // NOTE 0.5 is exact, so the sum is exact and normalizes to a RationalNumber (#563).
    sum shouldBe RationalNumber(Rational(3, 2)) // DERIVED: 1 + 1/2
    (RationalNumber(Rational.half) + Real.𝛾) shouldBe (Real.𝛾 + RationalNumber(Rational.half))
  }

  it should "subtract a Real from an exact number (#805)" in {
    val half = Real(0.5)
    val difference: eager.Number = WholeNumber(1) - half
    // NOTE 0.5 is exact, so the difference is exact and normalizes to a RationalNumber (#563).
    difference shouldBe RationalNumber(Rational.half) // DERIVED: 1 - 1/2
    (half - WholeNumber(1)) shouldBe RationalNumber(Rational(-1, 2)) // DERIVED: 1/2 - 1
  }

  // Basic arithmetic operations
  it should "perform addition correctly" in {
    val x: Real = one
    val y: Real = two
    val z: eager.Number = 2
    x + y shouldBe three
    y + x shouldBe three
    // NOTE this was x doPlus z, which gave Real(3) (#565). An exact sum normalizes to the exact Number it equals (#563).
    x + z shouldBe WholeNumber(3)
//    val expected2plusPi = Some(Real(5.141592653589793, Some(AbsoluteFuzz(5.02654824574367E-16, Box))))
//    summon[AdditiveCommutativeMonoid[Number]].plus(z, pi) shouldBe expected2plusPi
//    plus(pi, z) shouldBe expected2plusPi
  }

  it should "perform subtraction correctly" in {
    val x = Real(5)
    val y = three
    x + -y shouldBe two
  }

  it should "perform multiplication correctly" in {
    val x = two
    val y = three
    x * y shouldBe Real(6)
  }

  it should "perform division correctly" in {
    val x = Real(6)
    val y = two
    x / y shouldBe Real(3)
  }

  // Comparison operations
  it should "compare numbers correctly" in {
    val x: eager.Number = one
    val y = two
    x < y shouldBe true
    x > y shouldBe false
    x <= y shouldBe true
    x >= y shouldBe false
    x == Real.one shouldBe true
    x <= Real.one shouldBe true
    x >= Real.one shouldBe true
    three.compare(pi) shouldBe -1
    pi.convert(three).map(x => x.compare(three)) shouldBe Some(1)
    x < Real(1.5) shouldBe true
    x > Real(1.5) shouldBe false
  }

  // Conversion operations
  it should "convert to different number types" in {
    val x = Real(5)
    x.convert(Real.zero) shouldBe Some(x)
    (pi.convert(Real.zero).get ~= Real.pi) shouldBe true
    // NOTE that Angle can be converted to Real, but not the other way around.
    x.convert(Angle.zero) shouldBe None
  }

  // NOTE this is the shape that `NumberLawSpec` fails on when `Real` is in its generator: adding
  // across all three representations, where the grouping decides which conversion happens first.
  // While a conversion truncated, the two groupings differed in the 12th digit and the law failed
  // for a reason that had nothing to do with the fuzz model (#707).
  it should "add across representations associatively (#707)" in {
    val a: eager.Number = Real(Rational(1000000000L))
    val b: eager.Number = WholeNumber(BigInt(960618))
    val c: eager.Number = RationalNumber(Rational(-382124, 40895))
    // NOTE every operand is exact, so the sum normalizes to a RationalNumber (#563).
    val expected = RationalNumber(Rational(1000000000L) + Rational(960618) + Rational(-382124, 40895))
    (a + b) + c shouldBe expected
    a + (b + c) shouldBe expected
  }

  it should "isExact" in {
    Real(0.0).isExact shouldBe true // scale 0, so exact (#618)
    Real(0.0, 0.05).isExact shouldBe false
    Real("0").isExact shouldBe true
    Real.zero.isExact shouldBe true
    Angle.zero.isExact shouldBe true
    Real("0.001").isExact shouldBe true
  }

  // Edge cases and special values
  it should "handle zero correctly" in {
    val real = Real("0")
    real.isZero shouldBe true
    Real.zero.isZero shouldBe true
    Angle.zero.isZero shouldBe true
  }

  behavior of "compareExact across exact types (#558)"

  it should "compare equal values of different exact types as equal, without normalizing" in {
    val exactTwo = Real(Rational(2), None)()
    WholeNumber(2).compareExact(RationalNumber(Rational(4, 2))) shouldBe Some(0)
    RationalNumber(Rational(4, 2)).compareExact(WholeNumber(2)) shouldBe Some(0)
    WholeNumber(2).compareExact(exactTwo) shouldBe Some(0)
    exactTwo.compareExact(WholeNumber(2)) shouldBe Some(0)
    RationalNumber(Rational.half).compareExact(Real(Rational.half, None)()) shouldBe Some(0)
    (WholeNumber(2): Number).eqv(exactTwo) shouldBe scala.util.Success(true)
  }

  behavior of "adding Numbers (#557)"

  it should "give the same sum from the monoid as from +, normalized" in {
    val monoid = Number.NumberIsAdditiveCommutativeMonoid
    val half: Number = RationalNumber(Rational.half)
    // DERIVED: 1/2 + 1/2 = 1, which normalizes to a WholeNumber; the monoid gave RationalNumber(1) until 1.15.0.
    val sum = monoid.plus(half, half)
    sum shouldBe a[WholeNumber]
    sum shouldBe WholeNumber(1)
    val pairs: Seq[(Number, Number)] = Seq(
      (WholeNumber(2), WholeNumber(3)),
      (WholeNumber(2), half),
      (half, RationalNumber(Rational(1, 3))),
      (Real(1.5), WholeNumber(2)),
      (half, Real(1.5))
    )
    for ((x, y) <- pairs) monoid.plus(x, y) shouldBe (x + y)
  }
}
