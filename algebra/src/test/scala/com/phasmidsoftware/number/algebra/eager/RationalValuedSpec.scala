/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Rational}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.Success

/**
  * `RationalValued`, the common base of `Real` and `RationalNumber` (#949).
  */
class RationalValuedSpec extends AnyFlatSpec with should.Matchers {

  private val half = RationalNumber(Rational.half)
  private val exactHalf = Real(Rational.half)
  private val fuzzyHalf = Real(Rational.half, Some(AbsoluteFuzz(0.01, Box)))()

  behavior of "RationalValued"

  it should "be the parent of both Real and RationalNumber, but not of WholeNumber" in {
    Seq(half, exactHalf, fuzzyHalf).forall(_.isInstanceOf[RationalValued]) shouldBe true
    WholeNumber(2).isInstanceOf[RationalValued] shouldBe false
  }

  it should "hold the same value in both" in {
    half.value shouldBe Rational.half
    exactHalf.value shouldBe Rational.half
    half.fuzz shouldBe None
    exactHalf.fuzz shouldBe None
    fuzzyHalf.fuzz shouldBe Some(AbsoluteFuzz(0.01, Box))
  }

  it should "give maybeRational only for an exact value (Real.toRational until #949)" in {
    half.maybeRational shouldBe Some(Rational.half)
    exactHalf.maybeRational shouldBe Some(Rational.half)
    fuzzyHalf.maybeRational shouldBe None
  }

  it should "give a Double as maybeDouble only for an exact value, and toDouble always" in {
    half.maybeDouble shouldBe Some(0.5)
    exactHalf.maybeDouble shouldBe Some(0.5)
    fuzzyHalf.maybeDouble shouldBe None
    fuzzyHalf.toDouble shouldBe 0.5
    half.nominalValue shouldBe 0.5
    half.maybeFuzz shouldBe None
  }

  it should "find an exact Real and a RationalNumber of the same value equivalent, but not a fuzzy one" in {
    half.eqv(exactHalf) shouldBe Success(true)
    exactHalf.eqv(half) shouldBe Success(true)
    half.eqv(fuzzyHalf) shouldBe Success(false)
    fuzzyHalf.eqv(half) shouldBe Success(false)
    // NOTE a percentage is the same quantity as the number it marks.
    RationalNumber.percentage(Rational(50)).eqv(half) shouldBe Success(true)
  }

  it should "compare exactly only where both are exact" in {
    // DERIVED: 1/2 < 1, and 1/2 = 1/2.
    half.compareExact(Real(Rational.one)) shouldBe Some(-1)
    exactHalf.compareExact(half) shouldBe Some(0)
    half.compareExact(WholeNumber(1)) shouldBe Some(-1)
    half.compareExact(fuzzyHalf) shouldBe None
    fuzzyHalf.compareExact(half) shouldBe None
  }

  it should "not compare exactly with a value whose Real is only an approximation" in {
    // NOTE pi converts to a Real that is not exact, so an exact comparison has nothing exact to use.
    half.compareExact(Angle.pi) shouldBe None
    exactHalf.compareExact(Angle.pi) shouldBe None
  }
}
