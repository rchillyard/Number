/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Gaussian, PureNumber, Radian, Rational, Value}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Tests of GeneralNumber members that had none (#336, #338).
  */
class GeneralNumberSpec extends AnyFlatSpec with Matchers {

  behavior of "toBigDecimal"

  // DERIVED: a whole number, and a terminating rational, are exact decimals.
  it should "give the decimal of a whole number and of a terminating rational" in {
    FuzzyNumber(Value.fromInt(3), PureNumber, None).toBigDecimal shouldBe Some(BigDecimal(3))
    FuzzyNumber(Value.fromRational(Rational(1, 2)), PureNumber, None).toBigDecimal shouldBe Some(BigDecimal("0.5"))
    FuzzyNumber(Value.fromRational(Rational(-7, 4)), PureNumber, None).toBigDecimal shouldBe Some(BigDecimal("-1.75"))
  }

  // DERIVED: 1/3 has no terminating expansion, so there is no exact BigDecimal.
  it should "give None for a rational whose expansion does not terminate" in {
    FuzzyNumber(Value.fromRational(Rational(1, 3)), PureNumber, None).toBigDecimal shouldBe None
  }

  it should "give the decimal of a Double, and None for no value" in {
    FuzzyNumber(Value.fromDouble(Some(math.Pi)), PureNumber, None).toBigDecimal shouldBe Some(BigDecimal(math.Pi))
    FuzzyNumber(Value.fromDouble(None), PureNumber, None).toBigDecimal shouldBe None
  }

  behavior of "make(Double, Representation)"

  // DERIVED: make replaces the value and the representation, and keeps the fuzz (#338).
  it should "keep the fuzz of a FuzzyNumber" in {
    val fuzz = Some(AbsoluteFuzz(0.1, Gaussian))
    val n = FuzzyNumber(Value.fromInt(1), PureNumber, fuzz)
    n.make(2.5, Radian) shouldBe FuzzyNumber(Value.fromDouble(Some(2.5)), Radian, fuzz)
  }

  it should "keep an ExactNumber exact, without specializing" in {
    val n = FuzzyNumber(Value.fromInt(1), PureNumber, None)
    n.make(2.5, Radian) shouldBe FuzzyNumber(Value.fromDouble(Some(2.5)), Radian, None)
  }
}
