/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Value._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Specification for Value.
  *
  * CONSIDER flesh this out. (#379)
  */
class ValueSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Value"
  it should "signum" in {
    signum(fromInt(1)) shouldBe 1
    signum(fromInt(0)) shouldBe 0
    signum(fromInt(-1)) shouldBe -1
  }
  it should "isZero" in {
    isZero(fromInt(0)) shouldBe true
    isZero(fromRational(Rational.zero)) shouldBe true
    isZero(fromDouble(Some(0))) shouldBe true
    isZero(fromInt(1)) shouldBe false
    isZero(fromRational(Rational.one)) shouldBe false
    isZero(fromDouble(Some(1))) shouldBe false
  }
  // NOTE #665. These are the cases the old implementation got wrong, and the two it got right
  // by accident and must go on getting right. It asked `maybeDouble(value).contains(0.0)`,
  // which is a `Double` question: anything below the smallest subnormal underflows to 0.0.
  it should "isZero for a Rational too small to be a Double" in {
    val tiny = Rational(1, BigInt(10).pow(400))
    tiny.signum shouldBe 1
    tiny.toDouble shouldBe 0.0 // ASIDE this is why the old implementation said it was zero
    isZero(fromRational(tiny)) shouldBe false
    isZero(fromRational(tiny.negate)) shouldBe false
  }
  it should "not say that NaN or nothing is zero" in {
    // Rational.NaN is 0/0, so its numerator -- and hence its signum -- is zero.
    Rational.NaN.signum shouldBe 0
    isZero(fromRational(Rational.NaN)) shouldBe false
    isZero(fromDouble(Some(Double.NaN))) shouldBe false
    isZero(fromDouble(None)) shouldBe false
  }
  it should "isEqual" in {
    isEqual(fromInt(1), fromInt(1)) shouldBe true
    isEqual(fromInt(1), fromRational(Rational.one)) shouldBe true
    isEqual(fromInt(1), fromDouble(Some(1.0))) shouldBe true
    isEqual(fromInt(1), fromInt(2)) shouldBe false
  }
  it should "maybeDouble" in {
    maybeDouble(fromDouble(Some(0.5))) shouldBe Some(0.5)
    maybeDouble(fromDouble(None)) shouldBe None
  }
  it should "valueToString 1" in {
    valueToString(fromRational(Rational("22/7")), skipOne = false) shouldBe "3.<142857>"
  }
  it should "valueToString 2" in {
    valueToString(fromRational(Rational("1/524287")), skipOne = false) shouldBe "0.000001907352270798245998851773932979456..."
  }
  it should "valueToString 3" in {
    valueToString(fromInt(1), skipOne = true) shouldBe ""
  }
  it should "maybeInt" in {
    maybeInt(fromInt(1)) shouldBe Some(1)
  }
  it should "maybeNominalRational" in {
    maybeRational(fromRational(Rational("1/2"))) shouldBe Some(Rational.half)
  }
  it should "add" in {
    add(fromInt(1), fromInt(2)) shouldBe fromInt(3)
    add(fromRational(1), fromInt(2)) shouldBe fromRational(3)
    add(fromInt(1), fromRational(2)) shouldBe fromRational(3)
    add(fromRational(1), fromRational(2)) shouldBe fromRational(3)
    add(fromDouble(Some(1.0)), fromDouble(Some(2.0))) shouldBe fromDouble(Some(3.0))
  }
  it should "abs" in {

  }
  it should "scaleDouble" in {

  }
}
