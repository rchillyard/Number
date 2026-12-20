package com.phasmidsoftware.number.dimensions.core

import com.phasmidsoftware.number.algebra.eager.{InversePower, RationalNumber}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ConversionFactorSpec extends AnyFlatSpec with Matchers {

  behavior of "ConversionFactor (#942)"

  it should "reduce a root whose radicand is a perfect power" in {
    ConversionFactor(Rational(4), 2) shouldBe ConversionFactor(Rational(2))
    ConversionFactor(Rational(8, 27), 3) shouldBe ConversionFactor(Rational(2, 3))
    // 2^(6/6): DERIVED 64 = 2^6
    ConversionFactor(Rational(64), 6) shouldBe ConversionFactor(Rational(2))
    // 4^(1/6) = 2^(1/3): DERIVED
    ConversionFactor(Rational(4), 6) shouldBe ConversionFactor(Rational(2), 3)
    ConversionFactor(Rational(2), 2).root shouldBe 2
  }

  it should "give equal factors for equal values only" in {
    ConversionFactor(Rational(2), 2) should not be ConversionFactor(Rational(2), 3)
    ConversionFactor(Rational(4), 4) shouldBe ConversionFactor(Rational(2), 2)
    ConversionFactor(Rational(4), 4).hashCode shouldBe ConversionFactor(Rational(2), 2).hashCode
  }

  it should "multiply and divide roots exactly" in {
    val r2 = ConversionFactor(Rational(2), 2)
    (r2 * r2) shouldBe ConversionFactor(Rational(2))
    (r2 / r2) shouldBe ConversionFactor.one
    // √2 · ∛2 = 2^(5/6): DERIVED
    (r2 * ConversionFactor(Rational(2), 3)) shouldBe ConversionFactor(Rational(32), 6)
  }

  it should "raise to a rational power" in {
    val f = ConversionFactor(Rational(381, 1250))
    f.power(Rational.half) shouldBe ConversionFactor(Rational(381, 1250), 2)
    f.power(Rational.half).power(Rational(2)) shouldBe f
    f.power(Rational(-1)) shouldBe ConversionFactor(Rational(1250, 381))
  }

  it should "give an Eager" in {
    ConversionFactor(Rational(3, 4)).toEager shouldBe RationalNumber(3, 4)
    ConversionFactor(Rational(3, 4)).maybeRational shouldBe Some(Rational(3, 4))
    ConversionFactor(Rational(2), 2).toEager shouldBe InversePower(2, RationalNumber(2))
    ConversionFactor(Rational(2), 2).maybeRational shouldBe None
  }

  it should "refuse a radicand that is not positive" in {
    a[IllegalArgumentException] should be thrownBy ConversionFactor(Rational.zero)
    a[IllegalArgumentException] should be thrownBy ConversionFactor(Rational(-1), 3)
  }
}
