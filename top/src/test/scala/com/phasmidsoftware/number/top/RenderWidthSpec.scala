package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.eager.{Eager, RationalNumber, Real}
import com.phasmidsoftware.number.core.inner.{Gaussian, Rational, RelativeFuzz}
import com.phasmidsoftware.number.expression.expr.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * `Renderable.render(width, decimal)`: a value in at most `width` characters, for a table (#950).
  * Each expected value is DERIVED from the rules in its scaladoc.
  */
class RenderWidthSpec extends AnyFlatSpec with should.Matchers {

  behavior of "render(width)"

  private val third = Real(Rational(1, 3))

  it should "use the value's own rendering where it fits" in {
    // DERIVED: 1/97 has a period of 96, too long for 20, so its approximate rendering is used: 1/97 to 16
    // significant digits, 0.01030927835051546≈, 20 characters.
    Real(Rational(1, 97)).render(20) shouldBe "0.01030927835051546≈"
    Real(Rational(0)).render(1) shouldBe "0"
  }

  it should "keep as many digits as fit, and mark a decimal that is not the value" in {
    // DERIVED: 1/97 = 0.0103092…; 0.01031* is 8 characters, four significant digits; 0.010309* would be 9.
    Real(Rational(1, 97)).render(8) shouldBe "0.01031*"
    Real(Rational(-2, 7)).render(6) shouldBe "-0.29*"
  }

  it should "allow a symbolic rendering only when asked" in {
    // DERIVED: ⅓𝛑 is two characters, though 𝛑 is two UTF-16 units.
    (Pi / 3).render(2, decimal = false) shouldBe "⅓𝛑"
    // DERIVED: π/3 = 1.0471975511965976; to six digits 1.04720, the trailing zero kept as the mark's place.
    (Pi / 3).render(8) shouldBe "1.04720*"
    third.render(4, decimal = false) shouldBe "⅓"
  }

  it should "go scientific when that keeps more digits, and stay positional when it doesn't" in {
    // DERIVED: positionally, 123456789 rounded is ambiguous in its trailing zeros, so to 2 digits it is 1.2*E+08.
    Real(Rational(123456789)).render(8) shouldBe "1.2*E+08"
    // DERIVED: 1.234567E-10 to four digits, half-even: 1.235*E-10; positionally it needs 13 characters at least.
    Real(Rational(1234567, BigInt(10).pow(16))).render(10) shouldBe "1.235*E-10"
    // DERIVED: 12345.678* has a Box of 0.0005, so three places at most. Its own rendering, 1.2345678*E+04, is 14
    // characters, where positionally the same eight digits take 10.
    Eager("12345.678*").render(10) shouldBe "12345.678*"
  }

  it should "show a fuzzy value to no more places than its fuzz allows" in {
    // DERIVED: 9.81* is ±0.005, two places; in 4 characters, one place: 9.8*.
    Eager("9.81*").render(4) shouldBe "9.8*"
    // DERIVED: σ = 1.5E-15, so the Box of the same σ has half-width 2.6E-15, and markedPlaces is 14: four digits
    // at the exponent -11. 6.67430(15)E-11 is 15 characters.
    Eager("6.67430(15)E-11").render(10) shouldBe "6.674*E-11"
    Eager("6.67430(15)E-11").render(15) shouldBe "6.67430(15)E-11"
  }

  it should "state a Gaussian fuzz to one or two digits before marking it (#1073)" in {
    // DERIVED: σ = 0.005, one digit, so its own rendering is 9.810(5), 8 characters (#1082). The star, 9.8*, claims
    // a half-width of 0.05, and σ√3 = 0.0087 allows only one place.
    Eager("9.810(5)").render(10) shouldBe "9.810(5)"
    Eager("9.810(5)").render(8) shouldBe "9.810(5)"
    Eager("9.810(5)").render(7) shouldBe "9.8*"
    // DERIVED: σ = 1.2E-6; to two digits 3.1415927(12), 13 characters; to one, 3.141593(1), 11.
    Eager("3.1415927(12)").render(12) shouldBe "3.141593(1)"
    // DERIVED: the Foucault pendulum's length, σ = 0.61% of 67.6514577348514 = 0.41267; to two digits 67.65(41),
    // to one 67.7(4). Its own rendering, 67.6514577348514±0.61%, is 22 characters.
    val pendulum = Real(Rational(BigInt("676514577348514"), BigInt("10000000000000")), Some(RelativeFuzz(0.0061, Gaussian)))()
    pendulum.render(20) shouldBe "67.65(41)"
    pendulum.render(8) shouldBe "67.7(4)"
    // DERIVED: σ = 0.096 to one digit is 0.1, which carries into the next place: 0.1(1), not 0.10(10).
    Eager("0.096(96)").render(6) shouldBe "0.1(1)"
    // DERIVED: an exact value and a Box are not stated: ⅓ is its exact decimal (#1079), and 9.81* is unchanged.
    third.render(8) shouldBe "0.<3>"
    Eager("9.81*").render(8) shouldBe "9.81*"
  }

  it should "write an exact rational as its exact decimal where that fits (#1079)" in {
    // DERIVED: 22/7 = 3.142857 142857…, period 6; 5/12 = 0.41666…, period 1 after two places.
    Real(Rational(22, 7)).render(20) shouldBe "3.<142857>"
    RationalNumber(Rational(22, 7)).render(20) shouldBe "3.<142857>"
    RationalNumber(Rational(5, 12)).render(20) shouldBe "0.41<6>"
    third.render(20) shouldBe "0.<3>"
    RationalNumber(Rational(5, 4)).render(20) shouldBe "1.25"
    // DERIVED: 3.<142857> is 10 characters; in 8 it is approximate, 3.142857142857143 to six digits.
    RationalNumber(Rational(22, 7)).render(8) shouldBe "3.14286*"
    // DERIVED: symbolic rendering is unchanged.
    RationalNumber(Rational(22, 7)).render(20, decimal = false) shouldBe "22/7"
  }

  it should "fill the width with hash signs when nothing fits" in {
    // DERIVED: the shortest form, -1.*E+30, is 8 characters.
    Real(Rational(-12) * Rational(BigInt(10).pow(29))).render(3) shouldBe "###"
  }

  it should "insist on a positive width" in {
    an[IllegalArgumentException] should be thrownBy third.render(0)
  }
}
