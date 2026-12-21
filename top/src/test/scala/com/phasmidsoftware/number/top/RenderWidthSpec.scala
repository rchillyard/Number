package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.eager.{Eager, Real}
import com.phasmidsoftware.number.core.inner.Rational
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
    // DERIVED: approximate is ⅓ to 17 digits, which renders as 0.3333333333333333≈, 18 characters.
    third.render(20) shouldBe "0.3333333333333333≈"
    Real(Rational(0)).render(1) shouldBe "0"
  }

  it should "keep as many digits as fit, and mark a decimal that is not the value" in {
    // DERIVED: 0.33333* is 8 characters; 0.333333* would be 9.
    third.render(8) shouldBe "0.33333*"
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

  it should "fill the width with hash signs when nothing fits" in {
    // DERIVED: the shortest form, -1.*E+30, is 8 characters.
    Real(Rational(-12) * Rational(BigInt(10).pow(29))).render(3) shouldBe "###"
  }

  it should "insist on a positive width" in {
    an[IllegalArgumentException] should be thrownBy third.render(0)
  }
}
