/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{PureNumber, Rational, Value}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class ExactNumberSpec extends AnyFlatSpec with should.Matchers {

  behavior of "ExactNumber"
  it should "isProbablyZero" in {
    Number.zero.isProbablyZero() shouldBe true
    Number("0.00100").isProbablyZero() shouldBe false
  }
  it should "isSame" in {

  }
  // NOTE #665. These three had empty bodies, so they ran nothing and passed. They are filled in
  // here rather than in their own change because they are exactly the three questions the defect
  // was about: an exact value of 1E-400 was reported as NOT zero by `isZero`, `compare` and
  // `signum`, and as EQUAL to zero by `==`. The other empty bodies in this spec are a separate
  // matter.
  private val tiny: Number = Number(Rational(1, BigInt(10).pow(400)))

  it should "signum" in {
    tiny.signum shouldBe 1
    tiny.makeNegative.signum shouldBe -1
    Number.zero.signum shouldBe 0
  }
  it should "compare" in {
    tiny.compare(Number.zero) shouldBe 1
    tiny.makeNegative.compare(Number.zero) shouldBe -1
    Number.zero.compare(Number.zero) shouldBe 0
  }
  it should "isZero" in {
    tiny.isZero shouldBe false
    tiny.makeNegative.isZero shouldBe false
    Number.zero.isZero shouldBe true
  }
  // NOTE this is the defect itself (#665): `==` disagreed with all three of the above, because
  // `ExactNumber.equals` goes by way of `Value.isEqual`, which negated one operand, added the
  // other and asked `Value.isZero` of the sum -- and that asked a `Double`, where 1E-400
  // underflows to 0.0. The consequence followed from the stable-identifier pattern
  // `case (Number.zero, _)` in `Number.multiply`, which matches by `equals`.
  it should "not compare equal to zero just because it underflows a Double" in {
    tiny.maybeNominalDouble shouldBe Some(0.0) // ASIDE this is what the old implementation was consulting
    tiny == Number.zero shouldBe false
    Number.zero == tiny shouldBe false
  }
  it should "not collapse an exactly representable product to zero" in {
    val product = tiny.multiply(Real(Number(2)))
    product.isZero shouldBe false
    product shouldBe Real(Number(Rational(2, BigInt(10).pow(400))))
  }
  it should "isExact" in {

  }
  it should "doAdd" in {

  }
  it should "scale" in {

  }
  it should "doPower" in {

  }
  it should "representation" in {

  }
  it should "render" in {
    Number.pi.render shouldBe "\uD835\uDED1"
    Number.pi.makeNegative.render shouldBe "-\uD835\uDED1"
  }
  it should "make" in {

  }
  it should "doMultiply" in {

  }
  it should "simplify" in {

  }
  it should "nominalValue" in {

  }
  it should "apply" in {

  }
  it should "succeed with log" in {
    ExactNumber.log(ExactNumber(1), ExactNumber(2)) shouldBe Some(Number.zero)
    ExactNumber.log(ExactNumber(1024), ExactNumber(2)) shouldBe Some(Number(10))
    ExactNumber.log(ExactNumber(Value.fromRational(Rational(1024).invert), PureNumber), ExactNumber(2)) shouldBe Some(Number(-10))
    ExactNumber.log(ExactNumber(1000), ExactNumber(10)) shouldBe Some(Number(3))
    val thou: ExactNumber = Number("0.00100").asInstanceOf[ExactNumber]
    ExactNumber.log(thou, ExactNumber(10)) shouldBe Some(Number(-3))
  }
  it should "fail with log" in {
    ExactNumber.log(ExactNumber(2), Number.e.asInstanceOf[ExactNumber]) shouldBe None
    ExactNumber.log(ExactNumber(1024), ExactNumber(10)) shouldBe None
  }
}
