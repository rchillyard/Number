/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.Fuzziness.oneSigma
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Euler, NatLog, PureNumber, Radian, Rational, SquareRoot, Value}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class ExactNumberSpec extends AnyFlatSpec with should.Matchers {

  behavior of "ExactNumber"
  it should "isProbablyZero" in {
    Number.zero.isProbablyZero() shouldBe true
    Number("0.00100").isProbablyZero() shouldBe false
  }
  it should "isSame" in {
    Number.one.isSame(Number.one, oneSigma) shouldBe true
    Number.one.isSame(RealField(Number.one), oneSigma) shouldBe true
    Number.one.isSame(Number(2), oneSigma) shouldBe false
    // NOTE the second half of the ExactNumber case: two numbers with DIFFERENT representations
    // are still the same number when their difference is zero.
    ExactNumber(0, Radian).isSame(Number.zero, oneSigma) shouldBe true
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
    val product = tiny.multiply(RealField(Number(2)))
    product.isZero shouldBe false
    product shouldBe RealField(Number(Rational(2, BigInt(10).pow(400))))
  }
  it should "isExact" in {
    Number.one.isExact shouldBe true
    tiny.isExact shouldBe true
    // NOTE pi is exact AS A RADIAN. Scaling it to a PureNumber is what loses the exactitude.
    Number.pi.isExact shouldBe true
    Number.pi.scale(PureNumber).isExact shouldBe false
    Number("1.00*").isExact shouldBe false
  }
  it should "doAdd" in {
    Number.one.doAdd(Number(2)) shouldBe Number(3)
    Number(Rational.half).doAdd(Number(Rational.half)) shouldBe Number.one
    Number.one.doAdd(Number(-1)) shouldBe Number.zero
    // NOTE doAdd goes straight to GeneralNumber.plus, so it never sees the special cases in
    // Number.plus(Field). That is why it stayed right throughout #665, in both orders.
    tiny.doAdd(Number.zero).isZero shouldBe false
    Number.zero.doAdd(tiny).isZero shouldBe false
  }
  it should "scale" in {
    Number.one.scale(PureNumber) shouldBe Number.one
    // NOTE scaling across representations is where an exact number stops being exact.
    val pure = Number.pi.scale(PureNumber)
    pure.isExact shouldBe false
    pure.maybeNominalDouble shouldBe Some(Math.PI)
    Number(2, Radian).scale(PureNumber).maybeNominalDouble shouldBe Some(2 * Math.PI)
  }
  it should "doPower" in {
    Number(2).doPower(Number(3)) shouldBe Number(8)
    Number(2).doPower(Number.zero) shouldBe Number.one
    Number(2).doPower(Number(-1)) shouldBe Number(Rational.half)
  }
  it should "representation" in {
    // NOTE the member is `rep`; there is no method called `representation` on a Number, although
    // the deprecation message on `factor` says there is. `maybeRep` wraps the same value.
    Number.one.rep shouldBe PureNumber
    Number.pi.rep shouldBe Radian
    Number.e.rep shouldBe NatLog
    Number.one.maybeRep shouldBe Some(PureNumber)
    ExactNumber(2, Radian).rep shouldBe Radian
  }
  it should "render" in {
    Number.pi.render shouldBe "\uD835\uDED1"
    Number.pi.makeNegative.render shouldBe "-\uD835\uDED1"
  }
  it should "make" in {
    val one = ExactNumber(1)
    one.make(Value.fromInt(2), PureNumber) shouldBe Number(2)
    one.make(Value.fromInt(1), Radian) shouldBe Number.pi
    one.make(2.0, PureNumber, None) shouldBe Number(2)
    // NOTE an ExactNumber cannot carry fuzz, so asking it for some gives back a FuzzyNumber.
    one.make(Some(AbsoluteFuzz(0.5, Box))) should matchPattern { case FuzzyNumber(_, _, Some(_)) => }
    one.make(2.0, PureNumber, Some(AbsoluteFuzz(0.5, Box))) should matchPattern { case FuzzyNumber(_, _, Some(_)) => }
  }
  it should "doMultiply" in {
    Number(6).doMultiply(Number(7)) shouldBe Number(42)
    Number(Rational.half).doMultiply(Number(2)) shouldBe Number.one
    // NOTE like doAdd, this skips the (Number.zero, _) case in Number.multiply(Field), which is
    // the case that collapsed an exactly representable product while #665 was live.
    tiny.doMultiply(Number(2)) shouldBe Number(Rational(2, BigInt(10).pow(400)))
  }
  it should "simplify" in {
    ExactNumber(0, NatLog).simplify shouldBe Number.one
    // NOTE Euler's identity, applied by the simplifier rather than by the expression layer.
    ExactNumber(1, Euler).simplify shouldBe Number(-1)
    ExactNumber(Value.fromRational(Rational.half), Euler).simplify shouldBe Number.i
    ExactNumber(4, SquareRoot).simplify shouldBe Number(2)
    // ... and a root that does not come out stays as it is.
    ExactNumber(5, SquareRoot).simplify shouldBe ExactNumber(5, SquareRoot)
    Number.one.simplify shouldBe Number.one
  }
  it should "nominalValue" in {
    Number.one.nominalValue shouldBe Right(1)
    Number(Rational.half).nominalValue shouldBe Left(Right(Rational.half))
    ExactNumber(Value.fromDouble(Some(0.5)), PureNumber).nominalValue shouldBe Left(Left(Some(0.5)))
    tiny.nominalValue shouldBe Left(Right(Rational(1, BigInt(10).pow(400))))
  }
  it should "apply" in {
    ExactNumber(2) shouldBe ExactNumber(Value.fromInt(2), PureNumber)
    ExactNumber(2, Radian) shouldBe ExactNumber(Value.fromInt(2), Radian)
    ExactNumber(Rational.half) shouldBe ExactNumber(Value.fromRational(Rational.half), PureNumber)
    // NOTE apply(Int) defaults the representation to PureNumber, so these are NOT the same number.
    ExactNumber(2) should not be ExactNumber(2, Radian)
  }
  it should "succeed with log" in {
    ExactNumber.log(ExactNumber(1), ExactNumber(2)) shouldBe Some(Number.zero)
    ExactNumber.log(ExactNumber(1024), ExactNumber(2)) shouldBe Some(Number(10))
    ExactNumber.log(ExactNumber(Value.fromRational(Rational(1024).invert), PureNumber), ExactNumber(2)) shouldBe Some(Number(-10))
    ExactNumber.log(ExactNumber(1000), ExactNumber(10)) shouldBe Some(Number(3))
    val thou: Number = Number("0.00100")
    ExactNumber.log(thou, ExactNumber(10)) shouldBe Some(Number(-3))
  }
  it should "fail with log" in {
    ExactNumber.log(ExactNumber(2), Number.e) shouldBe None
    ExactNumber.log(ExactNumber(1024), ExactNumber(10)) shouldBe None
  }

  behavior of "equals and hashCode (#824)"

  private val exactOne = ExactNumber(1)
  private val fuzzlessOne = FuzzyNumber(exactOne.nominalValue, PureNumber, None)
  private val exactOneDouble = ExactNumber(Value.fromDouble(Some(1.0)), PureNumber)

  it should "be symmetric between an ExactNumber and a fuzz-free FuzzyNumber" in {
    exactOne shouldBe fuzzlessOne
    fuzzlessOne shouldBe exactOne
    exactOne.hashCode shouldBe fuzzlessOne.hashCode
  }

  it should "give equal hash codes to equal ExactNumbers held in different Value shapes" in {
    exactOne shouldBe exactOneDouble
    exactOneDouble shouldBe exactOne
    exactOne.hashCode shouldBe exactOneDouble.hashCode
    ExactNumber(Rational(1, 2)) shouldBe ExactNumber(Value.fromDouble(Some(0.5)), PureNumber)
    ExactNumber(Rational(1, 2)).hashCode shouldBe ExactNumber(Value.fromDouble(Some(0.5)), PureNumber).hashCode
  }

  it should "not equate a Rational with a Double that only approximates it" in {
    ExactNumber(Rational(1, 3)) should not be ExactNumber(Value.fromDouble(Some(1.0 / 3)), PureNumber)
  }

  it should "still distinguish representation and fuzz" in {
    ExactNumber(1, Radian) should not be exactOne
    FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.1, Box))) should not be exactOne
  }

  it should "behave as one element in a Set, whichever is added first" in {
    Set[Number](exactOne, fuzzlessOne, exactOneDouble).size shouldBe 1
    Set[Number](fuzzlessOne, exactOneDouble, exactOne).size shouldBe 1
  }

  // NOTE since #330 an exact number is a FuzzyNumber with no fuzz, which ExactNumber matches.
  it should "come back to ExactNumber after arithmetic on a fuzz-free FuzzyNumber" in {
    fuzzlessOne.doAdd(fuzzlessOne) should matchPattern { case ExactNumber(_, _) => }
    fuzzlessOne.doMultiply(fuzzlessOne) should matchPattern { case ExactNumber(_, _) => }
    fuzzlessOne.make(2.5, PureNumber, None) should matchPattern { case ExactNumber(_, _) => }
  }
}
