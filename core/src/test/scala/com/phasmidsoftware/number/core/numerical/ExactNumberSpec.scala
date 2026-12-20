/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.Fuzziness.oneSigma
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Euler, NatLog, PureNumber, Radian, Rational, Representation, SquareRoot, Value}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.annotation.nowarn

class ExactNumberSpec extends AnyFlatSpec with should.Matchers {

  behavior of "ExactNumber"
  it should "isProbablyZero" in {
    FuzzyNumber.zero.isProbablyZero() shouldBe true
    FuzzyNumber("0.00100").isProbablyZero() shouldBe false
  }
  it should "isSame" in {
    FuzzyNumber.one.isSame(FuzzyNumber.one, oneSigma) shouldBe true
    FuzzyNumber.one.isSame(RealField(FuzzyNumber.one), oneSigma) shouldBe true
    FuzzyNumber.one.isSame(FuzzyNumber(2), oneSigma) shouldBe false
    // NOTE the second half of the ExactNumber case: two numbers with DIFFERENT representations
    // are still the same number when their difference is zero.
    FuzzyNumber(0, Radian, None).isSame(FuzzyNumber.zero, oneSigma) shouldBe true
  }
  // NOTE #665. These three had empty bodies, so they ran nothing and passed. They are filled in
  // here rather than in their own change because they are exactly the three questions the defect
  // was about: an exact value of 1E-400 was reported as NOT zero by `isZero`, `compare` and
  // `signum`, and as EQUAL to zero by `==`. The other empty bodies in this spec are a separate
  // matter.
  private val tiny: FuzzyNumber = FuzzyNumber(Rational(1, BigInt(10).pow(400)))

  it should "signum" in {
    tiny.signum shouldBe 1
    tiny.makeNegative.signum shouldBe -1
    FuzzyNumber.zero.signum shouldBe 0
  }
  it should "compare" in {
    tiny.compare(FuzzyNumber.zero) shouldBe 1
    tiny.makeNegative.compare(FuzzyNumber.zero) shouldBe -1
    FuzzyNumber.zero.compare(FuzzyNumber.zero) shouldBe 0
  }
  it should "isZero" in {
    tiny.isZero shouldBe false
    tiny.makeNegative.isZero shouldBe false
    FuzzyNumber.zero.isZero shouldBe true
  }
  // NOTE this is the defect itself (#665): `==` disagreed with all three of the above, because
  // `ExactNumber.equals` goes by way of `Value.isEqual`, which negated one operand, added the
  // other and asked `Value.isZero` of the sum -- and that asked a `Double`, where 1E-400
  // underflows to 0.0. The consequence followed from the stable-identifier pattern
  // `case (Number.zero, _)` in `Number.multiply`, which matches by `equals`.
  it should "not compare equal to zero just because it underflows a Double" in {
    tiny.maybeNominalDouble shouldBe Some(0.0) // ASIDE this is what the old implementation was consulting
    tiny == FuzzyNumber.zero shouldBe false
    FuzzyNumber.zero == tiny shouldBe false
  }
  it should "not collapse an exactly representable product to zero" in {
    val product = tiny.multiply(RealField(FuzzyNumber(2)))
    product.isZero shouldBe false
    product shouldBe RealField(FuzzyNumber(Rational(2, BigInt(10).pow(400))))
  }
  it should "isExact" in {
    FuzzyNumber.one.isExact shouldBe true
    tiny.isExact shouldBe true
    // NOTE pi is exact AS A RADIAN. Scaling it to a PureNumber is what loses the exactitude.
    FuzzyNumber.pi.isExact shouldBe true
    FuzzyNumber.pi.scale(PureNumber).isExact shouldBe false
    FuzzyNumber("1.00*").isExact shouldBe false
  }
  it should "doAdd" in {
    FuzzyNumber.one.doAdd(FuzzyNumber(2)) shouldBe FuzzyNumber(3)
    FuzzyNumber(Rational.half).doAdd(FuzzyNumber(Rational.half)) shouldBe FuzzyNumber.one
    FuzzyNumber.one.doAdd(FuzzyNumber(-1)) shouldBe FuzzyNumber.zero
    // NOTE doAdd goes straight to GeneralNumber.plus, so it never sees the special cases in
    // Number.plus(Field). That is why it stayed right throughout #665, in both orders.
    tiny.doAdd(FuzzyNumber.zero).isZero shouldBe false
    FuzzyNumber.zero.doAdd(tiny).isZero shouldBe false
  }
  it should "scale" in {
    FuzzyNumber.one.scale(PureNumber) shouldBe FuzzyNumber.one
    // NOTE scaling across representations is where an exact number stops being exact.
    val pure = FuzzyNumber.pi.scale(PureNumber)
    pure.isExact shouldBe false
    pure.maybeNominalDouble shouldBe Some(Math.PI)
    FuzzyNumber(2, Radian).scale(PureNumber).maybeNominalDouble shouldBe Some(2 * Math.PI)
  }
  it should "doPower" in {
    FuzzyNumber(2).doPower(FuzzyNumber(3)) shouldBe FuzzyNumber(8)
    FuzzyNumber(2).doPower(FuzzyNumber.zero) shouldBe FuzzyNumber.one
    FuzzyNumber(2).doPower(FuzzyNumber(-1)) shouldBe FuzzyNumber(Rational.half)
  }
  it should "representation" in {
    // NOTE the member is `rep`; there is no method called `representation` on a Number, although
    // the deprecation message on `factor` says there is. `maybeRep` wraps the same value.
    FuzzyNumber.one.rep shouldBe PureNumber
    FuzzyNumber.pi.rep shouldBe Radian
    FuzzyNumber.e.rep shouldBe NatLog
    FuzzyNumber.one.maybeRep shouldBe Some(PureNumber)
    FuzzyNumber(2, Radian, None).rep shouldBe Radian
  }
  it should "render" in {
    FuzzyNumber.pi.render shouldBe "\uD835\uDED1"
    FuzzyNumber.pi.makeNegative.render shouldBe "-\uD835\uDED1"
  }
  it should "make" in {
    val one = FuzzyNumber(1)
    one.make(Value.fromInt(2), PureNumber) shouldBe FuzzyNumber(2)
    one.make(Value.fromInt(1), Radian) shouldBe FuzzyNumber.pi
    one.make(2.0, PureNumber, None) shouldBe FuzzyNumber(2)
    // NOTE an ExactNumber cannot carry fuzz, so asking it for some gives back a FuzzyNumber.
    one.make(Some(AbsoluteFuzz(0.5, Box))) should matchPattern { case FuzzyNumber(_, _, Some(_)) => }
    one.make(2.0, PureNumber, Some(AbsoluteFuzz(0.5, Box))) should matchPattern { case FuzzyNumber(_, _, Some(_)) => }
  }
  it should "doMultiply" in {
    FuzzyNumber(6).doMultiply(FuzzyNumber(7)) shouldBe FuzzyNumber(42)
    FuzzyNumber(Rational.half).doMultiply(FuzzyNumber(2)) shouldBe FuzzyNumber.one
    // NOTE like doAdd, this skips the (Number.zero, _) case in Number.multiply(Field), which is
    // the case that collapsed an exactly representable product while #665 was live.
    tiny.doMultiply(FuzzyNumber(2)) shouldBe FuzzyNumber(Rational(2, BigInt(10).pow(400)))
  }
  it should "simplify" in {
    FuzzyNumber(0, NatLog, None).simplify shouldBe FuzzyNumber.one
    // NOTE Euler's identity, applied by the simplifier rather than by the expression layer.
    FuzzyNumber(1, Euler, None).simplify shouldBe FuzzyNumber(-1)
    FuzzyNumber(Value.fromRational(Rational.half), Euler, None).simplify shouldBe FuzzyNumber.i
    FuzzyNumber(4, SquareRoot, None).simplify shouldBe FuzzyNumber(2)
    // ... and a root that does not come out stays as it is.
    FuzzyNumber(5, SquareRoot, None).simplify shouldBe FuzzyNumber(5, SquareRoot, None)
    FuzzyNumber.one.simplify shouldBe FuzzyNumber.one
  }
  it should "nominalValue" in {
    FuzzyNumber.one.nominalValue shouldBe Right(1)
    FuzzyNumber(Rational.half).nominalValue shouldBe Left(Right(Rational.half))
    FuzzyNumber(Value.fromDouble(Some(0.5)), PureNumber, None).nominalValue shouldBe Left(Left(Some(0.5)))
    tiny.nominalValue shouldBe Left(Right(Rational(1, BigInt(10).pow(400))))
  }
  it should "apply" in {
    FuzzyNumber(2) shouldBe FuzzyNumber(Value.fromInt(2), PureNumber, None)
    FuzzyNumber(2, Radian, None) shouldBe FuzzyNumber(Value.fromInt(2), Radian, None)
    // NOTE apply(Int) defaults the representation to PureNumber, so these are NOT the same number.
    FuzzyNumber(2) should not be FuzzyNumber(2, Radian, None)
  }

  // NOTE the deprecated names kept through 1.14.x (#330, #823), used here and nowhere else in the library.
  @nowarn("cat=deprecation")
  private def deprecatedExact: Seq[FuzzyNumber] =
    Seq(ExactNumber(2), ExactNumber(2, Radian), ExactNumber(Rational.half), ExactNumber(Value.fromInt(3), SquareRoot), Number(5), Number.pi)

  @nowarn("cat=deprecation")
  private def deprecatedMatch(x: FuzzyNumber): Option[(Value, Representation)] = x match {
    case ExactNumber(v, r) => Some(v -> r)
    case _ => None
  }

  it should "keep the deprecated ExactNumber and Number working (#330, #823)" in {
    deprecatedExact shouldBe Seq(FuzzyNumber(2), FuzzyNumber(2, Radian), FuzzyNumber(Value.fromRational(Rational.half), PureNumber, None),
      FuzzyNumber(Value.fromInt(3), SquareRoot, None), FuzzyNumber(5), FuzzyNumber.pi)
    deprecatedExact.forall(_.isExact) shouldBe true
    // NOTE ExactNumber(Rational) keeps the Rational: it does not specialize, as FuzzyNumber(Rational) does.
    deprecatedExact(2).nominalValue shouldBe Value.fromRational(Rational.half)
    deprecatedMatch(FuzzyNumber(2)) shouldBe Some(Value.fromInt(2) -> PureNumber)
    deprecatedMatch(FuzzyNumber("2.5*")) shouldBe None
  }
  it should "succeed with log" in {
    NoFuzz.log(FuzzyNumber(1), FuzzyNumber(2)) shouldBe Some(FuzzyNumber.zero)
    NoFuzz.log(FuzzyNumber(1024), FuzzyNumber(2)) shouldBe Some(FuzzyNumber(10))
    NoFuzz.log(FuzzyNumber(Value.fromRational(Rational(1024).invert), PureNumber, None), FuzzyNumber(2)) shouldBe Some(FuzzyNumber(-10))
    NoFuzz.log(FuzzyNumber(1000), FuzzyNumber(10)) shouldBe Some(FuzzyNumber(3))
    val thou: FuzzyNumber = FuzzyNumber("0.00100")
    NoFuzz.log(thou, FuzzyNumber(10)) shouldBe Some(FuzzyNumber(-3))
  }
  it should "fail with log" in {
    NoFuzz.log(FuzzyNumber(2), FuzzyNumber.e) shouldBe None
    NoFuzz.log(FuzzyNumber(1024), FuzzyNumber(10)) shouldBe None
  }

  behavior of "FuzzyNumber.log"

  it should "take a base between zero and one (#935)" in {
    val half = FuzzyNumber(Value.fromRational(Rational.half), PureNumber, None)
    // DERIVED: (1/2)^-3 = 8.
    FuzzyNumber(8).log(half) shouldBe FuzzyNumber(-3)
    // Wolfram: Log[1/2, 3] = -1.5849625007211561815
    FuzzyNumber(3).log(half).maybeNominalDouble.get shouldBe -1.5849625007211562 +- 1E-14
  }

  it should "give NaN for a base that is not positive or is one (#935)" in {
    FuzzyNumber(8).log(FuzzyNumber(1)) shouldBe FuzzyNumber.NaN
    FuzzyNumber(8).log(FuzzyNumber.zero) shouldBe FuzzyNumber.NaN
    FuzzyNumber(8).log(FuzzyNumber(-2)) shouldBe FuzzyNumber.NaN
  }

  behavior of "equals and hashCode (#824)"

  private val exactOne = FuzzyNumber(1)
  private val fuzzlessOne = FuzzyNumber(exactOne.nominalValue, PureNumber, None)
  private val exactOneDouble = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, None)

  it should "be symmetric between an ExactNumber and a fuzz-free FuzzyNumber" in {
    exactOne shouldBe fuzzlessOne
    fuzzlessOne shouldBe exactOne
    exactOne.hashCode shouldBe fuzzlessOne.hashCode
  }

  it should "give equal hash codes to equal ExactNumbers held in different Value shapes" in {
    exactOne shouldBe exactOneDouble
    exactOneDouble shouldBe exactOne
    exactOne.hashCode shouldBe exactOneDouble.hashCode
    FuzzyNumber(Value.fromRational(Rational(1, 2)), PureNumber, None) shouldBe FuzzyNumber(Value.fromDouble(Some(0.5)), PureNumber, None)
    FuzzyNumber(Value.fromRational(Rational(1, 2)), PureNumber, None).hashCode shouldBe FuzzyNumber(Value.fromDouble(Some(0.5)), PureNumber, None).hashCode
  }

  it should "not equate a Rational with a Double that only approximates it" in {
    FuzzyNumber(Value.fromRational(Rational(1, 3)), PureNumber, None) should not be FuzzyNumber(Value.fromDouble(Some(1.0 / 3)), PureNumber, None)
  }

  it should "still distinguish representation and fuzz" in {
    FuzzyNumber(1, Radian, None) should not be exactOne
    FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.1, Box))) should not be exactOne
  }

  it should "behave as one element in a Set, whichever is added first" in {
    Set[FuzzyNumber](exactOne, fuzzlessOne, exactOneDouble).size shouldBe 1
    Set[FuzzyNumber](fuzzlessOne, exactOneDouble, exactOne).size shouldBe 1
  }

  // NOTE since #330 an exact number is a FuzzyNumber with no fuzz, which ExactNumber matches.
  it should "come back to ExactNumber after arithmetic on a fuzz-free FuzzyNumber" in {
    fuzzlessOne.doAdd(fuzzlessOne) should matchPattern { case FuzzyNumber(_, _, None) => }
    fuzzlessOne.doMultiply(fuzzlessOne) should matchPattern { case FuzzyNumber(_, _, None) => }
    fuzzlessOne.make(2.5, PureNumber, None) should matchPattern { case FuzzyNumber(_, _, None) => }
  }
}
