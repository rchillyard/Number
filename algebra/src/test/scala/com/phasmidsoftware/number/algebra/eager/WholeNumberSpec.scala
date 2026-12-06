/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import algebra.ring.CommutativeRing
import cats.Show
import com.phasmidsoftware.number.algebra.eager.{RationalNumber, Real, WholeNumber}
import com.phasmidsoftware.number.algebra.core.{AnyContext, RestrictedContext}
import com.phasmidsoftware.number.core.inner.{PureNumber, Radian, Rational}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class WholeNumberSpec extends AnyFlatSpec with Matchers {

  private val zero: WholeNumber = WholeNumber.zero
  private val one: WholeNumber = WholeNumber(1)

  behavior of "WholeNumber"

  it should "test creation" in {
    WholeNumber(0) shouldBe zero
  }

  it should "test render" in {
    zero.render shouldBe "0"
  }

  it should "test conversion to other Structures" in {
    zero.convert(Real.zero) shouldBe Some(Real(0, None))
    zero.convert(RationalNumber.zero) shouldBe Some(RationalNumber.zero)
  }

  it should "test comparison" in {
    zero.compare(one) shouldBe -1
    one.compare(zero) shouldBe 1
    one.compare(WholeNumber(1)) shouldBe 0
    // NOTE compare(Scalar) reaches across the exact types, so a WholeNumber can be ordered
    // against a RationalNumber without either being converted first.
    one.compare(RationalNumber.one) shouldBe 0
    one.compare(RationalNumber(3, 2)) shouldBe -1
    one.compare(RationalNumber(1, 2)) shouldBe 1
  }

  it should "test compareExact" in {
    one.compareExact(WholeNumber(2)) shouldBe Some(-1)
    one.compareExact(WholeNumber(1)) shouldBe Some(0)
    one.compareExact(RationalNumber(3, 2)) shouldBe Some(-1)
    one.compareExact(Real(1.0, None)) shouldBe Some(0)
  }

  it should "test arithmetic operations" in {
    zero + one shouldBe one
    one + -one shouldBe zero
    one - one shouldBe zero
  }

  behavior of "WholeNumberSpec 2"
  it should "$plus" in {
    WholeNumber.zero + WholeNumber.one shouldBe WholeNumber.one
  }
  it should "$times" in {
    WholeNumber(6) * WholeNumber(7) shouldBe WholeNumber(42)
  }
  it should "$minus" in {
    WholeNumber(6) - WholeNumber(7) shouldBe WholeNumber.minusOne
  }
  it should "apply" in {
    WholeNumber(42) shouldBe WholeNumber(BigInt(42))
    WholeNumber(42).x shouldBe BigInt(42)
    // NOTE the name sits in a SECOND parameter list, so it plays no part in equality --
    // only in how the number renders.
    val named = new WholeNumber(42)(Some("forty-two"))
    named shouldBe WholeNumber(42)
    named.render shouldBe "forty-two"
    WholeNumber(42).render shouldBe "42"
  }
  it should "approximation" in {
    // NOTE a WholeNumber is exact, so it declines to approximate unless asked to force it.
    WholeNumber(42).approximation() shouldBe None
    WholeNumber(42).approximation(force = true) shouldBe Some(Real(42.0, None))
  }
  it should "asJavaNumber" in {
    val result = WholeNumber(42).asJavaNumber
    result.map(_.doubleValue) shouldBe Some(42.0)
    // NOTE it goes by way of Real, so even a whole number comes back as a boxed Double,
    // not an Integer. The scaladoc on Structure.asJavaNumber describes a narrower rule
    // (ExactNumber with a PureNumber representation going through Value.asJavaNumber)
    // than the code implements.
    result.map(_.getClass.getSimpleName) shouldBe Some("Double")
  }
  it should "asT" in {
    WholeNumber(42).asT shouldBe WholeNumber(42)
  }
  it should "compare" in {
    WholeNumber(6).compare(WholeNumber(7)) shouldBe -1
    WholeNumber(7).compare(WholeNumber(6)) shouldBe 1
    WholeNumber(6).compare(WholeNumber(6)) shouldBe 0
    WholeNumber(-7).compare(WholeNumber(6)) shouldBe -1
  }
  it should "compareExact" in {
    // NOTE this is where compareExact gives up: a fuzzy Real has no exact value to compare with.
    WholeNumber(1).compareExact(Real(1.0, 0.01)) shouldBe None
    // ... whereas compare falls back to approximation and answers anyway.
    WholeNumber(1).compare(Real(1.0, 0.01)) shouldBe 0
  }
  it should "compareTo" in {
    // NOTE compareTo comes from Ordered[Scalar], so it must agree with compare.
    WholeNumber(6).compareTo(WholeNumber(7)) shouldBe -1
    WholeNumber(6).compareTo(WholeNumber(7)) shouldBe WholeNumber(6).compare(WholeNumber(7))
    WholeNumber(6) < WholeNumber(7) shouldBe true
    WholeNumber(7) > WholeNumber(6) shouldBe true
    WholeNumber(6) <= WholeNumber(6) shouldBe true
  }
  it should "convert" in {
    val target = WholeNumber(42)
    target.convert(WholeNumber.zero) shouldBe Some(target)
    target.convert(RationalNumber.zero) shouldBe Some(RationalNumber(42))
    target.convert(Real.zero) shouldBe Some(Real(42.0, None))
    // NOTE an Angle is none of the three cases, so the conversion declines rather than guessing.
    target.convert(Angle.zero) shouldBe None
  }
  // NOTE this used to read `WholeNumber.zero plus RationalNumber.one shouldBe Some(WholeNumber.one)`,
  // using the `Can.plus` retired in #512. `+` gives the same answer, and gives it in both orders.
  it should "add a RationalNumber" in {
    WholeNumber.zero + RationalNumber.one shouldBe WholeNumber.one
    RationalNumber.one + WholeNumber.zero shouldBe WholeNumber.one
  }
  it should "scale" in {
    WholeNumber.one.scale(RationalNumber.minusOne) shouldBe Some(WholeNumber.minusOne)
  }
  it should "doScale" in {
    WholeNumber(6).doScale(WholeNumber(7)) shouldBe Some(WholeNumber(42))
    WholeNumber(6).doScale(RationalNumber(1, 2)) shouldBe Some(WholeNumber(3))
    // NOTE scaling by a quarter does not give a whole number, so there is nothing to return.
    WholeNumber(6).doScale(RationalNumber(1, 4)) shouldBe None
    // NOTE doScale casts the Option[Number] that scale returns, which is unchecked (#580).
    // Every case of scale currently yields a WholeNumber, which is the only reason it is safe.
  }
  it should "isExact" in {
    WholeNumber(42).isExact shouldBe true
    WholeNumber.zero.isExact shouldBe true
    // ... and the predicate does mean something: not every Number is exact.
    Real(1.0, 0.01).isExact shouldBe false
  }
  it should "isZero" in {
    WholeNumber.zero.isZero shouldBe true
    WholeNumber(0).isZero shouldBe true
    WholeNumber.one.isZero shouldBe false
    WholeNumber.minusOne.isZero shouldBe false
  }
  it should "maybeDouble" in {
    WholeNumber(42).maybeDouble shouldBe Some(42.0)
    WholeNumber(-42).maybeDouble shouldBe Some(-42.0)
    // NOTE a BigInt beyond the range in which Double can hold every integer still converts,
    // silently losing the last digits as it goes.
    val big = BigInt(2).pow(70)
    WholeNumber(big).maybeDouble shouldBe Some(math.pow(2, 70))
    WholeNumber(big + 1).maybeDouble shouldBe Some(math.pow(2, 70))
  }
  it should "maybeRep" in {
    WholeNumber(42).maybeRep(AnyContext) shouldBe Some(PureNumber)
    WholeNumber(42).maybeRep(RestrictedContext(PureNumber)) shouldBe Some(PureNumber)
    // NOTE a WholeNumber is never an angle, so a context that admits only Radian turns it down.
    WholeNumber(42).maybeRep(RestrictedContext(Radian)) shouldBe None
  }
  it should "minusOne" in {
    WholeNumber.minusOne shouldBe WholeNumber(-1)
    WholeNumber.minusOne.render shouldBe "-1"
    WholeNumber.minusOne.signum shouldBe -1
    WholeNumber.one.negate shouldBe WholeNumber.minusOne
  }
  it should "negate" in {
    WholeNumber.one.negate shouldBe WholeNumber.minusOne
    WholeNumber.minusOne.negate shouldBe WholeNumber.one
  }
  it should "one" in {
    WholeNumber.one.one shouldBe one
  }
  it should "render" in {
    WholeNumber(42).render shouldBe "42"
  }
  it should "scaleFactor" in {
    // NOTE every algebra.eager.Number carries a scale factor of 1.0: the hook exists but
    // nothing in this module varies it, and this test pins that default rather than a computation.
    WholeNumber(42).scaleFactor shouldBe 1.0
    WholeNumber.zero.scaleFactor shouldBe 1.0
  }
  it should "showWholeNumber" in {
    val show: Show[WholeNumber] = summon[Show[WholeNumber]]
    show.show(WholeNumber(42)) shouldBe "42"
    show.show(WholeNumber.minusOne) shouldBe "-1"
    // NOTE Show delegates to render, so it picks up the name when there is one.
    show.show(new WholeNumber(42)(Some("forty-two"))) shouldBe "forty-two"
  }
  it should "signum" in {
    WholeNumber.zero.signum shouldBe 0
    WholeNumber.one.signum shouldBe 1
    WholeNumber.minusOne.signum shouldBe -1
  }
  it should "maybeInt" in {
    WholeNumber(42).maybeInt shouldBe Some(42)
  }
  it should "toString" in {
    WholeNumber(42).toString shouldBe "WholeNumber(42)"
  }
  it should "zero" in {
    WholeNumber.zero.zero shouldBe zero
    WholeNumber.one.zero shouldBe zero
  }

  // NOTE a `WholeNumber` holds a `BigInt`, so above 2^53 the conversion through `x.toDouble`
  // could not even represent it: this value used to arrive as 12345678901234567168 (#707).
  it should "convert to a Real exactly beyond 2^53 (#707)" in {
    val big = BigInt("12345678901234567890")
    WholeNumber(big).convert(Real.zero) shouldBe Some(Real(Rational(big)))
  }

  behavior of "CommutativeGroup[WholeNumber]"
  private val ac: CommutativeRing[WholeNumber] = summon[CommutativeRing[WholeNumber]]

  it should "plus" in {
    ac.plus(zero, one) shouldBe one
    ac.plus(one, zero) shouldBe one
  }
  it should "times" in {
    ac.times(zero, one) shouldBe zero
    ac.times(one, one) shouldBe one
    ac.times(one, zero) shouldBe zero
  }
  it should "negate" in {
    ac.negate(one) shouldBe WholeNumber(-1)
  }
}
