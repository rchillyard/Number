/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.numerical.FuzzyNumber.rationalToNumber

import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, NatLog, PureNumber, Radian, Rational, SquareRoot, Value}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class NumberLikeSpec extends AnyFlatSpec with should.Matchers {

  behavior of "NumberLike"
  it should "asJavaNumber" in {
    Constants.zero.asJavaNumber shouldBe Some(Int.box(0))
    Constants.half.asJavaNumber shouldBe Some(Double.box(0.5))
    // CONSIDER is the following the desired behavior? (#384)
    Rational.third.asJavaNumber shouldBe Some(Double.box(1.0 / 3))
    Constants.pi.asJavaNumber shouldBe None
    Constants.e.asJavaNumber shouldBe None
  }

  it should "asJavaNumber keep a whole number an Integer (#284)" in {
    // NOTE shouldBe cannot see this: Scala's == compares boxed numbers by value, so
    // Some(Int.box(0)) == Some(Double.box(0.0)) holds, and the test above would pass either way.
    Constants.zero.asJavaNumber.get shouldBe a[java.lang.Integer]
    Constants.half.asJavaNumber.get shouldBe a[java.lang.Double]
  }

  // NOTE these three are the measurement of #361, and they exist because fixing it moved NOTHING in
  // a suite of 4332 tests. The threshold `AssumedRelativeUlp` is a RATIO, but the test applied it
  // to `wiggle`, which is a ratio on a relative fuzz and a half-width in the value's own units on
  // an absolute one. So the answer for an absolute fuzz depended on how far the value was from 1,
  // and in neither direction did anything notice. All three below are absolute-fuzz cases, two of
  // them either side of 1, and each was CHECKED by restoring the old predicate and watching it
  // fail in the direction claimed -- a test written after a fix otherwise proves nothing about
  // what the fix changed.

  // A tiny value known to nine figures: an absolute half-width of 1E-17 is far below the threshold
  // as a magnitude, so this used to be handed out as an exact java.lang.Number -- claiming
  // losslessness for a number whose uncertainty is about one part in a billion.
  it should "asJavaNumber refuse a small value whose fuzz is tiny but relatively large (#361)" in {
    val small: FuzzyNumber = FuzzyNumber(Value.fromDouble(Some(1E-8)), PureNumber, Some(AbsoluteFuzz(1E-17, Box)))
    small.asJavaNumber shouldBe None
  }

  // A large value known to all the figures a Double holds: an absolute half-width of 1E-9 is far
  // ABOVE the threshold as a magnitude, so this used to be refused -- although relatively it is
  // 1E-17, below one assumed ULP, which is as exact as a Double gets.
  it should "asJavaNumber accept a large value whose fuzz is big but relatively negligible (#361)" in {
    val large: FuzzyNumber = FuzzyNumber(Value.fromDouble(Some(1E8)), PureNumber, Some(AbsoluteFuzz(1E-9, Box)))
    large.asJavaNumber shouldBe Some(Double.box(1E8))
  }

  // NOTE the conservative edge: a fuzz on an exact zero has no relative form at all -- no
  // half-width is a proportion of nothing -- so `relativeWiggleAt` returns None and the number is
  // not claimed to be exact. The old test compared the half-width directly and said it was.
  it should "asJavaNumber refuse a fuzzy zero, which has no relative form (#361)" in {
    val zero: FuzzyNumber = FuzzyNumber(Value.fromDouble(Some(0.0)), PureNumber, Some(AbsoluteFuzz(1E-18, Box)))
    zero.asJavaNumber shouldBe None
  }
  it should "asNumber" in {
    Constants.zero.asNumber shouldBe Some(FuzzyNumber.zero)
    Constants.half.asNumber shouldBe Some(FuzzyNumber(Rational.half))
    Constants.pi.asNumber shouldBe Some(FuzzyNumber.pi)
    // NOTE i IS a Number, despite the scaladoc's "not complex" condition: it is held as
    // the square root of -1, so its representation is SquareRoot and its value is an Int.
    Constants.i.asNumber shouldBe Some(FuzzyNumber.i)
    // ... whereas a complex number with both parts is not.
    ComplexCartesian(FuzzyNumber.one, FuzzyNumber(2)).asNumber shouldBe None
  }
  it should "maybeRep" in {
    // NOTE unlike a Context, None here is not permissive: it means there is no representation.
    Constants.zero.maybeRep shouldBe Some(PureNumber)
    Constants.half.maybeRep shouldBe Some(PureNumber)
    Constants.pi.maybeRep shouldBe Some(Radian)
    Constants.e.maybeRep shouldBe Some(NatLog)
    Constants.root2.maybeRep shouldBe Some(SquareRoot)
  }
  it should "isExact" in {
    Constants.zero.isExact shouldBe true
    Constants.half.isExact shouldBe true
    // NOTE pi is exact in its own representation; it is the conversion to a PureNumber that is not.
    Constants.pi.isExact shouldBe true
    FuzzyNumber.pi.scale(PureNumber).isExact shouldBe false
    RealField(FuzzyNumber("1.00*")).isExact shouldBe false
  }
  it should "memberOf" in {
    Constants.one.memberOf shouldBe Some(N)
    Constants.zero.memberOf shouldBe Some(Z)
    Constants.minusOne.memberOf shouldBe Some(Z)
    Constants.half.memberOf shouldBe Some(Q)
    Constants.pi.memberOf shouldBe Some(R)
    // NOTE memberOf works because each belongsToSetExclusively is exclusive on its own, and since
    // 1.13.0 that is all `isMember` is. The super-set conjunct it used to carry decided nothing --
    // `isMemberOfSuperSet` recursed into ITSELF, bottomed out at C, and was true for every value
    // and every set -- so removing it (the second half of #682) left these answers unchanged.
    // `maybeSuperSet` stays, recording the chain, and is checked in NumberSetSpec.
    N.isMember(Constants.one) shouldBe true
    Q.isMember(Constants.half) shouldBe true

    // NOTE #694, fixed in 1.13.0. N used to claim pi: it asked `toBigInt`, which reads the
    // nominal value (1) and ignores the Radian representation. `memberOf` hid it by matching R
    // first. N, Z and Q now ask of the value in PureNumber; see NumberSet.plain.
    N.isMember(Constants.pi) shouldBe false
  }
  it should "render" in {
    Constants.zero.render shouldBe "0"
    Constants.half.render shouldBe "½"
    Constants.pi.render shouldBe "\uD835\uDED1"
    Constants.e.render shouldBe "\uD835\uDF00"
    Constants.root2.render shouldBe "√2"
  }
}
