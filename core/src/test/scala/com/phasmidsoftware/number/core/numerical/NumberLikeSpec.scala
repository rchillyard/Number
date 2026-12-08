/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.numerical.Number.rationalToNumber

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
    val small: Number = FuzzyNumber(Value.fromDouble(Some(1E-8)), PureNumber, Some(AbsoluteFuzz(1E-17, Box)))
    small.asJavaNumber shouldBe None
  }

  // A large value known to all the figures a Double holds: an absolute half-width of 1E-9 is far
  // ABOVE the threshold as a magnitude, so this used to be refused -- although relatively it is
  // 1E-17, below one assumed ULP, which is as exact as a Double gets.
  it should "asJavaNumber accept a large value whose fuzz is big but relatively negligible (#361)" in {
    val large: Number = FuzzyNumber(Value.fromDouble(Some(1E8)), PureNumber, Some(AbsoluteFuzz(1E-9, Box)))
    large.asJavaNumber shouldBe Some(Double.box(1E8))
  }

  // NOTE the conservative edge: a fuzz on an exact zero has no relative form at all -- no
  // half-width is a proportion of nothing -- so `relativeWiggleAt` returns None and the number is
  // not claimed to be exact. The old test compared the half-width directly and said it was.
  it should "asJavaNumber refuse a fuzzy zero, which has no relative form (#361)" in {
    val zero: Number = FuzzyNumber(Value.fromDouble(Some(0.0)), PureNumber, Some(AbsoluteFuzz(1E-18, Box)))
    zero.asJavaNumber shouldBe None
  }
  it should "asNumber" in {
    Constants.zero.asNumber shouldBe Some(Number.zero)
    Constants.half.asNumber shouldBe Some(Number(Rational.half))
    Constants.pi.asNumber shouldBe Some(Number.pi)
    // NOTE i IS a Number, despite the scaladoc's "not complex" condition: it is held as
    // the square root of -1, so its representation is SquareRoot and its value is an Int.
    Constants.i.asNumber shouldBe Some(Number.i)
    // ... whereas a complex number with both parts is not.
    ComplexCartesian(Number.one, Number(2)).asNumber shouldBe None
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
    Number.pi.scale(PureNumber).isExact shouldBe false
    NumericField(Number("1.00*")).isExact shouldBe false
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

    // NOTE #694. N claims pi, and did before 1.13.0 too -- measured on the previous commit, so
    // this is not something the removal above introduced. `N.belongsToSetExclusively` is
    // `x.asNumber flatMap (_.toBigInt) exists (_ > 0)`, and `Constants.pi.asNumber.toBigInt` is
    // Some(1): `toBigInt` reads the nominal value and ignores the Radian representation, so pi
    // looks like the natural number 1. `memberOf` hides it by searching Seq(C, R, Q, Z, N) and
    // matching R first, which is why the assertion above passes. The same family as #682: a set
    // claiming a number that is not in it. pendingUntilFixed states the CORRECT answer, so this
    // goes green of its own accord when the defect is fixed. It must come LAST in the test.
    pendingUntilFixed {
      (N.isMember(Constants.pi) shouldBe false): Unit
    }: Unit
  }
  it should "render" in {
    Constants.zero.render shouldBe "0"
    Constants.half.render shouldBe "½"
    Constants.pi.render shouldBe "\uD835\uDED1"
    Constants.e.render shouldBe "\uD835\uDF00"
    Constants.root2.render shouldBe "√2"
  }
}
