/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.numerical.Number.rationalToNumber

import com.phasmidsoftware.number.core.inner.{NatLog, PureNumber, Radian, Rational, SquareRoot}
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
