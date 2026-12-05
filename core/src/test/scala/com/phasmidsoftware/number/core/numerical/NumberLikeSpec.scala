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
    Real(Number("1.00*")).isExact shouldBe false
  }
  it should "memberOf" in {
    Constants.one.memberOf shouldBe Some(N)
    Constants.zero.memberOf shouldBe Some(Z)
    Constants.minusOne.memberOf shouldBe Some(Z)
    Constants.half.memberOf shouldBe Some(Q)
    Constants.pi.memberOf shouldBe Some(R)
    // NOTE memberOf works only because each belongsToSetExclusively is exclusive on its own.
    // The other half of NumberSet.isMember decides nothing: isMemberOfSuperSet is
    // `maybeSuperSet forall (_.isMemberOfSuperSet(x))`, which recurses into ITSELF rather than
    // into isMember, so it bottoms out at C -- which has no super-set -- and is therefore true
    // for every value and every set.
    C.isMemberOfSuperSet(Constants.one) shouldBe true
    N.isMemberOfSuperSet(Constants.pi) shouldBe true
  }
  it should "render" in {
    Constants.zero.render shouldBe "0"
    Constants.half.render shouldBe "½"
    Constants.pi.render shouldBe "\uD835\uDED1"
    Constants.e.render shouldBe "\uD835\uDF00"
    Constants.root2.render shouldBe "√2"
  }
}
