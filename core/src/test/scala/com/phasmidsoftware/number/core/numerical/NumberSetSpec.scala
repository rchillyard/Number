package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{NatLog, Radian, Rational, SquareRoot}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class NumberSetSpec extends AnyFlatSpec with should.Matchers {

  behavior of "NumberSet"

  it should "maybeSuperSet" in {
    C.maybeSuperSet shouldBe None
    R.maybeSuperSet shouldBe Some(C)
    Q.maybeSuperSet shouldBe Some(R)
    Z.maybeSuperSet shouldBe Some(Q)
    N.maybeSuperSet shouldBe Some(Z)
  }

  it should "isMember (Number)" in {
    N.isMember(Number.one) shouldBe true
    Z.isMember(Number.zero) shouldBe true
    Q.isMember(Number.half) shouldBe true
    R.isMember(Number.pi) shouldBe true
    C.isMember(Number.i) shouldBe true
  }

  it should "isMember (RealField)" in {
    N.isMember(Constants.one) shouldBe true
    Z.isMember(Constants.zero) shouldBe true
    Q.isMember(Constants.half) shouldBe true
    R.isMember(Constants.pi) shouldBe true
    C.isMember(Constants.i) shouldBe true
  }

  it should "belongsToSetExclusively" in {
    N.belongsToSetExclusively(Number.one) shouldBe true
    Z.belongsToSetExclusively(Number.zero) shouldBe true
    Q.belongsToSetExclusively(Number.half) shouldBe true
    R.belongsToSetExclusively(Number.pi) shouldBe true
    C.belongsToSetExclusively(Number.i) shouldBe true
  }

  it should "not belongsToSetExclusively" in {
    Z.belongsToSetExclusively(Number.one) shouldBe false
    Q.belongsToSetExclusively(Number.zero) shouldBe false
    R.belongsToSetExclusively(Number(Rational.half)) shouldBe false
    C.belongsToSetExclusively(Number.pi) shouldBe false
    Q.belongsToSetExclusively(Number.one) shouldBe false
    R.belongsToSetExclusively(Number.zero) shouldBe false
    C.belongsToSetExclusively(Number.half) shouldBe false
    R.belongsToSetExclusively(Number.one) shouldBe false
    C.belongsToSetExclusively(Number.zero) shouldBe false
    C.belongsToSetExclusively(Number.one) shouldBe false
  }

  // NOTE #694. Each of these was claimed by the wrong set, because N, Z and Q read the nominal
  // value and ignored the representation. Every row is the set of the value itself.
  it should "decide membership by the value, not the nominal value (#694)" in {
    val pi = Number(1, Radian)
    val minusPi = Number(-1, Radian)
    val piBy2 = Number(Rational.half, Radian)
    val e = Number(1, NatLog)
    val eToTheZero = Number(0, NatLog)
    val root2 = Number(2, SquareRoot)
    val root4 = Number(4, SquareRoot)
    val rootQuarter = Number(Rational(1, 4), SquareRoot)
    N.isMember(pi) shouldBe false
    N.isMember(e) shouldBe false
    N.isMember(root2) shouldBe false
    Z.isMember(minusPi) shouldBe false
    Q.isMember(piBy2) shouldBe false
    Z.isMember(eToTheZero) shouldBe false
    Seq(pi, minusPi, piBy2, e, root2) map (_.memberOf) shouldBe Seq.fill(5)(Some(R))
    eToTheZero.memberOf shouldBe Some(N)
    root4.memberOf shouldBe Some(N)
    rootQuarter.memberOf shouldBe Some(Q)
    Number(0, Radian).memberOf shouldBe Some(Z)
  }

  behavior of "NumberLike"
  it should "memberOf" in {
    Number.one.memberOf shouldBe Some(N)
    Number.zero.memberOf shouldBe Some(Z)
    Number.half.memberOf shouldBe Some(Q)
    Number.pi.memberOf shouldBe Some(R)
    Number.i.memberOf shouldBe Some(C)
  }

  it should "memberOf(set)" in {
    Number.one.memberOf(N) shouldBe true
    Number.zero.memberOf(Z) shouldBe true
    Number.half.memberOf(Q) shouldBe true
    Number.pi.memberOf(R) shouldBe true
    Number.i.memberOf(C) shouldBe true
  }
}
