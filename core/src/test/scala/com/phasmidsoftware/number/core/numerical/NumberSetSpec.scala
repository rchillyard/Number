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
    N.isMember(FuzzyNumber.one) shouldBe true
    Z.isMember(FuzzyNumber.zero) shouldBe true
    Q.isMember(FuzzyNumber.half) shouldBe true
    R.isMember(FuzzyNumber.pi) shouldBe true
    C.isMember(FuzzyNumber.i) shouldBe true
  }

  it should "isMember (RealField)" in {
    N.isMember(Constants.one) shouldBe true
    Z.isMember(Constants.zero) shouldBe true
    Q.isMember(Constants.half) shouldBe true
    R.isMember(Constants.pi) shouldBe true
    C.isMember(Constants.i) shouldBe true
  }

  it should "belongsToSetExclusively" in {
    N.belongsToSetExclusively(FuzzyNumber.one) shouldBe true
    Z.belongsToSetExclusively(FuzzyNumber.zero) shouldBe true
    Q.belongsToSetExclusively(FuzzyNumber.half) shouldBe true
    R.belongsToSetExclusively(FuzzyNumber.pi) shouldBe true
    C.belongsToSetExclusively(FuzzyNumber.i) shouldBe true
  }

  it should "not belongsToSetExclusively" in {
    Z.belongsToSetExclusively(FuzzyNumber.one) shouldBe false
    Q.belongsToSetExclusively(FuzzyNumber.zero) shouldBe false
    R.belongsToSetExclusively(FuzzyNumber(Rational.half)) shouldBe false
    C.belongsToSetExclusively(FuzzyNumber.pi) shouldBe false
    Q.belongsToSetExclusively(FuzzyNumber.one) shouldBe false
    R.belongsToSetExclusively(FuzzyNumber.zero) shouldBe false
    C.belongsToSetExclusively(FuzzyNumber.half) shouldBe false
    R.belongsToSetExclusively(FuzzyNumber.one) shouldBe false
    C.belongsToSetExclusively(FuzzyNumber.zero) shouldBe false
    C.belongsToSetExclusively(FuzzyNumber.one) shouldBe false
  }

  // NOTE #694. Each of these was claimed by the wrong set, because N, Z and Q read the nominal
  // value and ignored the representation. Every row is the set of the value itself.
  it should "decide membership by the value, not the nominal value (#694)" in {
    val pi = FuzzyNumber(1, Radian)
    val minusPi = FuzzyNumber(-1, Radian)
    val piBy2 = FuzzyNumber(Rational.half, Radian)
    val e = FuzzyNumber(1, NatLog)
    val eToTheZero = FuzzyNumber(0, NatLog)
    val root2 = FuzzyNumber(2, SquareRoot)
    val root4 = FuzzyNumber(4, SquareRoot)
    val rootQuarter = FuzzyNumber(Rational(1, 4), SquareRoot)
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
    FuzzyNumber(0, Radian).memberOf shouldBe Some(Z)
  }

  behavior of "NumberLike"
  it should "memberOf" in {
    FuzzyNumber.one.memberOf shouldBe Some(N)
    FuzzyNumber.zero.memberOf shouldBe Some(Z)
    FuzzyNumber.half.memberOf shouldBe Some(Q)
    FuzzyNumber.pi.memberOf shouldBe Some(R)
    FuzzyNumber.i.memberOf shouldBe Some(C)
  }

  it should "memberOf(set)" in {
    FuzzyNumber.one.memberOf(N) shouldBe true
    FuzzyNumber.zero.memberOf(Z) shouldBe true
    FuzzyNumber.half.memberOf(Q) shouldBe true
    FuzzyNumber.pi.memberOf(R) shouldBe true
    FuzzyNumber.i.memberOf(C) shouldBe true
  }
}
