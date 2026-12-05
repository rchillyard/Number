/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Representation.{sDegree, sE, sEi, sPercent, sPi, sPiAlt0, sPiAlt1, sPiAlt2}
import com.phasmidsoftware.number.core.inner.Value.{fromInt, fromRational}
import com.phasmidsoftware.number.core.numerical.{GeneralNumber, Number}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.annotation.nowarn

class RepresentationSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Representation"
  it should "add pure numbers" in {
    PureNumber.add(fromInt(1), fromInt(2), PureNumber) shouldBe Some((fromInt(3), PureNumber, None))
    PureNumber.add(fromInt(1), fromInt(2), Radian) shouldBe None
    PureNumber.add(fromInt(1), fromInt(2), SquareRoot) shouldBe None
    PureNumber.add(fromInt(1), fromInt(2), NatLog) shouldBe None
  }
  it should "add roots" in {
    SquareRoot.add(fromRational(Rational(5, 4)), fromRational(Rational(5, 4)), SquareRoot) shouldBe Some((fromInt(5), SquareRoot, None))
  }
  it should "multiply PureNumber by Other" in {
    PureNumber.multiply(fromInt(3), fromInt(2), PureNumber) shouldBe Some((fromInt(6), PureNumber, None))
    PureNumber.multiply(fromInt(2), fromInt(3), Radian) shouldBe Some((fromInt(6), Radian, None))
    PureNumber.multiply(fromInt(3), fromInt(2), SquareRoot) shouldBe Some((fromInt(18), SquareRoot, None))
    PureNumber.multiply(fromInt(3), fromInt(2), CubeRoot) shouldBe Some((fromInt(54), CubeRoot, None))
    PureNumber.multiply(fromInt(4), fromInt(2), Log2) shouldBe Some((fromInt(4), Log2, None))
    PureNumber.multiply(fromInt(3), fromInt(2), Log2) shouldBe None
  }
  it should "multiply Other by PureNumber" in {
    Radian.multiply(fromInt(2), fromInt(3), PureNumber) shouldBe Some((fromInt(6), Radian, None))
    SquareRoot.multiply(fromInt(2), fromInt(3), PureNumber) shouldBe Some((fromInt(18), SquareRoot, None))
    CubeRoot.multiply(fromInt(2), fromInt(3), PureNumber) shouldBe Some((fromInt(54), CubeRoot, None))
    Log2.multiply(fromInt(2), fromInt(4), PureNumber) shouldBe Some((fromInt(4), Log2, None))
    Log2.multiply(fromInt(2), fromInt(3), PureNumber) shouldBe None
  }
  it should "multiply Other by Ln" in {
    NatLog.multiply(fromInt(2), fromInt(4), NatLog) shouldBe Some((fromInt(6), NatLog, None))
    Radian.multiply(fromInt(2), fromInt(3), NatLog) shouldBe None
    SquareRoot.multiply(fromInt(2), fromInt(3), NatLog) shouldBe None
    SquareRoot.multiply(fromInt(2), fromInt(2), Log2) shouldBe Some((fromInt(32), SquareRoot, None))
    CubeRoot.multiply(fromInt(2), fromInt(3), NatLog) shouldBe None
    Log2.multiply(fromInt(2), fromInt(4), Log2) shouldBe Some((fromInt(6), Log2, None))
    Log2.multiply(fromInt(2), fromInt(3), Log2) shouldBe Some((fromInt(5), Log2, None))
  }
  it should "multiply Other by NthRoot" in {
    val maybeNumber1 = PureNumber.multiply(fromInt(-1), fromRational(Rational(3).invert), SquareRoot)
    maybeNumber1 shouldBe None
    val maybeNumber2 = SquareRoot.multiply(fromRational(Rational(3).invert), fromInt(-1), SquareRoot)
    maybeNumber2 shouldBe None
    SquareRoot.multiply(fromInt(2), fromInt(3), SquareRoot) shouldBe Some((fromInt(6), SquareRoot, None))
    SquareRoot.multiply(fromInt(2), fromInt(2), SquareRoot) shouldBe Some((fromInt(2), PureNumber, None))
    CubeRoot.multiply(fromInt(2), fromInt(3), SquareRoot) shouldBe Some((fromInt(108), AnyRoot(6), None))
  }
  it should "handle percentages" in {
    Percent.add(fromInt(1), fromInt(2), PureNumber) shouldBe Some((Left(Left(Some(2.01))), PureNumber, None))
    PureNumber.add(fromInt(1), fromInt(2), Percent) shouldBe Some((Left(Left(Some(1.02))), PureNumber, None))
  }
  it should "raise" in {
    PureNumber.raise(fromInt(3), fromInt(2), PureNumber) shouldBe Some((fromInt(9), PureNumber, None))
    SquareRoot.raise(fromInt(3), fromInt(2), PureNumber) shouldBe Some((fromInt(3), PureNumber, None))
    PureNumber.raise(fromInt(3), fromInt(3), PureNumber) shouldBe Some((fromInt(27), PureNumber, None))
    CubeRoot.raise(fromInt(3), fromInt(3), PureNumber) shouldBe Some((fromInt(3), PureNumber, None))
    PureNumber.raise(fromInt(3), fromInt(4), PureNumber) shouldBe Some((fromInt(81), PureNumber, None))
    AnyRoot(4).raise(fromInt(3), fromInt(4), PureNumber) shouldBe Some((fromInt(3), PureNumber, None))
    PureNumber.raise(fromInt(2), fromRational(Rational.half), PureNumber) shouldBe Some((fromInt(2), SquareRoot, None))
  }
  it should "clean" in {
    SquareRoot.clean(Some((fromInt(9), SquareRoot, None))) shouldBe Some((fromInt(3), PureNumber, None))
    SquareRoot.clean(Some((fromInt(36), AnyRoot(4), None))) shouldBe Some((fromInt(6), SquareRoot, None))
  }
  it should "convert" in {
    SquareRoot.convert(fromInt(4), CubeRoot) shouldBe Some(fromInt(8))
    Radian.convert(fromInt(1), PureNumber) shouldBe Some(Value.fromDouble(Some(3.141592653589793)))
    PureNumber.convert(Value.fromDouble(Some(3.141592653589793)), Radian) shouldBe Some(Left(Left(Some(1.0))))
  }
  it should "isAdditive" in {
    // NOTE a representation is additive when adding two numbers of it adds their nominal values:
    // 2 radians plus 3 radians is 5 radians. Logarithmic and root representations are not, because
    // adding their nominal values would multiply the quantities they stand for.
    PureNumber.isAdditive shouldBe true
    Radian.isAdditive shouldBe true
    Degree.isAdditive shouldBe true
    Percent.isAdditive shouldBe true
    NatLog.isAdditive shouldBe false
    Log2.isAdditive shouldBe false
    Log10.isAdditive shouldBe false
    SquareRoot.isAdditive shouldBe false
    CubeRoot.isAdditive shouldBe false
    Euler.isAdditive shouldBe false
  }
  it should "isA" in {
    PureNumber.isA(RestrictedContext(PureNumber)) shouldBe true
    PureNumber.isA(AnyContext) shouldBe true
  }
  it should "modulate" in {
    PureNumber.modulate(Value.fromInt(1)) shouldBe Value.fromInt(1)
    Radian.modulate(Value.fromInt(-1)) shouldBe Value.fromInt(1)
    Radian.modulate(Value.fromInt(0)) shouldBe Value.fromInt(0)
    Radian.modulate(Value.fromInt(1)) shouldBe Value.fromInt(1)
    Radian.modulate(Value.fromInt(2)) shouldBe Value.fromInt(0)
    Radian.modulate(Value.fromInt(3)) shouldBe Value.fromInt(1)
  }
  it should "render" in {
    val z: Option[ProtoNumber] = CubeRoot.multiply(fromInt(2), fromInt(3), SquareRoot)
    val p = Number.one
    val q: Option[Number] = z map GeneralNumber.protoNumberFunction(p)
    q map (_.render) shouldBe Some("108∧(1/6)")
  }
  // NOTE the point of the four sPi* constants is that they are four spellings of ONE
  // representation, so each is pinned both for its own text and for what it parses to.
  it should "sPiAlt2" in {
    sPiAlt2 shouldBe "PI"
    Representation(sPiAlt2) shouldBe Radian
  }
  it should "sPiAlt1" in {
    sPiAlt1 shouldBe "Radian"
    Representation(sPiAlt1) shouldBe Radian
  }
  it should "sPiAlt0" in {
    sPiAlt0 shouldBe "pi"
    Representation(sPiAlt0) shouldBe Radian
  }
  it should "apply" in {
    Representation(sPercent) shouldBe Percent
    Representation(sDegree) shouldBe Degree
    Representation(sE) shouldBe NatLog
    Representation(sEi) shouldBe Euler
    // NOTE anything unrecognised falls through to PureNumber rather than failing, so apply
    // never reports that it did not understand its argument.
    Representation("") shouldBe PureNumber
    Representation("nonsense") shouldBe PureNumber
    // ... including the ordinary Greek letter pi, which is a different character from sPi.
    Representation("π") shouldBe PureNumber
  }
  it should "sPi" in {
    sPi shouldBe "𝛑"
    Representation(sPi) shouldBe Radian
    Number.pi.rep shouldBe Radian
  }
  it should "sE and sEi" in {
    sE shouldBe "\uD835\uDF00"
    sEi shouldBe "\uD835\uDF00ⁱ"
  }

  behavior of "deprecated Factor aliases"

  // These tests deliberately use the names that were deprecated when Factor was renamed to Representation.
  @nowarn("cat=deprecation")
  def oldFactorOf(x: Number): Factor = x.factor

  @nowarn("cat=deprecation")
  def asOldFactor(rep: Representation): Factor = rep

  @nowarn("cat=deprecation")
  def oldFactorApply(w: String): Factor = Factor(w)

  it should "keep the Factor type alias" in {
    asOldFactor(Radian) shouldBe Radian
    oldFactorOf(Number.pi) shouldBe Radian
  }
  it should "keep the Factor companion alias" in {
    oldFactorApply("pi") shouldBe Radian
    oldFactorApply("x") shouldBe PureNumber
  }
  it should "keep the deprecated forwarders" in {
    @nowarn("cat=deprecation")
    def maybeRep(x: Number) = x.maybeFactor
    @nowarn("cat=deprecation")
    def repQualifies(c: CoreContext, rep: Representation) = c.factorQualifies(rep)

    Number.pi.rep shouldBe Radian
    maybeRep(Number.pi) shouldBe Some(Radian)
    repQualifies(RestrictedContext(Radian), Radian) shouldBe true
    repQualifies(RestrictedContext(Radian), PureNumber) shouldBe false
  }
}
