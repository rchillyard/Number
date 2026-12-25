/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Notation.{sDegree, sE, sEItalic, sEi, sEiItalic, sPi}
import com.phasmidsoftware.number.core.inner.Representation.{radianSpellings, sPercent, sPiAlt1}
import com.phasmidsoftware.number.core.inner.Value.{fromInt, fromRational}
import com.phasmidsoftware.number.core.numerical.{FuzzyNumber, GeneralNumber}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should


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

  it should "clean any root whose value is a square or a cube (#934)" in {
    // DERIVED: 4^(1/6) = (2^2)^(1/6) = 2^(1/3); 8^(1/6) = (2^3)^(1/6) = 2^(1/2); 64^(1/6) = 2;
    // 8^(1/3) = 2; 16^(1/8) = 2^(1/2); 5^(1/6) has no simpler form.
    SquareRoot.clean(Some((fromInt(4), AnyRoot(6), None))) shouldBe Some((fromInt(2), CubeRoot, None))
    SquareRoot.clean(Some((fromInt(8), AnyRoot(6), None))) shouldBe Some((fromInt(2), SquareRoot, None))
    SquareRoot.clean(Some((fromInt(64), AnyRoot(6), None))) shouldBe Some((fromInt(2), PureNumber, None))
    SquareRoot.clean(Some((fromInt(8), CubeRoot, None))) shouldBe Some((fromInt(2), PureNumber, None))
    SquareRoot.clean(Some((fromInt(16), AnyRoot(8), None))) shouldBe Some((fromInt(2), SquareRoot, None))
    SquareRoot.clean(Some((fromInt(5), AnyRoot(6), None))) shouldBe Some((fromInt(5), AnyRoot(6), None))
    SquareRoot.clean(Some((fromInt(5), AnyRoot(2), None))) shouldBe Some((fromInt(5), SquareRoot, None))
  }

  it should "raise 4 to the power 1/6 (#934)" in {
    // Wolfram: 4^(1/6) = 2^(1/3) = 1.2599210498948731647...
    val x = FuzzyNumber(fromInt(4), PureNumber, None).power(FuzzyNumber(fromRational(Rational(1, 6)), PureNumber, None))
    x.rep shouldBe CubeRoot
    x.nominalValue shouldBe fromInt(2)
    x.fuzz shouldBe None
    x.scale(PureNumber).maybeNominalDouble.get shouldBe 1.2599210498948732 +- 1E-15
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
    val p = FuzzyNumber.one
    val q: Option[FuzzyNumber] = z map GeneralNumber.protoNumberFunction(p)
    q map (_.render) shouldBe Some("108∧(1/6)")
  }
  // NOTE the point of these is that they are several spellings of ONE representation, so each is
  // pinned both for its own text and for what it parses to. sPiAlt0, sPiAlt2 and sPiAlt3 were
  // pinned here one by one; they are Lexicon.pi now, which every parser shares (#772).
  it should "radianSpellings" in {
    radianSpellings shouldBe Seq(sPi, "π", "pi", "PI", "Radian")
    "π" should not be sPi
    for (w <- radianSpellings) Representation(w) shouldBe Radian
  }
  it should "sPiAlt1" in {
    sPiAlt1 shouldBe "Radian"
    Representation(sPiAlt1) shouldBe Radian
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
    // NOTE the ordinary Greek letter pi, a different character from sPi, fell through to
    // PureNumber here, though the expression and LaTeX parsers both accepted it (#766).
    Representation("π") shouldBe Radian
  }
  it should "sPi" in {
    sPi shouldBe "𝛑"
    Representation(sPi) shouldBe Radian
    FuzzyNumber.pi.rep shouldBe Radian
  }
  it should "sE and sEi" in {
    sE shouldBe "e" // #906: was the italic epsilon, still read as sEItalic
    sEi shouldBe "eⁱ"
    sEItalic shouldBe "\uD835\uDF00"
    Representation(sE) shouldBe NatLog
    Representation(sEItalic) shouldBe NatLog
    Representation(sEi) shouldBe Euler
    Representation(sEiItalic) shouldBe Euler
  }

  // NOTE a "deprecated Factor aliases" block stood here until 1.13.0, checking that `Factor`, its
  // companion alias, `Number.factor`, `NumberLike.maybeFactor` and `CoreContext.factorQualifies`
  // still existed. They were deprecated in 1.11.0 and are removed, so the block went with them.
  // What they forwarded TO is covered above: `Number.pi.rep`, `maybeRep` and `repQualifies`.

  behavior of "the new names the aliases forwarded to"

  it should "answer through rep, maybeRep and repQualifies" in {
    FuzzyNumber.pi.rep shouldBe Radian
    FuzzyNumber.pi.maybeRep shouldBe Some(Radian)
    Representation("pi") shouldBe Radian
    Representation("x") shouldBe PureNumber
    RestrictedContext(Radian).repQualifies(Radian) shouldBe true
    RestrictedContext(Radian).repQualifies(PureNumber) shouldBe false
  }
}
