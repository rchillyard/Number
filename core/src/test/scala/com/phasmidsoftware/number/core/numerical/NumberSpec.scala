package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.inner.Notation.sMinusInfinity
import com.phasmidsoftware.number.core.inner.Rational.r
import com.phasmidsoftware.number.core.misc.CoreExceptionWithCause
import com.phasmidsoftware.number.core.numerical.Field.convertToNumber
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.{NumberIsOrdering, inverse, negate, one, root2, zeroR}
import org.scalatest.flatspec.AnyFlatSpec
import scala.annotation.nowarn
import org.scalatest.matchers.should
import org.scalatest.tagobjects.Slow

import scala.util.{Failure, Left, Try}

class NumberSpec extends AnyFlatSpec with should.Matchers with FuzzyEquality {
//
//  implicit object ExpressionEquality extends Equality[Expression] {
//    def areEqual(a: Expression, b: Any): Boolean = b match {
//      case n: Number => new ExpressionOps(a).compare(Literal(n)) == 0
//      case n: Expression => a.compare(n) == 0
//      case _ => false
//    }
//  }

  private val numberOne = Constants.one
  private val bigOne = BigInt(1)
  private val ratOne = Rational.one
  private val doubleOne = 1.0
  private val bigBigInt = BigInt(2147483648L)
  private val standardFuzz = AbsoluteFuzz[Double](1E-7, Gaussian)
  private val sAlpha = "0.0072973525693(11)"

  behavior of "create"
  it should "yield Right(1)" in {
    val target = FuzzyNumber.create(Right(1))
    target should matchPattern { case FuzzyNumber(_, _, None) => }
    target.nominalValue should matchPattern { case Right(_) => }
  }
  it should "yield Left(Right(bigBigInt))" in {
    val target = FuzzyNumber.create(Left(Right(bigBigInt)))
    target should matchPattern { case FuzzyNumber(_, _, None) => }
    target.nominalValue shouldBe Left(Right(Rational(bigBigInt)))
  }
  it should "yield Right(1, Fuzz)" in {
    val target = FuzzyNumber.create(Right(1), standardFuzz)
    target should matchPattern { case FuzzyNumber(_, _, _) => }
    target.nominalValue should matchPattern { case Left(Left(Some(_))) => }
  }
  it should "yield Right(1, Radian)" in {
    val target = FuzzyNumber.pi
    target should matchPattern { case FuzzyNumber(_, _, None) => }
    target.nominalValue should matchPattern { case Right(_) => }
    target.rep shouldBe Radian
  }
  it should "yield ExactNumber(1, Euler)" in {
    val target = FuzzyNumber(1, Euler, None)
    target should matchPattern { case FuzzyNumber(_, _, None) => }
    target.nominalValue should matchPattern { case Right(_) => }
    target.rep shouldBe Euler
    target.simplify shouldBe FuzzyNumber(-1)
    val lnValue = FuzzyNumber.ln(target)
    lnValue.render shouldBe "-1"
    lnValue shouldBe ComplexPolar(1, FuzzyNumber.pi, 1)
    lnValue.asNumber shouldBe Some(FuzzyNumber(-1))
  }
  it should "yield ExactNumber(1/2, Euler)" in {
    val target = FuzzyNumber(Value.fromRational(Rational.half), Euler, None)
    target should matchPattern { case FuzzyNumber(_, _, None) => }
    target.nominalValue should matchPattern { case Left(Right(Rational.half)) => }
    target.rep shouldBe Euler
    target.simplify shouldBe FuzzyNumber.i
    target.simplify.render shouldBe "i"
    val lnValue = FuzzyNumber.ln(target)
    lnValue shouldBe ComplexPolar(1, FuzzyNumber.piBy2, 1)
    lnValue.asNumber shouldBe Some(FuzzyNumber.i)
  }
  it should "yield Right(1, Radian, Fuzz)" in {
    val target = FuzzyNumber.create(Right(1), Radian, Some(standardFuzz))
    target should matchPattern { case FuzzyNumber(_, _, _) => }
    target.nominalValue should matchPattern { case Left(Left(Some(_))) => }
    target.rep shouldBe Radian
  }

  behavior of "nominalValue"
  it should "yield Right(1)" in {
    val target = FuzzyNumber.create(Right(1))
    target.nominalValue shouldBe Right(1)
  }
  it should "yield Left(Right(bigBigInt))" in {
    val target = FuzzyNumber.create(Left(Right(bigBigInt)))
    target.nominalValue shouldBe Left(Right(Rational(bigBigInt)))
  }

  behavior of "toNominalRational"
  it should "yield Some(1)" in {
    val target = FuzzyNumber.create(Right(1))
    target.toNominalRational shouldBe Some(ratOne)
  }

  behavior of "toString and render"
  it should "yield 1" in {
    val target = FuzzyNumber.create(Right(1))
    target.toString shouldBe "1"
  }
  it should "work for Pi" in {
    FuzzyNumber.pi.toString shouldBe "\uD835\uDED1"
  }
  it should "work for E" in {
    FuzzyNumber.e.toString shouldBe "\uD835\uDF00"
  }
  it should "work for Radian as scalar" in {
    val target = FuzzyNumber.pi.scale(PureNumber)
    // NOTE that:       Pi is 3.1415926535897932384626433...
    // NOTE that:  math.PI is 3.14159265358979323846
    // In IEEE 754 binary, pi is 400921fb54442d18, which is:
    //                        3.141592653589793
    // NOTE (#895) was AbsoluteFuzz(5.0E-16), half the last of the sixteen digits a Double prints, as
    // though 3.141592653589793 had been written down. It is a rounding of pi: half an ULP, a Box.
    // DERIVED: Math.ulp(math.Pi) / 2 = 2^-52 = 2.220446049250313E-16
    target.toString shouldBe "FuzzyNumber(Left(Left(Some(3.141592653589793))),,Some(AbsoluteFuzz(2.220446049250313E-16,Box)))"
    target.render shouldBe "3.141592653589793≈" // #900: its fuzz is noise; was "3.141592653589793*"
  }
  it should "work for E as scalar (rel fuzzy)" in {
    val target = FuzzyNumber.e.scale(PureNumber)
    val w = target.render
    w should startWith("2.7182818284590") // #874: the places never understate the fuzz; was "2.718281828459045" // NOTE relaxed this slightly because it doesn't satisfy CircleCI
  }
  it should "work for 1 scaled as Radian" in {
    FuzzyNumber.one.scale(Radian).render shouldBe "0.3183098861837907≈\uD835\uDED1" // #900: was "0.3183098861837907*𝛑"
  }
  it should "work for E∧2" in {
    val target = FuzzyNumber.e `doPower` 2
    target.toString shouldBe "\uD835\uDF00\u00B2"
  }
  it should "work for E∧3" in {
    val target = FuzzyNumber.e `doPower` 3
    target.toString shouldBe "\uD835\uDF00\u00B3"
  }
  it should "work for E∧4" in {
    val target = FuzzyNumber.e `doPower` 4
    target.toString shouldBe "\uD835\uDF00\u2074"
  }
  it should "work for E∧10" in {
    val target = FuzzyNumber.e `doPower` 10
    target.toString shouldBe "\uD835\uDF00∧10"
  }
  it should "work for square root E" in {
    val target = FuzzyNumber.e.sqrt
    target.toString shouldBe "√\uD835\uDF00"
  }
  it should "work for i" in {
    val target = FuzzyNumber.i
    target.toString shouldBe "i"
  }
  it should "work for e∧ix" in {
    val target = FuzzyNumber(1, Euler, None)
    target.toString shouldBe "e∧i\uD835\uDED1"
  }

  behavior of "normalize"
  it should "work for E as scalar (abs fuzzy)" in {
    val target = FuzzyNumber.e.scale(PureNumber).normalize
    target.render should startWith("2.7182818284590") // #874: was substring(0, 17), "2.718281828459045"
  }
  it should "work for E∧2 as RealField" in {
    // NOTE (#873) e² is "𝜀²": until #873 this was written "2𝜀", which is now 2e.
    val target = FuzzyNumber("\uD835\uDF00²").normalize.asInstanceOf[RealField]
    target.x.scale(PureNumber).render shouldBe "7.3890560989307*" // #874: a Box is marked; was "7.3890560989306500[95]"
  }
  it should "work for E, SquareRoot" in {
    val target = FuzzyNumber(math.E * math.E)
    val result = target.sqrt.normalize.asInstanceOf[RealField]
    result.render shouldBe "2.71828182845905*" // #874: a Box is marked; was "2.7182818284590450[35]"
  }
  it should "work for NatLog, SquareRoot" taggedAs Slow in {
    val target = FuzzyNumber.e
    val result: Field = target.scale(SquareRoot).normalize
    result.render `startsWith` "2.7182818284590" shouldBe true // #874: was "2.718281828459045"
    //result should ===(expected)
    //Literal(result) should ===(expected) Literal doesn't work here. I'll study this later.
//    convertFieldToExpression(result) should ===(expected)
  }
  // NOTE same issues as previous test
  it should "work for NatLog, SquareRoot approx" taggedAs Slow in {
    val target = FuzzyNumber.e
    val expected = FuzzyNumber(math.E * math.E, SquareRoot)
    val normalized = target.scale(SquareRoot).normalize
    normalized match {
      case r: RealField =>
//        r.render shouldBe "2.7182818284590455[98]"
        r.render should startWith("2.7182818284590") // #874: was substring(0, 17), "2.718281828459045"
        r.x should ===(expected)
      case c: Complex =>
        fail(s"not expecting: $c")
    }
  }
  it should "multiply root2 and root2" in {
    (root2 `multiply` Constants.root2).normalize shouldBe Constants.two
  }
  it should "multiply e and e" in {
    val eSquared: Field = (Constants.e `multiply` Constants.e).normalize
    eSquared match {
      case RealField(x) =>
        x.rep shouldBe NatLog
        x.nominalValue shouldBe Value.fromInt(2)
      case _ =>
        fail("multiply e and e")
    }
  }
  it should "multiply e and pi" in {
    val ePi: Field = (Constants.e `multiply` Constants.pi).normalize
    ePi match {
      case RealField(x) =>
        x.rep shouldBe PureNumber
        x.toNominalDouble.get should be(8.539734222673568 +- 1e-10)
      case _ =>
        fail("multiply e and e")
    }
  }
  it should "multiply pi and e" in {
    val ePi: Field = (Constants.pi `multiply` Constants.e).normalize
    ePi match {
      case RealField(x) =>
        // CONSIDER should the representation by Radian, with a nominal value of 2.718? (#385)
        x.rep shouldBe PureNumber
        x.toNominalDouble.get should be(8.539734222673568 +- 1e-10)
      case _ =>
        fail("multiply e and e")
    }
  }

  // NOTE Looks like this is fixed (problem with handling roots)
  it should "multiply sin by sin" in {
    val piBy4 = FuzzyNumber.pi `doDivide` 4
    val sinePiBy4 = piBy4.sin
    val oneHalf = sinePiBy4 `doMultiply` sinePiBy4
    oneHalf.normalize shouldBe FuzzyNumber.two.invert
  }
  it should "work for easy Rational" in {
    val z = FuzzyNumber(Rational(9, 4)).sqrt
    z.normalize shouldBe RealField(Rational(3, 2))
  }

  behavior of "toDouble"
  it should "yield 1" in {
    val target = FuzzyNumber.create(Right(1))
    target.toNominalDouble shouldBe Some(doubleOne)
  }

  behavior of "isValid"
  it should "yield true for 1" in {
    val target = FuzzyNumber.create(Right(1))
    target.isValid shouldBe true
  }
  it should "yield false for None" in {
    val target = FuzzyNumber.create(Left(Left(None)))
    target.isValid shouldBe false
  }

  behavior of "parse"
  it should "work for 1" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1")
    xy.get shouldBe FuzzyNumber.create(Right(1))
  }
  it should "work for 3/2" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("3/2")
    xy.get shouldBe FuzzyNumber.create(Left(Right(Rational(3, 2))))
  }
  it should "work for 3.1415927*" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("3.1415927*")
    xy.get shouldBe FuzzyNumber(Left(Right(Rational(31415927, 10000000))), PureNumber, Some(AbsoluteFuzz(0.00000005, Box)))
  }
  it should "work for BigInt" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("2147483648")
    xy.get shouldBe FuzzyNumber.create(Left(Right(bigBigInt)))
  }
  it should "work for Radian" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1" + Notation.sPi)
    xy.get shouldBe FuzzyNumber(Radian)
  }
  it should "work for pi" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1pi")
    xy.get shouldBe FuzzyNumber(Radian)
  }
  it should "work for the Greek letter pi (#766)" in {
    FuzzyNumber.parse("1π").get shouldBe FuzzyNumber(Radian)
    FuzzyNumber.parse("2π").get shouldBe FuzzyNumber(2, Radian)
  }
  it should "work for e" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1" + Notation.sE)
    xy.get shouldBe FuzzyNumber(1, NatLog)
  }
  it should "fail with x" in {
    FuzzyNumber.parse("1x") should matchPattern { case Failure(_) => }
  }
  it should """fail for """"" in {
    FuzzyNumber.parse("") should matchPattern { case Failure(_) => }
  }

  behavior of "apply"
  it should """fail for """"" in {
    an[CoreExceptionWithCause] should be thrownBy FuzzyNumber("")
  }
  it should """work for "1"""" in {
    val target = FuzzyNumber("1")
    target.nominalValue shouldBe Right(1)
  }
  // NOTE apply(String) keeps the string's own representation, which apply(String, Representation) cannot (#349).
  it should """keep the representation of "2𝛑", which apply(String, PureNumber) would relabel""" in {
    FuzzyNumber("2𝛑") shouldBe FuzzyNumber(2, Radian)
    FuzzyNumber("2𝛑", PureNumber) shouldBe FuzzyNumber(2)
  }
  it should """work for "2147483648"""" in {
    val target = FuzzyNumber("2147483648")
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(bigBigInt)))
  }
  it should """work for "3.1415927*"""" in {
    val target = FuzzyNumber("3.1415927*")
    target.isExact shouldBe false
    target.nominalValue shouldBe Left(Left(Some(3.1415927)))
  }
  it should "work for 3.1416" in {
    val target = FuzzyNumber(3.1416)
    target.isExact shouldBe false
    target shouldEqual FuzzyNumber(Rational(3927, 1250))
  }
  it should """work for "𝛑" """ in {
    val target = FuzzyNumber("\uD835\uDED1")
    target.isExact shouldBe true
    target.nominalValue shouldBe Right(1)
    target.rep shouldBe Radian
  }
  it should "work for 1" in {
    val target = FuzzyNumber.one
    target.isExact shouldBe true
    target.nominalValue shouldBe Right(1)
  }
  it should "work for bigBigInt" in {
    val target = FuzzyNumber(bigBigInt)
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(bigBigInt)))
  }
  it should "work for Rational(1,2)" in {
    val target = FuzzyNumber(Rational(1, 2))
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(1, 2)))
  }
  it should "work for math.pi" in {
    val target = FuzzyNumber(Math.PI)
    target.isExact shouldBe false
    target shouldEqual FuzzyNumber(Rational(3141592653589793L, 1000000000000000L))
  }
  it should "work for nothing" in {
    val target = FuzzyNumber()
    target.nominalValue shouldBe Left(Left(None))
  }
  it should "work for BigDecimal(3.1415927)" in {
    val target = FuzzyNumber(BigDecimal(3.1415927))
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(31415927, 10000000)))
  }
  it should "work for 3.1415927" in {
    val target = FuzzyNumber(3.1415927)
    target.isExact shouldBe false
    target shouldEqual FuzzyNumber(Rational(31415927, 10000000))
  }
  it should """work for 3.1415926535897932384626433""" in {
    val target = FuzzyNumber(3.1415926535897932384626433)
    target.isExact shouldBe false
    target shouldEqual FuzzyNumber(Rational(3141592653589793L, 1000000000000000L))
  }
  it should "work for 0.5" in {
    val target = FuzzyNumber(0.5)
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(1, 2)))
  }
  it should "work for 1.23" in {
    val target = FuzzyNumber(1.23)
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(123, 100)))
  }
  it should "work for 1.234" in {
    val target = FuzzyNumber(1.234)
    target.isExact shouldBe false
    target.nominalValue shouldBe Left(Left(Some(1.234)))
    target.toString shouldBe "FuzzyNumber(Left(Left(Some(1.234))),,Some(AbsoluteFuzz(5.0E-4,Box)))"
    target.render shouldBe "1.234*"
  }
  it should "work for 1.23400" in {
    val target = FuzzyNumber(1.23400)
    target.isExact shouldBe false
    target.nominalValue shouldBe Left(Left(Some(1.234)))
    target.render shouldBe "1.234*"
  }
  it should "support exact strings" in {
    val target = FuzzyNumber("3.141592700")
    target.isExact shouldBe true
    target should matchPattern { case FuzzyNumber(_, _, None) => }
    target.nominalValue shouldBe Left(Right(Rational(31415927, 10000000)))
  }

  // NOTE the ~ operator is deprecated (#900); these cover it until it goes in 1.15.0.
  behavior of "the ~ operator on Double"
  it should "get mu" in {
    @nowarn("cat=deprecation")
    def mu: FuzzyNumber = {
      import FuzzyNumber.~
      1836.15267343 ~ 11
    }
    val x = mu
    x.isExact shouldBe false
    x.render shouldBe "1836.15267343(11)"
    RealField(x) shouldEqual Constants.mu
  }
  it should "get G using the ~ operator on String" in {
    @nowarn("cat=deprecation")
    def g: scala.util.Try[FuzzyNumber] = {
      import FuzzyNumber.~
      "6.67430E-11" ~ 15
    }
    val xy = g
    xy.isSuccess shouldBe true
    val x = xy.get
    x.isExact shouldBe false
    // NOTE a match rather than asInstanceOf (#244), so a wrong type fails with its value.
    x.fuzz shouldBe Some(AbsoluteFuzz(1.5E-15, Gaussian))
    RealField(x) shouldEqual Constants.G // "6.67430(15)E-11"
    x.render shouldBe "6.67430(15)E-11"
  }
  it should "get alpha" in {
    @nowarn("cat=deprecation")
    def alpha: FuzzyNumber = {
      import FuzzyNumber.~
      0.0072973525693 ~ 11
    }
    val x = alpha
    x.isExact shouldBe false
    x shouldEqual FuzzyNumber(sAlpha)
    x.render shouldBe "0.0072973525693(11)"
  }

  behavior of "specialize"
  it should "work for 1" in {
    val target = FuzzyNumber.one
    target.specialize.nominalValue shouldBe Right(1)
  }
  it should "work for BigInt 1" in {
    val target = FuzzyNumber.create(Left(Right(Rational(bigOne))), PureNumber)
    target.specialize.nominalValue shouldBe Right(1)
  }
  it should "work for BigInt(1+Int.MaxValue)" in {
    val bigInt = BigInt(1L + Int.MaxValue)
    val target = FuzzyNumber(bigInt)
    target.specialize.nominalValue shouldBe Left(Right(Rational(bigInt)))
  }
  it should "work for Rational(1)" in {
    val target = FuzzyNumber.create(Left(Right(ratOne)), PureNumber)
    target.specialize.nominalValue shouldBe Right(1)
  }
  it should "work for Rational.half" in {
    val target = FuzzyNumber(Rational.half)
    target.specialize.nominalValue shouldBe Left(Right(Rational(1, 2)))
  }
  it should "work for 0.5" in {
    val target = FuzzyNumber(0.5)
    target.specialize.nominalValue shouldBe Left(Right(Rational(1, 2)))
  }
  it should "work for 1.0" in {
    val target = FuzzyNumber(doubleOne)
    target.specialize.nominalValue shouldBe Right(1)
  }
  it should "work for nothing" in {
    val target = FuzzyNumber()
    target.specialize.nominalValue shouldBe Left(Left(None))
  }

  behavior of "scale"
  it should "work for PureNumber, PureNumber" in {
    val target = FuzzyNumber.one
    target.scale(PureNumber) shouldBe FuzzyNumber.one
  }
  it should "work for Radian, Radian" in {
    val target = FuzzyNumber(1, Radian)
    target.scale(Radian) shouldBe target
  }
  it should "work for PureNumber, Radian" in {
    val target = FuzzyNumber.one
    target.scale(Radian) should ===(FuzzyNumber(1 / Math.PI, Radian))
  }
  it should "work for Radian, PureNumber" in {
    val target = FuzzyNumber(1, Radian)
    target.scale(PureNumber) should ===(FuzzyNumber(Math.PI))
  }
  it should "work for PureNumber, NatLog" in {
    val target = FuzzyNumber.one
    val result = target.scale(NatLog).simplify
    // NOTE that the simplify method brings this back to being just one.
    result shouldBe FuzzyNumber.one
  }
  it should "work for NatLog, PureNumber" in {
    val target = FuzzyNumber(1, NatLog)
    target.scale(PureNumber) should ===(FuzzyNumber(Math.E))
  }
  it should "work for 2E, PureNumber" in {
    val target = FuzzyNumber(2, NatLog)
    val actual: FuzzyNumber = target.scale(PureNumber)
    val expected: FuzzyNumber = FuzzyNumber(Math.E) `doPower` 2
    actual should ===(expected)
  }
  it should "work for 2E, PureNumber but comparing against NatLog * NatLog" in {
    val target = FuzzyNumber(2, NatLog)
    val actual: FuzzyNumber = target.scale(PureNumber)
    val expected: FuzzyNumber = FuzzyNumber(Math.E) `doMultiply` FuzzyNumber(Math.E)
    actual should ===(expected)
  }
  it should "work for PureNumber, 2E (same as before but with parameters to === reversed" in {
    val target = FuzzyNumber(2, NatLog)
    val actual: FuzzyNumber = target.scale(PureNumber)
    val expected: FuzzyNumber = FuzzyNumber(Math.E) `doPower` 2
    expected should ===(actual)
  }
  it should "work for PureNumber, 2E (same as before but using NatLog * NatLog and parameters to === reversed" in {
    val target = FuzzyNumber(2, NatLog)
    val actual: FuzzyNumber = target.scale(PureNumber)
    val expected: FuzzyNumber = FuzzyNumber(Math.E) `doMultiply` FuzzyNumber(Math.E)
    expected should ===(actual)
  }
  it should "work for NatLog, Radian" in {
    val target = FuzzyNumber(1, NatLog)
    val expected = FuzzyNumber(Math.E / Math.PI, Radian)
    val result = target.scale(Radian)
    result should ===(expected)
  }
  it should "work for Radian, NatLog" in {
    val target = FuzzyNumber(1, Radian)
    val expected = FuzzyNumber(math.log(Math.PI), NatLog)
    val result = target.scale(NatLog)
    result === expected shouldBe true
  }
  it should "work for Log2, PureNumber" in {
    val target = FuzzyNumber(Rational.half, Log2)
    target.render shouldBe "√2"
    val expected = FuzzyNumber(math.sqrt(2), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for Log10, PureNumber" in {
    val target = FuzzyNumber(Rational.half, Log10)
    target.render shouldBe "√10"
    val expected = FuzzyNumber(math.sqrt(10), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for Log2, NatLog" in {
    import Rational.RationalOps
    val target = FuzzyNumber(1 :/ 2, Log2)
    target.render shouldBe "√2"
    val expected = FuzzyNumber(math.log(math.sqrt(2)), NatLog)
    val result = target.scale(NatLog)
    result should ===(expected)
  }
  it should "work for SquareRoot, PureNumber" in {
    val target = FuzzyNumber(Rational.two, SquareRoot)
    target.render shouldBe "√2"
    val expected = FuzzyNumber(math.sqrt(2), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for Root2s" in {
    val target = FuzzyNumber(Rational.two, SquareRoot)
    target.render shouldBe "√2"
    val expected = FuzzyNumber(math.sqrt(2), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for CubeRoot, PureNumber" in {
    val target = FuzzyNumber(Rational.two, CubeRoot)
    target.render shouldBe "∛2"
    val expected = FuzzyNumber(math.pow(2, 1.0 / 3), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for SquareRoot, CubeRoot" in {
    val target = FuzzyNumber(4, SquareRoot)
    target.render shouldBe "√4"
    val expected = FuzzyNumber(8, CubeRoot)
    val result = target.scale(CubeRoot)
    result shouldBe expected
  }
  it should "work for PureNumber, SquareRoot" in {
    val target = FuzzyNumber(3)
    val expected = FuzzyNumber(3)
    val result = target.scale(SquareRoot).simplify
    result shouldBe expected
    result.toString shouldBe "3"
  }

  behavior of "alignRepresentations"
  it should "work for PureNumber, PureNumber" in {
    val target = FuzzyNumber.one
    target.asInstanceOf[FuzzyNumber].alignRepresentations(FuzzyNumber(2)) shouldBe(FuzzyNumber.one, FuzzyNumber(2))
  }
  it should "work for PureNumber, Radian" in {
    val target = FuzzyNumber.one
    val (p, q) = target.asInstanceOf[FuzzyNumber].alignRepresentations(FuzzyNumber(2, Radian))
    p shouldBe FuzzyNumber.one
    q shouldEqual FuzzyNumber(2 * Math.PI)
  }
  it should "work for Radian, PureNumber" in {
    val target = FuzzyNumber(2, Radian)
    val (f, x) = target.asInstanceOf[FuzzyNumber].alignRepresentations(FuzzyNumber.one)
    f shouldEqual FuzzyNumber(2 * Math.PI)
    x shouldBe FuzzyNumber.one
  }
  it should "work for Radian, Radian" in {
    val target = FuzzyNumber(1, Radian)
    target.asInstanceOf[FuzzyNumber].alignRepresentations(FuzzyNumber(2, Radian)) shouldBe(FuzzyNumber(1, Radian), FuzzyNumber(2, Radian))
  }

  behavior of "alignValueTypes"
  it should "work for Int,Int" in {
    val target = FuzzyNumber.one
    target.asInstanceOf[FuzzyNumber].alignValueTypes(FuzzyNumber(2).asInstanceOf[FuzzyNumber]) shouldBe(FuzzyNumber.one, FuzzyNumber(2))
  }
  it should "work for Int Int(Radian)" in {
    val target: FuzzyNumber = FuzzyNumber.one.asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(1, Radian)) shouldBe(FuzzyNumber.one, FuzzyNumber(1, Radian))
  }
  it should "work for Int,BigInt" in {
    val target = FuzzyNumber.one.asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(bigBigInt)) shouldBe(FuzzyNumber(bigBigInt), FuzzyNumber(bigOne))
  }
  it should "work for BigInt,Int" in {
    val target = FuzzyNumber(bigOne).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(2)) shouldBe(FuzzyNumber(bigOne), FuzzyNumber(BigInt(2)))
  }
  it should "work for Int,Rational" in {
    val target = FuzzyNumber.one.asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(Rational(2, 3))) shouldBe(FuzzyNumber(Rational(2, 3)), FuzzyNumber(Rational(1)))
  }
  it should "work for Rational,Int" in {
    val target = FuzzyNumber(Rational(1)).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(2)) shouldBe(FuzzyNumber(Rational(1)), FuzzyNumber(Rational(2)))
  }
  it should "work for Int,Double" in {
    val target = FuzzyNumber.one.asInstanceOf[FuzzyNumber]
    val (p, q) = target.alignValueTypes(FuzzyNumber(Math.PI))
    p should ===(FuzzyNumber(Math.PI))
    q should ===(FuzzyNumber(doubleOne))
  }
  it should "work for Double,Int" in {
    val target = FuzzyNumber(doubleOne).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(2)) shouldBe(FuzzyNumber(doubleOne), FuzzyNumber(2.0))
  }
  it should "work for Int,None" in {
    val target = FuzzyNumber.one.asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber()) shouldBe(FuzzyNumber(), FuzzyNumber())
  }
  it should "work for None,Int" in {
    val target = FuzzyNumber().asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(2)) shouldBe(FuzzyNumber(), FuzzyNumber())
  }
  it should "work for BigInt,BigInt" in {
    val target = FuzzyNumber(bigOne).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(BigInt(2))) shouldBe(FuzzyNumber(bigOne), FuzzyNumber(BigInt(2)))
  }
  it should "work for BigInt,Rational" in {
    val target = FuzzyNumber(bigOne).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(Rational(2, 3))) shouldBe(FuzzyNumber(Rational(2, 3)), FuzzyNumber(Rational(1)))
  }
  it should "work for Rational,BigInt" in {
    val target = FuzzyNumber(Rational(1)).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(BigInt(2))) shouldBe(FuzzyNumber(Rational(1)), FuzzyNumber(Rational(2)))
  }
  it should "work for BigInt,Double" in {
    val target = FuzzyNumber(bigOne).asInstanceOf[FuzzyNumber]
    val (p, q) = target.alignValueTypes(FuzzyNumber(Math.PI))
    p should ===(FuzzyNumber(Math.PI))
    q should ===(FuzzyNumber(doubleOne))
  }
  it should "work for Double,BigInt" in {
    val target = FuzzyNumber(doubleOne).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(BigInt(2))) shouldBe(FuzzyNumber(doubleOne), FuzzyNumber(2.0))
  }
  it should "work for BigInt,None" in {
    val target = FuzzyNumber(bigOne).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber()) shouldBe(FuzzyNumber(), FuzzyNumber())
  }
  it should "work for None,BigInt" in {
    val target = FuzzyNumber().asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(BigInt(2))) shouldBe(FuzzyNumber(), FuzzyNumber())
  }
  it should "work for Rational,Rational" in {
    val target = FuzzyNumber(Rational(1)).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(Rational(2))) shouldBe(FuzzyNumber(Rational(1)), FuzzyNumber(Rational(2)))
  }
  it should "work for Rational,Double" in {
    val target = FuzzyNumber(Rational(1)).asInstanceOf[FuzzyNumber]
    val (p, q) = target.alignValueTypes(FuzzyNumber(Math.PI))
    p should ===(FuzzyNumber(Math.PI))
    q should ===(FuzzyNumber(doubleOne))
  }
  it should "work for Double,Rational" in {
    val target = FuzzyNumber(doubleOne).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(Rational(2))) shouldBe(FuzzyNumber(doubleOne), FuzzyNumber(2.0))
  }
  it should "work for Rational,None" in {
    val target = FuzzyNumber(Rational(1)).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber()) shouldBe(FuzzyNumber(), FuzzyNumber())
  }
  it should "work for None,Rational" in {
    val target = FuzzyNumber().asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(Rational(2))) shouldBe(FuzzyNumber(), FuzzyNumber())
  }
  it should "work for Double,Double" in {
    val target = FuzzyNumber(doubleOne).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(2.0)) shouldBe(FuzzyNumber(doubleOne), FuzzyNumber(2.0))
  }
  it should "work for Double,None" in {
    val target = FuzzyNumber(doubleOne).asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber()) shouldBe(FuzzyNumber(), FuzzyNumber())
  }
  it should "work for None,Double" in {
    val target = FuzzyNumber().asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber(2.0)) shouldBe(FuzzyNumber(), FuzzyNumber())
  }
  it should "work for None,None" in {
    val target = FuzzyNumber().asInstanceOf[FuzzyNumber]
    target.alignValueTypes(FuzzyNumber()) shouldBe(FuzzyNumber(), FuzzyNumber())
  }

  behavior of "plus"
  it should "add 1 and 2" in {
    val x = numberOne
    val y = Constants.two
    (x `add` y) shouldBe RealField(3)
  }
  it should "add BigInt 1 and 2" in {
    val x = FuzzyNumber(bigOne)
    val y = Constants.two
    (x `add` y) shouldBe RealField(3)
  }
  it should "add Rational 1 and 2" in {
    val x = FuzzyNumber(ratOne)
    val y = Constants.two
    (x `add` y) shouldBe RealField(3)
  }
  it should "add Double 1 and 2" in {
    val x = FuzzyNumber(doubleOne)
    val y = Constants.two
    (x `add` y) shouldBe RealField(3)
  }
  it should "add Double 1 and Radian" in {
    val x = FuzzyNumber(doubleOne)
    val y = RealField(FuzzyNumber(1, Radian))
    convertToNumber(x `add` y) should ===(FuzzyNumber(Math.PI + 1))
  }
  it should "add Radian and 2Pi" in {
    val x = FuzzyNumber(1, Radian)
    val y = RealField(FuzzyNumber(2, Radian))
    convertToNumber(x `add` y) shouldBe FuzzyNumber(3, Radian)
  }
  it should "add 1 to pi" in {
    val x1 = FuzzyNumber.one
    val x2 = Constants.pi
    // NOTE the fuzz widened when a dyadic operation began to state its own rounding (#702).
    // It was "4.141592653589793*", i.e. a fuzz too fine to render: adding 1 to pi rounds, and
    // one unit roundoff of 4.14 is 4.6E-16.
    // NOTE it widened again at #750, from [38] to [68], and the cause is the SHAPE rather than
    // the arithmetic. Both terms here are double-precision noise -- pi's own 5.0E-16 and the
    // addition's own 4.6E-16, each about one ULP of the value it belongs to -- so Rule 1 is
    // exactly the rule they should meet, and it preserves the Box. Until #750 the gate was a
    // fixed 4.44E-16 whatever the value, so at 4.14 these missed it, went to the full
    // convolution and came back a Trapezoid; a Trapezoid states less of its half-width at one
    // sigma than a Box does, which is why the rendered figure was smaller.
    (x1 `add` x2).render shouldBe "4.141592653589793≈" // #900: noise is marked ≈; #874 had "4.14159265358979*", #591 "4.141592653589793*", and before that "4.14159265358979300[68]"
  }
  it should "add 1 to e" in {
    val x1 = FuzzyNumber.one
    val x2 = Constants.e
    (x1 `add` x2) should ===(RealField(3.7182818284590450))
  }
  it should "add 1 to √2" in {
    val x1 = FuzzyNumber.one
    val x2 = Constants.root2
    (x1 `add` x2) should ===(RealField(2.414213562373095))
  }
  it should "add 1 to √3" in {
    val x1 = FuzzyNumber.one
    val x2 = RealField(FuzzyNumber.root3)
    (x1 `add` x2) should ===(RealField(2.732050807568878))
  }
  it should "add 1 to √5" in {
    val x1 = FuzzyNumber.one
    val x2 = RealField(FuzzyNumber.root5)
    (x1 `add` x2) should ===(RealField(3.23606797749979))
  }
  it should "add pi to -pi" in {
    val x1: FuzzyNumber = FuzzyNumber.pi
    val x2: FuzzyNumber = negate(x1)
    (x1 `doAdd` x2) shouldBe zeroR
  }

  behavior of "minus"
  it should "negate 1" in {
    val x = numberOne
    -x shouldBe Constants.minusOne
  }
  it should "negate BigInt 1" in {
    val x = FuzzyNumber(bigOne)
    -x shouldBe RealField(FuzzyNumber(BigInt(-1)))
  }
  it should "negate Rational 1" in {
    val x = FuzzyNumber(ratOne)
    -x shouldBe RealField(FuzzyNumber(Rational(-1)))
  }
  it should "negate Double 1" in {
    val x = FuzzyNumber(doubleOne)
    -x shouldBe RealField(-doubleOne)
  }

  behavior of "subtract"
  it should "subtract 1 from 2" in {
    val x = Constants.two
    val y = numberOne
    (x `add` -y) shouldBe numberOne
  }
  it should "subtract BigInt 1 from 2" in {
    val x = FuzzyNumber(BigInt(2))
    val y = numberOne
    (x `add` -y) shouldBe numberOne
  }
  it should "subtract Rational 1 from 2" in {
    val x = FuzzyNumber(Rational(2))
    val y = numberOne
    (x `add` -y) shouldBe numberOne
  }
  it should "subtract Double 1 from 2" in {
    val x = FuzzyNumber(2.0)
    val y = numberOne
    (x `add` -y) shouldBe numberOne
  }

  behavior of "multiply"
  it should "multiply 1 and 2" in {
    val x = numberOne
    val y = Constants.two
    (x `multiply` y) shouldBe Constants.two
  }
  it should "multiply BigInt 1 and 2" in {
    val x = FuzzyNumber(bigOne)
    val y = Constants.two
    (x `multiply` y) shouldBe Constants.two
  }
  it should "multiply Rational 1 and 2" in {
    val x = FuzzyNumber(Rational(1))
    val y = Constants.two
    (x `multiply` y) shouldBe Constants.two
  }
  it should "multiply Double 1 and 2" in {
    val x = FuzzyNumber(doubleOne)
    val y = Constants.two
    (x `multiply` y) shouldBe Constants.two
  }
  it should "multiply 2 and Radian" in {
    val x = Constants.two
    val y = RealField(FuzzyNumber(1, Radian))
    (x `multiply` y).isSame(RealField(FuzzyNumber.zeroR))
  }
  it should "multiply Radian and 2" in {
    val x = FuzzyNumber(1, Radian)
    val y = Constants.two
    (x `multiply` y).`isSame`(RealField(FuzzyNumber.zeroR))
  }
  it should "multiply rational by Int" in {
    val target = FuzzyNumber("3/5")
    val nineTenths = target.doMultiple(Rational("3/2"))
    nineTenths.toNominalRational shouldBe Some(Rational("9/10"))
    nineTenths.doMultiple(10) shouldBe FuzzyNumber(9)
  }

  behavior of "invert"
  it should "invert 1" in {
    val x = numberOne
    x.invert shouldBe numberOne
  }
  it should "invert BigInt 1" in {
    val x = FuzzyNumber(bigOne)
    x.invert shouldBe numberOne
  }
  it should "invert 2" in {
    val x = Constants.two
    x.invert shouldBe RealField(Rational.half)
  }
  it should "invert BigInt 2" in {
    val x = FuzzyNumber(BigInt(2))
    x.invert shouldBe RealField(Rational.half)
  }
  it should "invert Rational 2" in {
    val x = FuzzyNumber(Rational.two)
    x.invert shouldBe RealField(Rational.half)
  }
  it should "invert Double pi" in {
    val x = FuzzyNumber(Math.PI)
    x.invert should ===(RealField(1 / Math.PI))
  }

  behavior of "division"
  it should "divide 1 by 2" in {
    val x = numberOne
    val y = Constants.two
    (x `divide` y) shouldBe Constants.half
  }
  it should "divide BigInt 1 by 2" in {
    val x = FuzzyNumber(bigOne)
    val y = Constants.two
    (x `divide` y) shouldBe Constants.half
  }
  it should "divide Rational 1 by 2" in {
    val x = FuzzyNumber(Rational(1))
    val y = Constants.two
    (x `divide` y) shouldBe Constants.half
  }
  it should "divide Double 1 by Double Radian" in {
    val x = FuzzyNumber(doubleOne)
    val y = RealField(FuzzyNumber(Math.PI))
    convertToNumber(x `divide` y) should ===(FuzzyNumber(1 / Math.PI))
  }

  // ASIDE what is this ** operator?
  behavior of "**"
  it should "work for 2∧2" in {
    val target = Constants.two
    (target `power` 2) shouldBe RealField(4)
  }

  behavior of "power"
  it should "work for squaring PureNumber" in {
    val target = FuzzyNumber.two
    val number = target.power(2)
    number shouldBe FuzzyNumber(4)
  }
  it should "work for squaring SquareRoot" in {
    val target = FuzzyNumber.root2
    RealField(target.power(2)).`isSame`(Constants.two)
  }
  it should "work for squaring CubeRoot" in {
    val target = FuzzyNumber.root3
    RealField(target.power(2)).`isSame`(RealField(3))
  }
  it should "work for cubing cube-root2" in {
    val target = FuzzyNumber(2, CubeRoot)
    target.power(3) shouldBe FuzzyNumber.two
  }
  it should "work for squaring NatLog" in {
    val target = FuzzyNumber(Rational.half, NatLog)
    target.power(2) shouldBe FuzzyNumber.e
  }
  it should "work for squaring Log2" in {
    val target = FuzzyNumber(Rational.half, Log2) // square root of 2
    val result = target.power(2) // 2
    result shouldBe FuzzyNumber(1, Log2)
    // NOTE this should actually be equal to just plain old Number.two (need to simplify result).
    result should ===(FuzzyNumber.two)
  }
  it should "power by one half" in {
    val x = FuzzyNumber("1.643(1)")
    val pi = (x `multiply` RealField(6)) `power` FuzzyNumber.half
    pi should matchPattern { case ComplexPolar(_, `zeroR`, 2) => }
    pi.render shouldBe "±3.1397452125928944±0.03%"
  }
  it should "sqrt" in {
    val x = FuzzyNumber("1.643(1)")
    val pi = FuzzyNumber.sqrt(x `doMultiple` 6)
    pi should matchPattern { case FuzzyNumber(_, _, _) => }
    // DERIVED: 6 x (1.643 ± 0.001) = 9.858 ± 0.006, so the root is ± 0.006/9.858/2 = 0.03%; "3.13975(16)" kept the 0.001 unscaled (#885).
    pi.render shouldBe "3.1397452125928944±0.03%"
  }
  it should "power 1/2" in {
    val x = FuzzyNumber("1.643(1)")
    val pi = (x `doMultiple` 6) `power` FuzzyNumber.half
    pi should matchPattern { case FuzzyNumber(_, _, _) => }
    // DERIVED: 6 x (1.643 ± 0.001) = 9.858 ± 0.006, so the root is ± 0.006/9.858/2 = 0.03%; "3.13975(16)" kept the 0.001 unscaled (#885).
    pi.render shouldBe "3.1397452125928944±0.03%"
  }
  // NOTE #681. Since #682 a fuzzy Number always holds a Double, so toNominalRational answers None for
  // every inexact exponent and all of these arrive at the None branch of GeneralNumber.power. That
  // branch used to compute math.pow on the two nominal Doubles and throw the exponent's Fuzziness away:
  // the answer then carried only the fuzz invented from the width of the resulting Double, or, when
  // that Double was a round number, specialized to an Int and called itself exact.
  it should "carry an inexact exponent into the result (#681)" in {
    val z = FuzzyNumber(2) `doPower` FuzzyNumber("0.5*")
    z.isExact shouldBe false
    // By the generalized power rule the exponent contributes ln(x) times its own absolute fuzz:
    // ln(2) * 0.05 = 3.4657%, relative. 2^0.45 = 1.36604 and 2^0.55 = 1.46409 bracket √2 = 1.41421.
    z.fuzz match {
      case Some(RelativeFuzz(t, Box)) =>
        t shouldBe (math.log(2) * 0.05 +- 1E-12)
      case f =>
        fail(s"expected a relative Box fuzz but got $f")
    }
  }
  it should "not call an inexact exponent exact when the answer is a round number (#681)" in {
    // This is the plainest form of the defect: the Double 4.0 specialized to an exact Int 4.
    val z = FuzzyNumber(2) `doPower` FuzzyNumber("2.0*")
    z.isExact shouldBe false
    z.render shouldBe "4.0±3.5%"
  }
  it should "carry an inexact exponent that is not one half (#681)" in {
    // 333/1000 took the same path, so this is not the ½ special case.
    val z = FuzzyNumber(8) `doPower` FuzzyNumber("0.333*")
    z.isExact shouldBe false
    z.fuzz match {
      case Some(RelativeFuzz(t, Box)) =>
        t shouldBe (math.log(8) * 0.0005 +- 1E-12)
      case f =>
        fail(s"expected a relative Box fuzz but got $f")
    }
  }
  it should "raise the value of the base, not its nominal value (#681)" in {
    // The same branch read the base's nominal value and ignored its Representation, so pi (which is
    // Number(1, Radian)) was raised as though it were 1, and π ∧ 0.5* answered an exact 1.
    val z = FuzzyNumber.pi `doPower` FuzzyNumber("0.5*")
    z.isExact shouldBe false
    z.toNominalDouble.get shouldBe (math.sqrt(math.Pi) +- 1E-12)
  }
  it should "still give an exact root for an exact exponent (#681)" in {
    // The fix must not widen into the branch that an exact exponent takes.
    (FuzzyNumber(2) `doPower` FuzzyNumber(Rational.half)) shouldBe FuzzyNumber(2, SquareRoot)
    (FuzzyNumber(2) `doPower` FuzzyNumber(0.5)) shouldBe FuzzyNumber(2, SquareRoot)
    (FuzzyNumber(2) `doPower` FuzzyNumber(3)) shouldBe FuzzyNumber(8)
  }

  behavior of "sqrt"
  it should "work for easy ints" in {
    FuzzyNumber(1).sqrt shouldBe FuzzyNumber(1)
    FuzzyNumber(4).sqrt shouldBe FuzzyNumber(2)
    FuzzyNumber(9).sqrt shouldBe FuzzyNumber(3)
  }
  it should "work for BigInt" in {
    FuzzyNumber(bigBigInt).sqrt should ===(FuzzyNumber(Rational(2317047500592079L, 50000000000L)))
  }
  it should "work for negative numbers" in {
    FuzzyNumber(-1).sqrt shouldBe FuzzyNumber.i
    FuzzyNumber(-4).sqrt shouldBe FuzzyNumber(-4, SquareRoot)
    FuzzyNumber(-4).power(FuzzyNumber(Rational.half)) shouldBe FuzzyNumber(-4, SquareRoot)
  }

  behavior of "sin"
  it should "be zero for pi" in {
    val target = FuzzyNumber.pi
    target.sin shouldBe FuzzyNumber(0, PureNumber)
  }
  it should "work for 0" in {
    val target = FuzzyNumber(0, Radian)
    target.sin shouldBe FuzzyNumber(0, PureNumber)
  }
  it should "be one for pi/2" in {
    val target = (FuzzyNumber.pi `doDivide` 2).sin
    target shouldBe FuzzyNumber.one
  }
  it should "work for Radian/2" in {
    val target = FuzzyNumber(Rational.half, Radian)
    val sin = target.sin
    sin shouldBe FuzzyNumber(1, PureNumber)
  }
  it should "work for Radian/6" in {
    val target = FuzzyNumber(Rational(6).invert, Radian)
    target.sin shouldBe FuzzyNumber(Rational(1, 2), PureNumber)
  }
  it should "work for Radian/3" in {
    val target = FuzzyNumber(Rational(1, 3), Radian)
    val sin = target.sin
    sin shouldBe FuzzyNumber(Rational(3, 4), SquareRoot)
  }
  it should "work for Radian/4" in {
    val target = FuzzyNumber(Rational(1, 4), Radian)
    val sin = target.sin
    sin shouldBe FuzzyNumber(Rational.half, SquareRoot)
  }
  it should "work for 5/12 Radian" in {
    val target = FuzzyNumber(Rational(5, 12), Radian)
    val expected = (FuzzyNumber.sqrt(6) doAdd FuzzyNumber.root2) doDivide 4
    target.sin should ===(expected)
  }
  it should "work for One" in {
    val target = FuzzyNumber.one
    val sin = target.sin
    sin should ===(FuzzyNumber("0.8414709848078965(21)"))
  }
  it should "work for 1/12" in {
    val target = FuzzyNumber(Rational(12).invert, Radian)
    val sin = target.sin
    sin should ===(FuzzyNumber("0.2588190451025207(10)"))
  }
  it should "work for 1/3" in {
    // Get the sine of 1/3 as a pure number.
    // NOTE (#897) was RelativeFuzz(1.28E-15, Box), the operation's own term, ten times what Math.sin makes.
    // DERIVED: Math.sin's term, 3.2E-16, in quadrature with the rounding of 1/3 to a Double, half an ULP,
    // 2^-55, carried through (1/3) cot(1/3).
    // Wolfram: Sqrt[(32/10^17)^2 + ((1/3) Cot[1/3] 2^-55 3)^2] = 3.2988721583575603E-16
    val result = FuzzyNumber(Rational(1, 3)).sin
    result.nominalValue shouldBe Left(Left(Some(0.3271946967961522)))
    result.fuzz.map(_.asInstanceOf[RelativeFuzz[Double]].tolerance).get shouldBe 3.2988721583575603E-16 +- 1E-28
    result.fuzz.map(_.shape) shouldBe Some(Box)
  }

  behavior of "cos"
  it should "be zero for pi" in {
    val target = FuzzyNumber.pi
    target.cos === FuzzyNumber(-1)
  }
  it should "work for 0" in {
    val target = FuzzyNumber(0, Radian)
    target.cos shouldBe FuzzyNumber(1)
  }
  it should "work for Pi/2" in {
    val target = FuzzyNumber(Rational.half, Radian)
    target.cos.isZero shouldBe true
  }
  it should "work for Pi/3" in {
    val target = FuzzyNumber.pi `doDivide` 3
    target.cos shouldBe FuzzyNumber(Rational(1, 2), PureNumber)
  }
  it should "work for Pi/6" in {
    val target = FuzzyNumber.pi `doDivide` 6
    val cos = target.cos
    val expected = FuzzyNumber(3).sqrt `doDivide` 2
    cos should ===(expected)
  }
  it should "work for 2/3" in {
    // Get the cosine of 2/3 as a pure number.
    // NOTE widened from RelativeFuzz(1.28E-15) by #702: the divisions and multiplications on the
    // way to the cosine now each state their own rounding.
    // NOTE (#706) and back to 1.28E-15, exactly, which is NOT the machine term going missing.
    // The difference from #702's figure was exactly sqrt(2): one step on the way where the two
    // magnitudes were far apart, and the old Rule 1 multiplied the larger by sqrt(2) whatever the
    // ratio, where quadrature leaves it essentially unchanged. The operation's own term is
    // discarded here by RULE 2, not by Rule 1 -- it is IEEE754.UnitRoundoff against a result fuzz of
    // 1.28E-15, a ratio of 11.5 to 1, past negligibleRatio -- and Rule 2 is deliberately kept.
    // That the machine term still arrives where it is significant is asserted directly by
    // FuzzyNumberSpec's "widen a product by the operation's own rounding (#702)", now u*sqrt(3).
    // NOTE (#890) and up to 1.2953E-15: 1.28E-15 was the operation's own term alone, because sin's
    // derivative was taken at the wrong angle and made the argument's fuzz negligible. The argument
    // is 0.7122065907891938 pi with the relative fuzz 1.127193021431283E-16 of rounding 2/3 into
    // units of pi; through theta cot theta = -1.7605 that is 1.9845E-16, in quadrature with 1.28E-15.
    // NOTE (#897) and now Math.cos of the Double 2/3 itself, which is also one ULP more accurate: the value
    // was 0.7858872607769481, computed as a sine in units of pi, and the fuzz was 1.2952917754825332E-15.
    // Wolfram: N[Cos[2/3], 20] = 0.78588726077694800072
    // DERIVED: Math.cos's term, 3.2E-16, in quadrature with the rounding of 2/3 to a Double, half an ULP,
    // 2^-54, carried through (2/3) tan(2/3).
    // Wolfram: Sqrt[(32/10^17)^2 + ((2/3) Tan[2/3] 2^-54 3/2)^2] = 3.2296720597424168E-16
    val result = FuzzyNumber(Rational(2, 3)).cos
    result.nominalValue shouldBe Left(Left(Some(0.785887260776948)))
    result.fuzz.map(_.asInstanceOf[RelativeFuzz[Double]].tolerance).get shouldBe 3.2296720597424168E-16 +- 1E-28
    result.fuzz.map(_.shape) shouldBe Some(Box)
  }

  behavior of "tan"
  it should "be zero for 0" in {
    val target = FuzzyNumber(0, Radian)
    target.tan.isZero shouldBe true
  }
  it should "be zero for pi" in {
    val target = FuzzyNumber.pi
    target.tan.isZero shouldBe true
  }
  it should "work for Pi/2" in {
    val target = FuzzyNumber(Rational.half, Radian)
    target.tan.isInfinite shouldBe true
  }
  it should "work for Pi/3" in {
    // NOTE that at some point, the angle becomes non-exact (0.8333333...)
    val target = FuzzyNumber.pi `doDivide` 3
    target.tan shouldEqual FuzzyNumber(3).sqrt
  }
  it should "work for Pi/6" in {
    // NOTE that at some point, the angle becomes non-exact (0.1666666...)
    val target = FuzzyNumber.pi `doDivide` 6
    RealField(target.tan) should ===(FuzzyNumber(3).sqrt.invert)
  }

  behavior of "atan"

  it should "be 0Pi for 0/1" in {
    val target = FuzzyNumber.one
    target.atan(FuzzyNumber.zero) shouldBe FuzzyNumber(0, Radian) // ✓ correct
  }

  it should "be Pi for 0/-1" in { // Fix the description and expected value
    val target = FuzzyNumber.negate(FuzzyNumber.one)
    target.atan(FuzzyNumber.zero) shouldBe FuzzyNumber(1, Radian) // This is π, which is correct
  }

  // DERIVED: on the y axis, atan2 is +π/2 above the origin and -π/2 below it; both are exact (#357).
  it should "be exactly Pi/2 for (0, 1)" in {
    val actual = FuzzyNumber.zero.atan(FuzzyNumber.one)
    actual shouldBe FuzzyNumber(Rational.half, Radian)
    actual.isExact shouldBe true
  }
  it should "be exactly -Pi/2 for (0, -1)" in {
    val actual = FuzzyNumber.zero.atan(FuzzyNumber.negOne)
    actual shouldBe FuzzyNumber(Rational.half.negate, Radian)
    actual.isExact shouldBe true
  }

  // NOTE two commented-out tests were deleted from this block in #677, "be 0Pi for 0/1" and "be
  // 0Pi for 0/-1". Both are character-for-character the two live tests immediately above, which
  // already carry the corrected description and expected value for the second — so they were
  // superseded copies, not disabled assertions.
  //
  // NOTE while deleting them, the live test below was found to assert nothing: it used `===`,
  // which yields a Boolean that was then discarded. Changed to `shouldEqual`, which is the same
  // comparison and actually fails when it is false.
  it should "be pi/4 for 1/1" in {
    val target = FuzzyNumber.one
    target.atan(FuzzyNumber.one) shouldEqual (FuzzyNumber.pi `doDivide` 4)
  }
  it should "be Pi / 3 for root(3)" in {
    FuzzyNumber.one.atan(FuzzyNumber(Rational(3)).sqrt) shouldEqual FuzzyNumber(r"1/3", Radian)
  }
  it should "be approximately 5 Pi / 6 for (-√3, 1)" in {
    val actual = negate(FuzzyNumber(Rational(3)).sqrt).atan(FuzzyNumber.one)
    val expected = FuzzyNumber(r"5/6", Radian)
    // Use fuzzy comparison since -√3 becomes fuzzy
    val actualVal = actual.maybeNominalDouble.get
    val expectedVal = expected.maybeNominalDouble.get
    math.abs(actualVal - expectedVal) should be < 1e-10
  }
  it should "be 11 Pi / 6 for -1/2" in {
    val three = FuzzyNumber(Rational(3))
    val root3 = three.sqrt
    val actual = root3.atan(FuzzyNumber.negOne)
    val expected = FuzzyNumber(r"-1/6", Radian)
    actual shouldEqual expected
  }
  it should "be 3 pi / 4 for 1/-1" in {
    val adjacent = FuzzyNumber.negate(FuzzyNumber.one)
    val opposite = FuzzyNumber.one
    val actual: FuzzyNumber = adjacent.atan(opposite)
    val expected: FuzzyNumber = (FuzzyNumber.pi `doMultiply` 3) `doDivide` 4
    actual.isSame(expected) shouldBe true
  }
  it should "evaluate atan of 1 over -0" in {
    val number = FuzzyNumber.negZero.atan(FuzzyNumber.one)
    number.isSame(FuzzyNumber(Rational(-1, 2), Radian)) shouldBe true
  }
  it should "evaluate atan of -1 over 0" in {
    val number = FuzzyNumber.zero.atan(negate(FuzzyNumber.one))
    number.isSame(FuzzyNumber(Rational(-1, 2), Radian)) shouldBe true
  }

  behavior of "exp"
  it should "be E for 1" in {
    val target = FuzzyNumber.one
    target.exp shouldBe FuzzyNumber.e
  }
  it should "be 1 for 0" in {
    val target = FuzzyNumber.zero
    target.exp shouldBe one
  }
  it should "be e∧2 for 2" in {
    val target = FuzzyNumber.two
    target.exp should ===((Constants.e) * Constants.e)
  }

  behavior of "ln"
  it should "be 1 for E" in {
    val target = FuzzyNumber.e
    target.ln shouldBe Constants.one
  }
  it should "be 0 for 1" in {
    val target = FuzzyNumber.one
    val log = target.ln
    log shouldBe Constants.zero
  }
  it should "be 2 for E∧2" in {
    val numberE = (Constants.e).asNumber
    val target: FuzzyNumber = (for (e1 <- numberE; e2 <- numberE) yield e1 doMultiply e2).get
    target.ln should ===(FuzzyNumber.two)
  }
  it should "be 0.69... for 2" in {
    val target = FuzzyNumber.two
    val log = target.ln
    log should ===(0.6931471805599453)
  }
  // NOTE these used to HANG, not throw and not decline (#739): scaling a negative to NatLog
  // yields <undefined> with its representation unchanged, so the PureNumber branch recursed on
  // itself for ever -- a tail call, so a loop rather than a StackOverflow.
  it should "be ln|x| + i.pi for a negative, which is the principal value" in {
    FuzzyNumber.ln(FuzzyNumber(-2)) shouldBe ComplexCartesian(FuzzyNumber(2).ln.asNumber.get, FuzzyNumber.pi)
    FuzzyNumber.ln(FuzzyNumber(-2)).render shouldBe "(0.69314718055995*+i𝛑)" // #874: a Box is marked; was "(0.69314718055994530[89]+i𝛑)"
  }
  it should "be i.pi for -1" in {
    FuzzyNumber.ln(FuzzyNumber(-1)) shouldBe ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.pi)
  }
  it should "be ln|x| + i.pi for a non-integral negative" in {
    val expected = ComplexCartesian(FuzzyNumber(2.5).ln.asNumber.get, FuzzyNumber.pi)
    FuzzyNumber.ln(FuzzyNumber(-2.5)) shouldBe expected
  }
  it should "still be -infinity for 0" in {
    FuzzyNumber.ln(FuzzyNumber(0)).render shouldBe sMinusInfinity
  }

  behavior of "log"
  it should "be 1 for E" in {
    val target = FuzzyNumber.e
    val actual = RealField(target.log(FuzzyNumber.e))
    actual shouldBe Constants.one
  }
  it should "be 0 for 1" in {
    val target = FuzzyNumber.one
    val actual = RealField(target.log(FuzzyNumber.two))
    actual shouldBe Constants.zero
  }
  it should "be 0.69... for 2" in {
    val target = FuzzyNumber.two
    val actual = target.log(FuzzyNumber.e)
    actual should ===(0.6931471805599453)
  }
  it should "lg 1024" in {
    val target = FuzzyNumber(1024)
    val actual = target.log(FuzzyNumber.two)
    actual should ===(10)
  }
  it should "log exact" in {
    FuzzyNumber.one.log(2) shouldBe FuzzyNumber.zero
    FuzzyNumber(1024).log(2) shouldBe FuzzyNumber(10)
    inverse(FuzzyNumber(1024)).log(2) shouldBe FuzzyNumber(-10)
    FuzzyNumber(1000).log(10) shouldBe FuzzyNumber(3)
    FuzzyNumber("0.00100").log(10) shouldBe FuzzyNumber(-3)
  }

  behavior of "toInt"
  it should "work for 1" in {
    val target = FuzzyNumber.one
    target.toInt shouldBe Some(1)
  }
  it should "work for BigInt 1" in {
    val target = FuzzyNumber(bigOne)
    target.toInt shouldBe Some(1)
  }
  it should "work for Rational 1" in {
    val target = FuzzyNumber(ratOne)
    target.toInt shouldBe Some(1)
  }
  it should "work for too big" in {
    val target = FuzzyNumber(bigBigInt)
    val xo: Option[Int] = target.toInt
    xo shouldBe None
  }
  it should "work for 3.14..." in {
    val target = FuzzyNumber(3.1415927)
    target.toInt shouldBe None
  }
  it should "work for pi" in {
    val target = FuzzyNumber(1, Radian)
    target.toInt shouldBe Some(1)
  }

  // NOTE: Following are tests of Ordering[Number]
  private val no: Ordering[FuzzyNumber] = NumberIsOrdering

  behavior of "compare"
  it should "work for 1, 1" in {
    val x = FuzzyNumber.one
    val y = FuzzyNumber.one
    no.compare(x, y) shouldBe 0
  }
  it should "work for 1, 2" in {
    val x = FuzzyNumber.one
    val y = FuzzyNumber(2)
    no.compare(x, y) shouldBe -1
  }
  it should "work for 2, 1" in {
    val x = FuzzyNumber(2)
    val y = FuzzyNumber.one
    no.compare(x, y) shouldBe 1
  }
  it should "work for BigInt 1, 1" in {
    val x = FuzzyNumber(bigOne)
    val y = FuzzyNumber(bigOne)
    no.compare(x, y) shouldBe 0
  }
  it should "work for BigInt 1, 2" in {
    val x = FuzzyNumber(bigOne)
    val y = FuzzyNumber(BigInt(2))
    no.compare(x, y) shouldBe -1
  }
  it should "work for BigInt 2, 1" in {
    val x = FuzzyNumber(BigInt(2))
    val y = FuzzyNumber(bigOne)
    no.compare(x, y) shouldBe 1
  }
  it should "work for Rational 1, 1" in {
    val x = FuzzyNumber(ratOne)
    val y = FuzzyNumber(ratOne)
    no.compare(x, y) shouldBe 0
  }
  it should "work for Rational 1, 2" in {
    val x = FuzzyNumber(ratOne)
    val y = FuzzyNumber(Rational.two)
    no.compare(x, y) shouldBe -1
  }
  it should "work for Rational 2, 1" in {
    val x = FuzzyNumber(Rational.two)
    val y = FuzzyNumber(ratOne)
    no.compare(x, y) shouldBe 1
  }
  it should "work for Double 1, 1" in {
    val x = FuzzyNumber(doubleOne)
    val y = FuzzyNumber(doubleOne)
    no.compare(x, y) shouldBe 0
  }
  it should "work for Double 1, 2" in {
    val x = FuzzyNumber(doubleOne)
    val y = FuzzyNumber(2.0)
    no.compare(x, y) shouldBe -1
  }
  it should "work for Double 2, 1" in {
    val x = FuzzyNumber(2.0)
    val y = FuzzyNumber(doubleOne)
    no.compare(x, y) shouldBe 1
  }

  // NOTE: Following are tests of Numeric[Number]
  private val nn: Numeric[FuzzyNumber] = summon[Numeric[Number]]

  behavior of "Numeric toInt"
  it should "work for 1" in {
    val target = FuzzyNumber.one
    nn.toInt(target) shouldBe 1
  }
  it should "work for BigInt 1" in {
    val target = FuzzyNumber(bigOne)
    nn.toInt(target) shouldBe 1
  }
  it should "work for Rational 1" in {
    val target = FuzzyNumber(ratOne)
    nn.toInt(target) shouldBe 1
  }
  it should "work for 1.0" in {
    val target = FuzzyNumber(doubleOne)
    nn.toInt(target) shouldBe 1
  }

  behavior of "Numeric toLong"
  it should "work for 1" in {
    val target = FuzzyNumber.one
    nn.toLong(target) shouldBe 1L
  }
  it should "work for BigInt 1" in {
    val target = FuzzyNumber(bigOne)
    nn.toLong(target) shouldBe 1L
  }
  it should "work for Rational 1" in {
    val target = FuzzyNumber(ratOne)
    nn.toLong(target) shouldBe 1L
  }
  it should "work for 1.0" in {
    val target = FuzzyNumber(doubleOne)
    nn.toLong(target) shouldBe 1L
  }

  behavior of "Numeric toDouble"
  it should "work for 1" in {
    val target = FuzzyNumber.one
    nn.toDouble(target) shouldBe 1.0
  }
  it should "work for BigInt 1" in {
    val target = FuzzyNumber(bigOne)
    nn.toDouble(target) shouldBe 1.0
  }
  it should "work for Rational 1" in {
    val target = FuzzyNumber(ratOne)
    nn.toDouble(target) shouldBe 1.0
  }
  it should "work for 1.0" in {
    val target = FuzzyNumber(doubleOne)
    nn.toDouble(target) shouldBe 1.0
  }

  behavior of "Numeric toFloat"
  it should "work for 1" in {
    val target = FuzzyNumber.one
    nn.toFloat(target) shouldBe 1.0f
  }
  it should "work for BigInt 1" in {
    val target = FuzzyNumber(bigOne)
    nn.toFloat(target) shouldBe 1.0f
  }
  it should "work for Rational 1" in {
    val target = FuzzyNumber(ratOne)
    nn.toFloat(target) shouldBe 1.0f
  }
  it should "work for 1.0" in {
    val target = FuzzyNumber(doubleOne)
    nn.toFloat(target) shouldBe 1.0f
  }

  behavior of "Numeric plus"
  it should "work for 1" in {
    val target = FuzzyNumber.one
    nn.plus(target, FuzzyNumber.two) shouldBe FuzzyNumber(3)
  }
  it should "work for BigInt 1" in {
    val target = FuzzyNumber(bigOne)
    nn.plus(target, FuzzyNumber.one) shouldBe FuzzyNumber.two
  }
  it should "work for Rational 1" in {
    val target = FuzzyNumber(ratOne)
    nn.plus(target, FuzzyNumber.one) shouldBe FuzzyNumber.two
  }
  it should "work for 1.0" in {
    val target = FuzzyNumber(doubleOne)
    nn.plus(target, FuzzyNumber.one) shouldBe FuzzyNumber.two
  }

  behavior of "Numeric minus"
  it should "work for 1" in {
    val target = FuzzyNumber.one
    nn.minus(target, FuzzyNumber.two) shouldBe FuzzyNumber.negOne
  }
  it should "work for BigInt 1" in {
    val target = FuzzyNumber(bigOne)
    nn.minus(target, FuzzyNumber.one) shouldBe FuzzyNumber.zero
  }
  it should "work for Rational 1" in {
    val target = FuzzyNumber(ratOne)
    nn.minus(target, FuzzyNumber.one) shouldBe FuzzyNumber.zero
  }
  it should "work for 1.0" in {
    val target = FuzzyNumber(doubleOne)
    nn.minus(target, FuzzyNumber.one) shouldBe FuzzyNumber.zero
  }

  behavior of "Numeric fromInt"
  it should "work for -1" in {
    nn.fromInt(-1) shouldBe FuzzyNumber.negOne
  }
  it should "work for 0" in {
    nn.fromInt(0) shouldBe FuzzyNumber.zero
  }
  it should "work for 1" in {
    nn.fromInt(1) shouldBe FuzzyNumber.one
  }

  behavior of "Numeric parseString"
  it should "work for -1" in {
    nn.parseString("-1") shouldBe Some(FuzzyNumber.negOne)
  }
  it should "work for 0" in {
    nn.parseString("0") shouldBe Some(FuzzyNumber.zero)
  }
  it should "work for 1" in {
    nn.parseString("1") shouldBe Some(FuzzyNumber.one)
  }
  it should "work for 6.67430(15)E-11" in {
    nn.parseString("6.67430(15)E-11") shouldBe Constants.G.asNumber
  }

  // NOTE: Following are tests of Fractional[Number]
  private val nf: Fractional[FuzzyNumber] = summon[Fractional[Number]]

  behavior of "Numeric div"
  it should "work for 1/2" in {
    val target = FuzzyNumber.one
    nf.div(target, FuzzyNumber.two) shouldBe FuzzyNumber.half
  }
  it should "work for 2/2" in {
    val target = FuzzyNumber.two
    nf.div(target, FuzzyNumber.two) shouldBe FuzzyNumber.one
  }
  it should "work for 2/3" in {
    val target = FuzzyNumber.two
    import Rational.RationalOps
    nf.div(target, FuzzyNumber(3)) shouldBe FuzzyNumber(2 :/ 3)
  }

  behavior of "NumberOps"

  import com.phasmidsoftware.number.core.numerical.FuzzyNumber.NumberOps

  it should "work for 2 + Number(3)" in {
    val x: FuzzyNumber = 2 + FuzzyNumber(3)
    x shouldBe FuzzyNumber(5)
  }
  it should "work for 2 * Number(3)" in {
    val x: FuzzyNumber = 2 * FuzzyNumber(3)
    x shouldBe FuzzyNumber(6)
  }
  it should "work for 1 :/ 2" in {
    val x: FuzzyNumber = 1 :/ 2
    x shouldBe FuzzyNumber(Rational.half)
  }

  behavior of "isImaginary"
  it should "be true for i and its multiples" in {
    FuzzyNumber.i.isImaginary shouldBe true
    FuzzyNumber.i.multiply(Constants.two).asNumber map (_.isImaginary) shouldBe Some(true)
  }
  it should "be false for all ordinary numbers" in {
    FuzzyNumber.one.isImaginary shouldBe false
    FuzzyNumber.pi.isImaginary shouldBe false
    Constants.G.isImaginary shouldBe false
    FuzzyNumber.root2.isImaginary shouldBe false
  }

  behavior of "multiply"
  it should "work for pure numbers" in {
    FuzzyNumber.root2 `multiply` Constants.root2 shouldBe Constants.two
    FuzzyNumber.two `multiply` Constants.two shouldBe RealField(4)
  }
  it should "work for complex numbers" in {
    (FuzzyNumber.two `multiply` ComplexCartesian(2, 3)).isSame(ComplexCartesian(4, 6)) shouldBe true
    ComplexCartesian(2, 3) `multiply` Constants.two shouldBe ComplexCartesian(4, 6)
  }
  it should "work for i" in {
    (FuzzyNumber.two `multiply` Constants.i).isSame(ComplexCartesian(0, 2)) shouldBe true
    (ComplexCartesian(2, 3) `multiply` Constants.i).isSame(ComplexCartesian(-3, 2)) shouldBe true
  }
  it should "multiply root2 and 3" in {
    root2 `doMultiply` FuzzyNumber(3) shouldBe FuzzyNumber(Value.fromInt(18), SquareRoot, None)
  }
  it should "multiply cube-root2 and 3" in {
    FuzzyNumber(2, CubeRoot) `doMultiply` FuzzyNumber(3) shouldBe FuzzyNumber(Value.fromInt(54), CubeRoot, None)
  }
  it should "multiply 3 and root2" in {
    FuzzyNumber(3) `doMultiply` root2 shouldBe FuzzyNumber(Value.fromInt(18), SquareRoot, None)
  }
  it should "multiply 3 and cube-root2" in {
    FuzzyNumber(3) `doMultiply` FuzzyNumber(2, CubeRoot) shouldBe FuzzyNumber(Value.fromInt(54), CubeRoot, None)
  }

  behavior of "field operations"
  it should "work with asReal" in {
    val target = FuzzyNumber.one
    target.asReal shouldBe Some(RealField(1))
  }
}
