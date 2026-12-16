package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.inner.Notation.sMinusInfinity
import com.phasmidsoftware.number.core.inner.Rational.r
import com.phasmidsoftware.number.core.misc.CoreExceptionWithCause
import com.phasmidsoftware.number.core.numerical.Field.convertToNumber
import com.phasmidsoftware.number.core.numerical.Number.{NumberIsOrdering, inverse, negate, one, root2, zeroR}
import org.scalatest.flatspec.AnyFlatSpec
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
    val target = Number.create(Right(1))
    target should matchPattern { case ExactNumber(_, _) => }
    target.nominalValue should matchPattern { case Right(_) => }
  }
  it should "yield Left(Right(bigBigInt))" in {
    val target = Number.create(Left(Right(bigBigInt)))
    target should matchPattern { case ExactNumber(_, _) => }
    target.nominalValue shouldBe Left(Right(Rational(bigBigInt)))
  }
  it should "yield Right(1, Fuzz)" in {
    val target = Number.create(Right(1), standardFuzz)
    target should matchPattern { case FuzzyNumber(_, _, _) => }
    target.nominalValue should matchPattern { case Left(Left(Some(_))) => }
  }
  it should "yield Right(1, Radian)" in {
    val target = Number.pi
    target should matchPattern { case ExactNumber(_, _) => }
    target.nominalValue should matchPattern { case Right(_) => }
    target.rep shouldBe Radian
  }
  it should "yield ExactNumber(1, Euler)" in {
    val target = ExactNumber(1, Euler)
    target should matchPattern { case ExactNumber(_, _) => }
    target.nominalValue should matchPattern { case Right(_) => }
    target.rep shouldBe Euler
    target.simplify shouldBe Number(-1)
    val lnValue = Number.ln(target)
    lnValue.render shouldBe "-1"
    lnValue shouldBe ComplexPolar(1, Number.pi, 1)
    lnValue.asNumber shouldBe Some(Number(-1))
  }
  it should "yield ExactNumber(1/2, Euler)" in {
    val target = ExactNumber(Value.fromRational(Rational.half), Euler)
    target should matchPattern { case ExactNumber(_, _) => }
    target.nominalValue should matchPattern { case Left(Right(Rational.half)) => }
    target.rep shouldBe Euler
    target.simplify shouldBe Number.i
    target.simplify.render shouldBe "i"
    val lnValue = Number.ln(target)
    lnValue shouldBe ComplexPolar(1, Number.piBy2, 1)
    lnValue.asNumber shouldBe Some(Number.i)
  }
  it should "yield Right(1, Radian, Fuzz)" in {
    val target = Number.create(Right(1), Radian, Some(standardFuzz))
    target should matchPattern { case FuzzyNumber(_, _, _) => }
    target.nominalValue should matchPattern { case Left(Left(Some(_))) => }
    target.rep shouldBe Radian
  }

  behavior of "nominalValue"
  it should "yield Right(1)" in {
    val target = Number.create(Right(1))
    target.nominalValue shouldBe Right(1)
  }
  it should "yield Left(Right(bigBigInt))" in {
    val target = Number.create(Left(Right(bigBigInt)))
    target.nominalValue shouldBe Left(Right(Rational(bigBigInt)))
  }

  behavior of "toNominalRational"
  it should "yield Some(1)" in {
    val target = Number.create(Right(1))
    target.toNominalRational shouldBe Some(ratOne)
  }

  behavior of "toString and render"
  it should "yield 1" in {
    val target = Number.create(Right(1))
    target.toString shouldBe "1"
  }
  it should "work for Pi" in {
    Number.pi.toString shouldBe "\uD835\uDED1"
  }
  it should "work for E" in {
    Number.e.toString shouldBe "\uD835\uDF00"
  }
  it should "work for Radian as scalar" in {
    val target = Number.pi.scale(PureNumber)
    // NOTE that:       Pi is 3.1415926535897932384626433...
    // NOTE that:  math.PI is 3.14159265358979323846
    // In IEEE 754 binary, pi is 400921fb54442d18, which is:
    //                        3.141592653589793
    target.toString shouldBe "FuzzyNumber(Left(Left(Some(3.141592653589793))),,Some(AbsoluteFuzz(5.0E-16,Box)))"
    target.render shouldBe "3.141592653589793*"
  }
  it should "work for E as scalar (rel fuzzy)" in {
    val target = Number.e.scale(PureNumber)
    val w = target.render
    w should startWith("2.7182818284590") // #874: the places never understate the fuzz; was "2.718281828459045" // NOTE relaxed this slightly because it doesn't satisfy CircleCI
  }
  it should "work for 1 scaled as Radian" in {
    Number.one.scale(Radian).render shouldBe "0.3183098861837907*\uD835\uDED1"
  }
  it should "work for E∧2" in {
    val target = Number.e `doPower` 2
    target.toString shouldBe "\uD835\uDF00\u00B2"
  }
  it should "work for E∧3" in {
    val target = Number.e `doPower` 3
    target.toString shouldBe "\uD835\uDF00\u00B3"
  }
  it should "work for E∧4" in {
    val target = Number.e `doPower` 4
    target.toString shouldBe "\uD835\uDF00\u2074"
  }
  it should "work for E∧10" in {
    val target = Number.e `doPower` 10
    target.toString shouldBe "\uD835\uDF00∧10"
  }
  it should "work for square root E" in {
    val target = Number.e.sqrt
    target.toString shouldBe "√\uD835\uDF00"
  }
  it should "work for i" in {
    val target = Number.i
    target.toString shouldBe "i"
  }
  it should "work for e∧ix" in {
    val target = ExactNumber(1, Euler)
    target.toString shouldBe "e∧i\uD835\uDED1"
  }

  behavior of "normalize"
  it should "work for E as scalar (abs fuzzy)" in {
    val target = Number.e.scale(PureNumber).normalize
    target.render should startWith("2.7182818284590") // #874: was substring(0, 17), "2.718281828459045"
  }
  it should "work for E∧2 as RealField" in {
    val target = Number("2\uD835\uDF00").normalize.asInstanceOf[RealField]
    target.x.scale(PureNumber).render shouldBe "7.3890560989307*" // #874: a Box is marked; was "7.3890560989306500[95]"
  }
  it should "work for E, SquareRoot" in {
    val target = Number(math.E * math.E)
    val result = target.sqrt.normalize.asInstanceOf[RealField]
    result.render shouldBe "2.71828182845905*" // #874: a Box is marked; was "2.7182818284590450[35]"
  }
  it should "work for NatLog, SquareRoot" taggedAs Slow in {
    val target = Number.e
    val result: Field = target.scale(SquareRoot).normalize
    result.render `startsWith` "2.7182818284590" shouldBe true // #874: was "2.718281828459045"
    //result should ===(expected)
    //Literal(result) should ===(expected) Literal doesn't work here. I'll study this later.
//    convertFieldToExpression(result) should ===(expected)
  }
  // NOTE same issues as previous test
  it should "work for NatLog, SquareRoot approx" taggedAs Slow in {
    val target = Number.e
    val expected = Number(math.E * math.E, SquareRoot)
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
    val piBy4 = Number.pi `doDivide` 4
    val sinePiBy4 = piBy4.sin
    val oneHalf = sinePiBy4 `doMultiply` sinePiBy4
    oneHalf.normalize shouldBe Number.two.invert
  }
  it should "work for easy Rational" in {
    val z = Number(Rational(9, 4)).sqrt
    z.normalize shouldBe RealField(Rational(3, 2))
  }

  behavior of "toDouble"
  it should "yield 1" in {
    val target = Number.create(Right(1))
    target.toNominalDouble shouldBe Some(doubleOne)
  }

  behavior of "isValid"
  it should "yield true for 1" in {
    val target = Number.create(Right(1))
    target.isValid shouldBe true
  }
  it should "yield false for None" in {
    val target = Number.create(Left(Left(None)))
    target.isValid shouldBe false
  }

  behavior of "parse"
  it should "work for 1" in {
    val xy: Try[Number] = Number.parse("1")
    xy.get shouldBe Number.create(Right(1))
  }
  it should "work for 3/2" in {
    val xy: Try[Number] = Number.parse("3/2")
    xy.get shouldBe Number.create(Left(Right(Rational(3, 2))))
  }
  it should "work for 3.1415927*" in {
    val xy: Try[Number] = Number.parse("3.1415927*")
    xy.get shouldBe FuzzyNumber(Left(Right(Rational(31415927, 10000000))), PureNumber, Some(AbsoluteFuzz(0.00000005, Box)))
  }
  it should "work for BigInt" in {
    val xy: Try[Number] = Number.parse("2147483648")
    xy.get shouldBe Number.create(Left(Right(bigBigInt)))
  }
  it should "work for Radian" in {
    val xy: Try[Number] = Number.parse("1" + Notation.sPi)
    xy.get shouldBe Number(Radian)
  }
  it should "work for pi" in {
    val xy: Try[Number] = Number.parse("1pi")
    xy.get shouldBe Number(Radian)
  }
  it should "work for the Greek letter pi (#766)" in {
    Number.parse("1π").get shouldBe Number(Radian)
    Number.parse("2π").get shouldBe Number(2, Radian)
  }
  it should "work for e" in {
    val xy: Try[Number] = Number.parse("1" + Notation.sE)
    xy.get shouldBe Number(1, NatLog)
  }
  it should "fail with x" in {
    Number.parse("1x") should matchPattern { case Failure(_) => }
  }
  it should """fail for """"" in {
    Number.parse("") should matchPattern { case Failure(_) => }
  }

  behavior of "apply"
  it should """fail for """"" in {
    an[CoreExceptionWithCause] should be thrownBy Number("")
  }
  it should """work for "1"""" in {
    val target = Number("1")
    target.nominalValue shouldBe Right(1)
  }
  // NOTE apply(String) keeps the string's own representation, which apply(String, Representation) cannot (#349).
  it should """keep the representation of "2𝛑", which apply(String, PureNumber) would relabel""" in {
    Number("2𝛑") shouldBe Number(2, Radian)
    Number("2𝛑", PureNumber) shouldBe Number(2)
  }
  it should """work for "2147483648"""" in {
    val target = Number("2147483648")
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(bigBigInt)))
  }
  it should """work for "3.1415927*"""" in {
    val target = Number("3.1415927*")
    target.isExact shouldBe false
    target.nominalValue shouldBe Left(Left(Some(3.1415927)))
  }
  it should "work for 3.1416" in {
    val target = Number(3.1416)
    target.isExact shouldBe false
    target shouldEqual Number(Rational(3927, 1250))
  }
  it should """work for "𝛑" """ in {
    val target = Number("\uD835\uDED1")
    target.isExact shouldBe true
    target.nominalValue shouldBe Right(1)
    target.rep shouldBe Radian
  }
  it should "work for 1" in {
    val target = Number.one
    target.isExact shouldBe true
    target.nominalValue shouldBe Right(1)
  }
  it should "work for bigBigInt" in {
    val target = Number(bigBigInt)
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(bigBigInt)))
  }
  it should "work for Rational(1,2)" in {
    val target = Number(Rational(1, 2))
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(1, 2)))
  }
  it should "work for math.pi" in {
    val target = Number(Math.PI)
    target.isExact shouldBe false
    target shouldEqual Number(Rational(3141592653589793L, 1000000000000000L))
  }
  it should "work for nothing" in {
    val target = Number()
    target.nominalValue shouldBe Left(Left(None))
  }
  it should "work for BigDecimal(3.1415927)" in {
    val target = Number(BigDecimal(3.1415927))
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(31415927, 10000000)))
  }
  it should "work for 3.1415927" in {
    val target = Number(3.1415927)
    target.isExact shouldBe false
    target shouldEqual Number(Rational(31415927, 10000000))
  }
  it should """work for 3.1415926535897932384626433""" in {
    val target = Number(3.1415926535897932384626433)
    target.isExact shouldBe false
    target shouldEqual Number(Rational(3141592653589793L, 1000000000000000L))
  }
  it should "work for 0.5" in {
    val target = Number(0.5)
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(1, 2)))
  }
  it should "work for 1.23" in {
    val target = Number(1.23)
    target.isExact shouldBe true
    target.nominalValue shouldBe Left(Right(Rational(123, 100)))
  }
  it should "work for 1.234" in {
    val target = Number(1.234)
    target.isExact shouldBe false
    target.nominalValue shouldBe Left(Left(Some(1.234)))
    target.toString shouldBe "FuzzyNumber(Left(Left(Some(1.234))),,Some(AbsoluteFuzz(5.0E-4,Box)))"
    target.render shouldBe "1.234*"
  }
  it should "work for 1.23400" in {
    val target = Number(1.23400)
    target.isExact shouldBe false
    target.nominalValue shouldBe Left(Left(Some(1.234)))
    target.render shouldBe "1.234*"
  }
  it should "support exact strings" in {
    val target = Number("3.141592700")
    target.isExact shouldBe true
    target should matchPattern { case ExactNumber(_, _) => }
    target.nominalValue shouldBe Left(Right(Rational(31415927, 10000000)))
  }

  behavior of "the ~ operator on Double"
  it should "get mu" in {
    import Number.~
    val x = 1836.15267343 ~ 11
    x.isExact shouldBe false
    x.render shouldBe "1836.15267343(11)"
    RealField(x) shouldEqual Constants.mu
  }
  it should "get G using the ~ operator on String" in {
    import Number.~
    val xy = "6.67430E-11" ~ 15
    xy.isSuccess shouldBe true
    val x = xy.get
    x.isExact shouldBe false
    // NOTE a match rather than asInstanceOf (#244), so a wrong type fails with its value.
    x match {
      case f: FuzzyNumber => f.fuzz shouldBe Some(AbsoluteFuzz(1.5E-15, Gaussian))
      case other => fail(s"not a FuzzyNumber: $other")
    }
    RealField(x) shouldEqual Constants.G // "6.67430(15)E-11"
    x.render shouldBe "6.67430(15)E-11"
  }
  it should "get alpha" in {
    import Number.~
    val x = 0.0072973525693 ~ 11
    x.isExact shouldBe false
    x shouldEqual Number(sAlpha)
    x.render shouldBe "0.0072973525693(11)"
  }

  behavior of "specialize"
  it should "work for 1" in {
    val target = Number.one
    target.specialize.nominalValue shouldBe Right(1)
  }
  it should "work for BigInt 1" in {
    val target = Number.create(Left(Right(Rational(bigOne))), PureNumber)
    target.specialize.nominalValue shouldBe Right(1)
  }
  it should "work for BigInt(1+Int.MaxValue)" in {
    val bigInt = BigInt(1L + Int.MaxValue)
    val target = Number(bigInt)
    target.specialize.nominalValue shouldBe Left(Right(Rational(bigInt)))
  }
  it should "work for Rational(1)" in {
    val target = Number.create(Left(Right(ratOne)), PureNumber)
    target.specialize.nominalValue shouldBe Right(1)
  }
  it should "work for Rational.half" in {
    val target = Number(Rational.half)
    target.specialize.nominalValue shouldBe Left(Right(Rational(1, 2)))
  }
  it should "work for 0.5" in {
    val target = Number(0.5)
    target.specialize.nominalValue shouldBe Left(Right(Rational(1, 2)))
  }
  it should "work for 1.0" in {
    val target = Number(doubleOne)
    target.specialize.nominalValue shouldBe Right(1)
  }
  it should "work for nothing" in {
    val target = Number()
    target.specialize.nominalValue shouldBe Left(Left(None))
  }

  behavior of "scale"
  it should "work for PureNumber, PureNumber" in {
    val target = Number.one
    target.scale(PureNumber) shouldBe Number.one
  }
  it should "work for Radian, Radian" in {
    val target = Number(1, Radian)
    target.scale(Radian) shouldBe target
  }
  it should "work for PureNumber, Radian" in {
    val target = Number.one
    target.scale(Radian) should ===(Number(1 / Math.PI, Radian))
  }
  it should "work for Radian, PureNumber" in {
    val target = Number(1, Radian)
    target.scale(PureNumber) should ===(Number(Math.PI))
  }
  it should "work for PureNumber, NatLog" in {
    val target = Number.one
    val result = target.scale(NatLog).simplify
    // NOTE that the simplify method brings this back to being just one.
    result shouldBe Number.one
  }
  it should "work for NatLog, PureNumber" in {
    val target = Number(1, NatLog)
    target.scale(PureNumber) should ===(Number(Math.E))
  }
  it should "work for 2E, PureNumber" in {
    val target = Number(2, NatLog)
    val actual: Number = target.scale(PureNumber)
    val expected: Number = Number(Math.E) `doPower` 2
    actual should ===(expected)
  }
  it should "work for 2E, PureNumber but comparing against NatLog * NatLog" in {
    val target = Number(2, NatLog)
    val actual: Number = target.scale(PureNumber)
    val expected: Number = Number(Math.E) `doMultiply` Number(Math.E)
    actual should ===(expected)
  }
  it should "work for PureNumber, 2E (same as before but with parameters to === reversed" in {
    val target = Number(2, NatLog)
    val actual: Number = target.scale(PureNumber)
    val expected: Number = Number(Math.E) `doPower` 2
    expected should ===(actual)
  }
  it should "work for PureNumber, 2E (same as before but using NatLog * NatLog and parameters to === reversed" in {
    val target = Number(2, NatLog)
    val actual: Number = target.scale(PureNumber)
    val expected: Number = Number(Math.E) `doMultiply` Number(Math.E)
    expected should ===(actual)
  }
  it should "work for NatLog, Radian" in {
    val target = Number(1, NatLog)
    val expected = Number(Math.E / Math.PI, Radian)
    val result = target.scale(Radian)
    result should ===(expected)
  }
  it should "work for Radian, NatLog" in {
    val target = Number(1, Radian)
    val expected = Number(math.log(Math.PI), NatLog)
    val result = target.scale(NatLog)
    result === expected shouldBe true
  }
  it should "work for Log2, PureNumber" in {
    val target = Number(Rational.half, Log2)
    target.render shouldBe "√2"
    val expected = Number(math.sqrt(2), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for Log10, PureNumber" in {
    val target = Number(Rational.half, Log10)
    target.render shouldBe "√10"
    val expected = Number(math.sqrt(10), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for Log2, NatLog" in {
    import Rational.RationalOps
    val target = Number(1 :/ 2, Log2)
    target.render shouldBe "√2"
    val expected = Number(math.log(math.sqrt(2)), NatLog)
    val result = target.scale(NatLog)
    result should ===(expected)
  }
  it should "work for SquareRoot, PureNumber" in {
    val target = Number(Rational.two, SquareRoot)
    target.render shouldBe "√2"
    val expected = Number(math.sqrt(2), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for Root2s" in {
    val target = Number(Rational.two, SquareRoot)
    target.render shouldBe "√2"
    val expected = Number(math.sqrt(2), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for CubeRoot, PureNumber" in {
    val target = Number(Rational.two, CubeRoot)
    target.render shouldBe "∛2"
    val expected = Number(math.pow(2, 1.0 / 3), PureNumber)
    val result = target.scale(PureNumber)
    result should ===(expected)
  }
  it should "work for SquareRoot, CubeRoot" in {
    val target = Number(4, SquareRoot)
    target.render shouldBe "√4"
    val expected = Number(8, CubeRoot)
    val result = target.scale(CubeRoot)
    result shouldBe expected
  }
  it should "work for PureNumber, SquareRoot" in {
    val target = Number(3)
    val expected = Number(3)
    val result = target.scale(SquareRoot).simplify
    result shouldBe expected
    result.toString shouldBe "3"
  }

  behavior of "alignRepresentations"
  it should "work for PureNumber, PureNumber" in {
    val target = Number.one
    target.asInstanceOf[GeneralNumber].alignRepresentations(Number(2)) shouldBe(Number.one, Number(2))
  }
  it should "work for PureNumber, Radian" in {
    val target = Number.one
    val (p, q) = target.asInstanceOf[GeneralNumber].alignRepresentations(Number(2, Radian))
    p shouldBe Number.one
    q shouldEqual Number(2 * Math.PI)
  }
  it should "work for Radian, PureNumber" in {
    val target = Number(2, Radian)
    val (f, x) = target.asInstanceOf[GeneralNumber].alignRepresentations(Number.one)
    f shouldEqual Number(2 * Math.PI)
    x shouldBe Number.one
  }
  it should "work for Radian, Radian" in {
    val target = Number(1, Radian)
    target.asInstanceOf[GeneralNumber].alignRepresentations(Number(2, Radian)) shouldBe(Number(1, Radian), Number(2, Radian))
  }

  behavior of "alignValueTypes"
  it should "work for Int,Int" in {
    val target = Number.one
    target.asInstanceOf[GeneralNumber].alignValueTypes(Number(2).asInstanceOf[GeneralNumber]) shouldBe(Number.one, Number(2))
  }
  it should "work for Int Int(Radian)" in {
    val target: GeneralNumber = Number.one.asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(1, Radian)) shouldBe(Number.one, Number(1, Radian))
  }
  it should "work for Int,BigInt" in {
    val target = Number.one.asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(bigBigInt)) shouldBe(Number(bigBigInt), Number(bigOne))
  }
  it should "work for BigInt,Int" in {
    val target = Number(bigOne).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(2)) shouldBe(Number(bigOne), Number(BigInt(2)))
  }
  it should "work for Int,Rational" in {
    val target = Number.one.asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(Rational(2, 3))) shouldBe(Number(Rational(2, 3)), Number(Rational(1)))
  }
  it should "work for Rational,Int" in {
    val target = Number(Rational(1)).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(2)) shouldBe(Number(Rational(1)), Number(Rational(2)))
  }
  it should "work for Int,Double" in {
    val target = Number.one.asInstanceOf[GeneralNumber]
    val (p, q) = target.alignValueTypes(Number(Math.PI))
    p should ===(Number(Math.PI))
    q should ===(Number(doubleOne))
  }
  it should "work for Double,Int" in {
    val target = Number(doubleOne).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(2)) shouldBe(Number(doubleOne), Number(2.0))
  }
  it should "work for Int,None" in {
    val target = Number.one.asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number()) shouldBe(Number(), Number())
  }
  it should "work for None,Int" in {
    val target = Number().asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(2)) shouldBe(Number(), Number())
  }
  it should "work for BigInt,BigInt" in {
    val target = Number(bigOne).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(BigInt(2))) shouldBe(Number(bigOne), Number(BigInt(2)))
  }
  it should "work for BigInt,Rational" in {
    val target = Number(bigOne).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(Rational(2, 3))) shouldBe(Number(Rational(2, 3)), Number(Rational(1)))
  }
  it should "work for Rational,BigInt" in {
    val target = Number(Rational(1)).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(BigInt(2))) shouldBe(Number(Rational(1)), Number(Rational(2)))
  }
  it should "work for BigInt,Double" in {
    val target = Number(bigOne).asInstanceOf[GeneralNumber]
    val (p, q) = target.alignValueTypes(Number(Math.PI))
    p should ===(Number(Math.PI))
    q should ===(Number(doubleOne))
  }
  it should "work for Double,BigInt" in {
    val target = Number(doubleOne).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(BigInt(2))) shouldBe(Number(doubleOne), Number(2.0))
  }
  it should "work for BigInt,None" in {
    val target = Number(bigOne).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number()) shouldBe(Number(), Number())
  }
  it should "work for None,BigInt" in {
    val target = Number().asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(BigInt(2))) shouldBe(Number(), Number())
  }
  it should "work for Rational,Rational" in {
    val target = Number(Rational(1)).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(Rational(2))) shouldBe(Number(Rational(1)), Number(Rational(2)))
  }
  it should "work for Rational,Double" in {
    val target = Number(Rational(1)).asInstanceOf[GeneralNumber]
    val (p, q) = target.alignValueTypes(Number(Math.PI))
    p should ===(Number(Math.PI))
    q should ===(Number(doubleOne))
  }
  it should "work for Double,Rational" in {
    val target = Number(doubleOne).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(Rational(2))) shouldBe(Number(doubleOne), Number(2.0))
  }
  it should "work for Rational,None" in {
    val target = Number(Rational(1)).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number()) shouldBe(Number(), Number())
  }
  it should "work for None,Rational" in {
    val target = Number().asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(Rational(2))) shouldBe(Number(), Number())
  }
  it should "work for Double,Double" in {
    val target = Number(doubleOne).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(2.0)) shouldBe(Number(doubleOne), Number(2.0))
  }
  it should "work for Double,None" in {
    val target = Number(doubleOne).asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number()) shouldBe(Number(), Number())
  }
  it should "work for None,Double" in {
    val target = Number().asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number(2.0)) shouldBe(Number(), Number())
  }
  it should "work for None,None" in {
    val target = Number().asInstanceOf[GeneralNumber]
    target.alignValueTypes(Number()) shouldBe(Number(), Number())
  }

  behavior of "plus"
  it should "add 1 and 2" in {
    val x = numberOne
    val y = Constants.two
    (x `add` y) shouldBe RealField(3)
  }
  it should "add BigInt 1 and 2" in {
    val x = Number(bigOne)
    val y = Constants.two
    (x `add` y) shouldBe RealField(3)
  }
  it should "add Rational 1 and 2" in {
    val x = Number(ratOne)
    val y = Constants.two
    (x `add` y) shouldBe RealField(3)
  }
  it should "add Double 1 and 2" in {
    val x = Number(doubleOne)
    val y = Constants.two
    (x `add` y) shouldBe RealField(3)
  }
  it should "add Double 1 and Radian" in {
    val x = Number(doubleOne)
    val y = RealField(Number(1, Radian))
    convertToNumber(x `add` y) should ===(Number(Math.PI + 1))
  }
  it should "add Radian and 2Pi" in {
    val x = Number(1, Radian)
    val y = RealField(Number(2, Radian))
    convertToNumber(x `add` y) shouldBe Number(3, Radian)
  }
  it should "add 1 to pi" in {
    val x1 = Number.one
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
    (x1 `add` x2).render shouldBe "4.14159265358979*" // #874: the places never understate the fuzz; #591 had "4.141592653589793*", and before that "4.14159265358979300[68]"
  }
  it should "add 1 to e" in {
    val x1 = Number.one
    val x2 = Constants.e
    (x1 `add` x2) should ===(RealField(3.7182818284590450))
  }
  it should "add 1 to √2" in {
    val x1 = Number.one
    val x2 = Constants.root2
    (x1 `add` x2) should ===(RealField(2.414213562373095))
  }
  it should "add 1 to √3" in {
    val x1 = Number.one
    val x2 = RealField(Number.root3)
    (x1 `add` x2) should ===(RealField(2.732050807568878))
  }
  it should "add 1 to √5" in {
    val x1 = Number.one
    val x2 = RealField(Number.root5)
    (x1 `add` x2) should ===(RealField(3.23606797749979))
  }
  it should "add pi to -pi" in {
    val x1: Number = Number.pi
    val x2: Number = negate(x1)
    (x1 `doAdd` x2) shouldBe zeroR
  }

  behavior of "minus"
  it should "negate 1" in {
    val x = numberOne
    -x shouldBe Constants.minusOne
  }
  it should "negate BigInt 1" in {
    val x = Number(bigOne)
    -x shouldBe RealField(Number(BigInt(-1)))
  }
  it should "negate Rational 1" in {
    val x = Number(ratOne)
    -x shouldBe RealField(Number(Rational(-1)))
  }
  it should "negate Double 1" in {
    val x = Number(doubleOne)
    -x shouldBe RealField(-doubleOne)
  }

  behavior of "subtract"
  it should "subtract 1 from 2" in {
    val x = Constants.two
    val y = numberOne
    (x `add` -y) shouldBe numberOne
  }
  it should "subtract BigInt 1 from 2" in {
    val x = Number(BigInt(2))
    val y = numberOne
    (x `add` -y) shouldBe numberOne
  }
  it should "subtract Rational 1 from 2" in {
    val x = Number(Rational(2))
    val y = numberOne
    (x `add` -y) shouldBe numberOne
  }
  it should "subtract Double 1 from 2" in {
    val x = Number(2.0)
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
    val x = Number(bigOne)
    val y = Constants.two
    (x `multiply` y) shouldBe Constants.two
  }
  it should "multiply Rational 1 and 2" in {
    val x = Number(Rational(1))
    val y = Constants.two
    (x `multiply` y) shouldBe Constants.two
  }
  it should "multiply Double 1 and 2" in {
    val x = Number(doubleOne)
    val y = Constants.two
    (x `multiply` y) shouldBe Constants.two
  }
  it should "multiply 2 and Radian" in {
    val x = Constants.two
    val y = RealField(Number(1, Radian))
    (x `multiply` y).isSame(RealField(Number.zeroR))
  }
  it should "multiply Radian and 2" in {
    val x = Number(1, Radian)
    val y = Constants.two
    (x `multiply` y).`isSame`(RealField(Number.zeroR))
  }
  it should "multiply rational by Int" in {
    val target = Number("3/5")
    val nineTenths = target.doMultiple(Rational("3/2"))
    nineTenths.toNominalRational shouldBe Some(Rational("9/10"))
    nineTenths.doMultiple(10) shouldBe Number(9)
  }

  behavior of "invert"
  it should "invert 1" in {
    val x = numberOne
    x.invert shouldBe numberOne
  }
  it should "invert BigInt 1" in {
    val x = Number(bigOne)
    x.invert shouldBe numberOne
  }
  it should "invert 2" in {
    val x = Constants.two
    x.invert shouldBe RealField(Rational.half)
  }
  it should "invert BigInt 2" in {
    val x = Number(BigInt(2))
    x.invert shouldBe RealField(Rational.half)
  }
  it should "invert Rational 2" in {
    val x = Number(Rational.two)
    x.invert shouldBe RealField(Rational.half)
  }
  it should "invert Double pi" in {
    val x = Number(Math.PI)
    x.invert should ===(RealField(1 / Math.PI))
  }

  behavior of "division"
  it should "divide 1 by 2" in {
    val x = numberOne
    val y = Constants.two
    (x `divide` y) shouldBe Constants.half
  }
  it should "divide BigInt 1 by 2" in {
    val x = Number(bigOne)
    val y = Constants.two
    (x `divide` y) shouldBe Constants.half
  }
  it should "divide Rational 1 by 2" in {
    val x = Number(Rational(1))
    val y = Constants.two
    (x `divide` y) shouldBe Constants.half
  }
  it should "divide Double 1 by Double Radian" in {
    val x = Number(doubleOne)
    val y = RealField(Number(Math.PI))
    convertToNumber(x `divide` y) should ===(Number(1 / Math.PI))
  }

  // ASIDE what is this ** operator?
  behavior of "**"
  it should "work for 2∧2" in {
    val target = Constants.two
    (target `power` 2) shouldBe RealField(4)
  }

  behavior of "power"
  it should "work for squaring PureNumber" in {
    val target = Number.two
    val number = target.power(2)
    number shouldBe Number(4)
  }
  it should "work for squaring SquareRoot" in {
    val target = Number.root2
    RealField(target.power(2)).`isSame`(Constants.two)
  }
  it should "work for squaring CubeRoot" in {
    val target = Number.root3
    RealField(target.power(2)).`isSame`(RealField(3))
  }
  it should "work for cubing cube-root2" in {
    val target = Number(2, CubeRoot)
    target.power(3) shouldBe Number.two
  }
  it should "work for squaring NatLog" in {
    val target = Number(Rational.half, NatLog)
    target.power(2) shouldBe Number.e
  }
  it should "work for squaring Log2" in {
    val target = Number(Rational.half, Log2) // square root of 2
    val result = target.power(2) // 2
    result shouldBe Number(1, Log2)
    // NOTE this should actually be equal to just plain old Number.two (need to simplify result).
    result should ===(Number.two)
  }
  it should "power by one half" in {
    val x = Number("1.643(1)")
    val pi = (x `multiply` RealField(6)) `power` Number.half
    pi should matchPattern { case ComplexPolar(_, `zeroR`, 2) => }
    pi.render shouldBe "±3.1397452125928944±0.03%"
  }
  it should "sqrt" in {
    val x = Number("1.643(1)")
    val pi = Number.sqrt(x `doMultiple` 6)
    pi should matchPattern { case FuzzyNumber(_, _, _) => }
    pi.render shouldBe "3.13975(16)" // #203: was "3.13974(16)"
  }
  it should "power 1/2" in {
    val x = Number("1.643(1)")
    val pi = (x `doMultiple` 6) `power` Number.half
    pi should matchPattern { case FuzzyNumber(_, _, _) => }
    pi.render shouldBe "3.13975(16)" // #203: was "3.13974(16)"
  }
  // NOTE #681. Since #682 a fuzzy Number always holds a Double, so toNominalRational answers None for
  // every inexact exponent and all of these arrive at the None branch of GeneralNumber.power. That
  // branch used to compute math.pow on the two nominal Doubles and throw the exponent's Fuzziness away:
  // the answer then carried only the fuzz invented from the width of the resulting Double, or, when
  // that Double was a round number, specialized to an Int and called itself exact.
  it should "carry an inexact exponent into the result (#681)" in {
    val z = Number(2) `doPower` Number("0.5*")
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
    val z = Number(2) `doPower` Number("2.0*")
    z.isExact shouldBe false
    z.render shouldBe "4.0±3.5%"
  }
  it should "carry an inexact exponent that is not one half (#681)" in {
    // 333/1000 took the same path, so this is not the ½ special case.
    val z = Number(8) `doPower` Number("0.333*")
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
    val z = Number.pi `doPower` Number("0.5*")
    z.isExact shouldBe false
    z.toNominalDouble.get shouldBe (math.sqrt(math.Pi) +- 1E-12)
  }
  it should "still give an exact root for an exact exponent (#681)" in {
    // The fix must not widen into the branch that an exact exponent takes.
    (Number(2) `doPower` Number(Rational.half)) shouldBe Number(2, SquareRoot)
    (Number(2) `doPower` Number(0.5)) shouldBe Number(2, SquareRoot)
    (Number(2) `doPower` Number(3)) shouldBe Number(8)
  }

  behavior of "sqrt"
  it should "work for easy ints" in {
    Number(1).sqrt shouldBe Number(1)
    Number(4).sqrt shouldBe Number(2)
    Number(9).sqrt shouldBe Number(3)
  }
  it should "work for BigInt" in {
    Number(bigBigInt).sqrt should ===(Number(Rational(2317047500592079L, 50000000000L)))
  }
  it should "work for negative numbers" in {
    Number(-1).sqrt shouldBe Number.i
    Number(-4).sqrt shouldBe Number(-4, SquareRoot)
    Number(-4).power(Number(Rational.half)) shouldBe Number(-4, SquareRoot)
  }

  behavior of "sin"
  it should "be zero for pi" in {
    val target = Number.pi
    target.sin shouldBe Number(0, PureNumber)
  }
  it should "work for 0" in {
    val target = Number(0, Radian)
    target.sin shouldBe Number(0, PureNumber)
  }
  it should "be one for pi/2" in {
    val target = (Number.pi `doDivide` 2).sin
    target shouldBe Number.one
  }
  it should "work for Radian/2" in {
    val target = Number(Rational.half, Radian)
    val sin = target.sin
    sin shouldBe Number(1, PureNumber)
  }
  it should "work for Radian/6" in {
    val target = Number(Rational(6).invert, Radian)
    target.sin shouldBe Number(Rational(1, 2), PureNumber)
  }
  it should "work for Radian/3" in {
    val target = Number(Rational(1, 3), Radian)
    val sin = target.sin
    sin shouldBe Number(Rational(3, 4), SquareRoot)
  }
  it should "work for Radian/4" in {
    val target = Number(Rational(1, 4), Radian)
    val sin = target.sin
    sin shouldBe Number(Rational.half, SquareRoot)
  }
  it should "work for 5/12 Radian" in {
    val target = Number(Rational(5, 12), Radian)
    val expected = (Number.sqrt(6) doAdd Number.root2) doDivide 4
    target.sin should ===(expected)
  }
  it should "work for One" in {
    val target = Number.one
    val sin = target.sin
    import com.phasmidsoftware.number.core.numerical.Number.~
    sin should ===(0.8414709848078965 ~ 21)
  }
  it should "work for 1/12" in {
    val target = Number(Rational(12).invert, Radian)
    val sin = target.sin
    import com.phasmidsoftware.number.core.numerical.Number.~
    sin should ===(0.2588190451025207 ~ 10)
  }
  it should "work for 1/3" in {
    // Get the sine of 1/3 as a pure number.
    Number(Rational(1, 3)).sin shouldBe FuzzyNumber(Left(Left(Some(0.3271946967961522))), PureNumber, Some(RelativeFuzz(1.28E-15, Box)))
  }

  behavior of "cos"
  it should "be zero for pi" in {
    val target = Number.pi
    target.cos === Number(-1)
  }
  it should "work for 0" in {
    val target = Number(0, Radian)
    target.cos shouldBe Number(1)
  }
  it should "work for Pi/2" in {
    val target = Number(Rational.half, Radian)
    target.cos.isZero shouldBe true
  }
  it should "work for Pi/3" in {
    val target = Number.pi `doDivide` 3
    target.cos shouldBe Number(Rational(1, 2), PureNumber)
  }
  it should "work for Pi/6" in {
    val target = Number.pi `doDivide` 6
    val cos = target.cos
    val expected = Number(3).sqrt `doDivide` 2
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
    Number(Rational(2, 3)).cos shouldBe FuzzyNumber(Left(Left(Some(0.7858872607769481))), PureNumber, Some(RelativeFuzz(1.28E-15, Box)))
  }

  behavior of "tan"
  it should "be zero for 0" in {
    val target = Number(0, Radian)
    target.tan.isZero shouldBe true
  }
  it should "be zero for pi" in {
    val target = Number.pi
    target.tan.isZero shouldBe true
  }
  it should "work for Pi/2" in {
    val target = Number(Rational.half, Radian)
    target.tan.isInfinite shouldBe true
  }
  it should "work for Pi/3" in {
    // NOTE that at some point, the angle becomes non-exact (0.8333333...)
    val target = Number.pi `doDivide` 3
    target.tan shouldEqual Number(3).sqrt
  }
  it should "work for Pi/6" in {
    // NOTE that at some point, the angle becomes non-exact (0.1666666...)
    val target = Number.pi `doDivide` 6
    RealField(target.tan) should ===(Number(3).sqrt.invert)
  }

  behavior of "atan"

  it should "be 0Pi for 0/1" in {
    val target = Number.one
    target.atan(Number.zero) shouldBe Number(0, Radian) // ✓ correct
  }

  it should "be Pi for 0/-1" in { // Fix the description and expected value
    val target = Number.negate(Number.one)
    target.atan(Number.zero) shouldBe Number(1, Radian) // This is π, which is correct
  }

  // DERIVED: on the y axis, atan2 is +π/2 above the origin and -π/2 below it; both are exact (#357).
  it should "be exactly Pi/2 for (0, 1)" in {
    val actual = Number.zero.atan(Number.one)
    actual shouldBe Number(Rational.half, Radian)
    actual.isExact shouldBe true
  }
  it should "be exactly -Pi/2 for (0, -1)" in {
    val actual = Number.zero.atan(Number.negOne)
    actual shouldBe Number(Rational.half.negate, Radian)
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
    val target = Number.one
    target.atan(Number.one) shouldEqual (Number.pi `doDivide` 4)
  }
  it should "be Pi / 3 for root(3)" in {
    Number.one.atan(Number(Rational(3)).sqrt) shouldEqual Number(r"1/3", Radian)
  }
  it should "be approximately 5 Pi / 6 for (-√3, 1)" in {
    val actual = negate(Number(Rational(3)).sqrt).atan(Number.one)
    val expected = Number(r"5/6", Radian)
    // Use fuzzy comparison since -√3 becomes fuzzy
    val actualVal = actual.maybeNominalDouble.get
    val expectedVal = expected.maybeNominalDouble.get
    math.abs(actualVal - expectedVal) should be < 1e-10
  }
  it should "be 11 Pi / 6 for -1/2" in {
    val three = Number(Rational(3))
    val root3 = three.sqrt
    val actual = root3.atan(Number.negOne)
    val expected = Number(r"-1/6", Radian)
    actual shouldEqual expected
  }
  it should "be 3 pi / 4 for 1/-1" in {
    val adjacent = Number.negate(Number.one)
    val opposite = Number.one
    val actual: Number = adjacent.atan(opposite)
    val expected: Number = (Number.pi `doMultiply` 3) `doDivide` 4
    actual.isSame(expected) shouldBe true
  }
  it should "evaluate atan of 1 over -0" in {
    val number = Number.negZero.atan(Number.one)
    number.isSame(Number(Rational(-1, 2), Radian)) shouldBe true
  }
  it should "evaluate atan of -1 over 0" in {
    val number = Number.zero.atan(negate(Number.one))
    number.isSame(Number(Rational(-1, 2), Radian)) shouldBe true
  }

  behavior of "exp"
  it should "be E for 1" in {
    val target = Number.one
    target.exp shouldBe Number.e
  }
  it should "be 1 for 0" in {
    val target = Number.zero
    target.exp shouldBe one
  }
  it should "be e∧2 for 2" in {
    val target = Number.two
    target.exp should ===((Constants.e) * Constants.e)
  }

  behavior of "ln"
  it should "be 1 for E" in {
    val target = Number.e
    target.ln shouldBe Constants.one
  }
  it should "be 0 for 1" in {
    val target = Number.one
    val log = target.ln
    log shouldBe Constants.zero
  }
  it should "be 2 for E∧2" in {
    val numberE = (Constants.e).asNumber
    val target: Number = (for (e1 <- numberE; e2 <- numberE) yield e1 doMultiply e2).get
    target.ln should ===(Number.two)
  }
  it should "be 0.69... for 2" in {
    val target = Number.two
    val log = target.ln
    log should ===(0.6931471805599453)
  }
  // NOTE these used to HANG, not throw and not decline (#739): scaling a negative to NatLog
  // yields <undefined> with its representation unchanged, so the PureNumber branch recursed on
  // itself for ever -- a tail call, so a loop rather than a StackOverflow.
  it should "be ln|x| + i.pi for a negative, which is the principal value" in {
    Number.ln(Number(-2)) shouldBe ComplexCartesian(Number(2).ln.asNumber.get, Number.pi)
    Number.ln(Number(-2)).render shouldBe "(0.69314718055995*+i𝛑)" // #874: a Box is marked; was "(0.69314718055994530[89]+i𝛑)"
  }
  it should "be i.pi for -1" in {
    Number.ln(Number(-1)) shouldBe ComplexCartesian(Number.zero, Number.pi)
  }
  it should "be ln|x| + i.pi for a non-integral negative" in {
    val expected = ComplexCartesian(Number(2.5).ln.asNumber.get, Number.pi)
    Number.ln(Number(-2.5)) shouldBe expected
  }
  it should "still be -infinity for 0" in {
    Number.ln(Number(0)).render shouldBe sMinusInfinity
  }

  behavior of "log"
  it should "be 1 for E" in {
    val target = Number.e
    val actual = RealField(target.log(Number.e))
    actual shouldBe Constants.one
  }
  it should "be 0 for 1" in {
    val target = Number.one
    val actual = RealField(target.log(Number.two))
    actual shouldBe Constants.zero
  }
  it should "be 0.69... for 2" in {
    val target = Number.two
    val actual = target.log(Number.e)
    actual should ===(0.6931471805599453)
  }
  it should "lg 1024" in {
    val target = Number(1024)
    val actual = target.log(Number.two)
    actual should ===(10)
  }
  it should "log exact" in {
    Number.one.log(2) shouldBe Number.zero
    Number(1024).log(2) shouldBe Number(10)
    inverse(Number(1024)).log(2) shouldBe Number(-10)
    Number(1000).log(10) shouldBe Number(3)
    Number("0.00100").log(10) shouldBe Number(-3)
  }

  behavior of "toInt"
  it should "work for 1" in {
    val target = Number.one
    target.toInt shouldBe Some(1)
  }
  it should "work for BigInt 1" in {
    val target = Number(bigOne)
    target.toInt shouldBe Some(1)
  }
  it should "work for Rational 1" in {
    val target = Number(ratOne)
    target.toInt shouldBe Some(1)
  }
  it should "work for too big" in {
    val target = Number(bigBigInt)
    val xo: Option[Int] = target.toInt
    xo shouldBe None
  }
  it should "work for 3.14..." in {
    val target = Number(3.1415927)
    target.toInt shouldBe None
  }
  it should "work for pi" in {
    val target = Number(1, Radian)
    target.toInt shouldBe Some(1)
  }

  // NOTE: Following are tests of Ordering[Number]
  private val no: Ordering[Number] = NumberIsOrdering

  behavior of "compare"
  it should "work for 1, 1" in {
    val x = Number.one
    val y = Number.one
    no.compare(x, y) shouldBe 0
  }
  it should "work for 1, 2" in {
    val x = Number.one
    val y = Number(2)
    no.compare(x, y) shouldBe -1
  }
  it should "work for 2, 1" in {
    val x = Number(2)
    val y = Number.one
    no.compare(x, y) shouldBe 1
  }
  it should "work for BigInt 1, 1" in {
    val x = Number(bigOne)
    val y = Number(bigOne)
    no.compare(x, y) shouldBe 0
  }
  it should "work for BigInt 1, 2" in {
    val x = Number(bigOne)
    val y = Number(BigInt(2))
    no.compare(x, y) shouldBe -1
  }
  it should "work for BigInt 2, 1" in {
    val x = Number(BigInt(2))
    val y = Number(bigOne)
    no.compare(x, y) shouldBe 1
  }
  it should "work for Rational 1, 1" in {
    val x = Number(ratOne)
    val y = Number(ratOne)
    no.compare(x, y) shouldBe 0
  }
  it should "work for Rational 1, 2" in {
    val x = Number(ratOne)
    val y = Number(Rational.two)
    no.compare(x, y) shouldBe -1
  }
  it should "work for Rational 2, 1" in {
    val x = Number(Rational.two)
    val y = Number(ratOne)
    no.compare(x, y) shouldBe 1
  }
  it should "work for Double 1, 1" in {
    val x = Number(doubleOne)
    val y = Number(doubleOne)
    no.compare(x, y) shouldBe 0
  }
  it should "work for Double 1, 2" in {
    val x = Number(doubleOne)
    val y = Number(2.0)
    no.compare(x, y) shouldBe -1
  }
  it should "work for Double 2, 1" in {
    val x = Number(2.0)
    val y = Number(doubleOne)
    no.compare(x, y) shouldBe 1
  }

  // NOTE: Following are tests of Numeric[Number]
  private val nn: Numeric[Number] = summon[Numeric[Number]]

  behavior of "Numeric toInt"
  it should "work for 1" in {
    val target = Number.one
    nn.toInt(target) shouldBe 1
  }
  it should "work for BigInt 1" in {
    val target = Number(bigOne)
    nn.toInt(target) shouldBe 1
  }
  it should "work for Rational 1" in {
    val target = Number(ratOne)
    nn.toInt(target) shouldBe 1
  }
  it should "work for 1.0" in {
    val target = Number(doubleOne)
    nn.toInt(target) shouldBe 1
  }

  behavior of "Numeric toLong"
  it should "work for 1" in {
    val target = Number.one
    nn.toLong(target) shouldBe 1L
  }
  it should "work for BigInt 1" in {
    val target = Number(bigOne)
    nn.toLong(target) shouldBe 1L
  }
  it should "work for Rational 1" in {
    val target = Number(ratOne)
    nn.toLong(target) shouldBe 1L
  }
  it should "work for 1.0" in {
    val target = Number(doubleOne)
    nn.toLong(target) shouldBe 1L
  }

  behavior of "Numeric toDouble"
  it should "work for 1" in {
    val target = Number.one
    nn.toDouble(target) shouldBe 1.0
  }
  it should "work for BigInt 1" in {
    val target = Number(bigOne)
    nn.toDouble(target) shouldBe 1.0
  }
  it should "work for Rational 1" in {
    val target = Number(ratOne)
    nn.toDouble(target) shouldBe 1.0
  }
  it should "work for 1.0" in {
    val target = Number(doubleOne)
    nn.toDouble(target) shouldBe 1.0
  }

  behavior of "Numeric toFloat"
  it should "work for 1" in {
    val target = Number.one
    nn.toFloat(target) shouldBe 1.0f
  }
  it should "work for BigInt 1" in {
    val target = Number(bigOne)
    nn.toFloat(target) shouldBe 1.0f
  }
  it should "work for Rational 1" in {
    val target = Number(ratOne)
    nn.toFloat(target) shouldBe 1.0f
  }
  it should "work for 1.0" in {
    val target = Number(doubleOne)
    nn.toFloat(target) shouldBe 1.0f
  }

  behavior of "Numeric plus"
  it should "work for 1" in {
    val target = Number.one
    nn.plus(target, Number.two) shouldBe Number(3)
  }
  it should "work for BigInt 1" in {
    val target = Number(bigOne)
    nn.plus(target, Number.one) shouldBe Number.two
  }
  it should "work for Rational 1" in {
    val target = Number(ratOne)
    nn.plus(target, Number.one) shouldBe Number.two
  }
  it should "work for 1.0" in {
    val target = Number(doubleOne)
    nn.plus(target, Number.one) shouldBe Number.two
  }

  behavior of "Numeric minus"
  it should "work for 1" in {
    val target = Number.one
    nn.minus(target, Number.two) shouldBe Number.negOne
  }
  it should "work for BigInt 1" in {
    val target = Number(bigOne)
    nn.minus(target, Number.one) shouldBe Number.zero
  }
  it should "work for Rational 1" in {
    val target = Number(ratOne)
    nn.minus(target, Number.one) shouldBe Number.zero
  }
  it should "work for 1.0" in {
    val target = Number(doubleOne)
    nn.minus(target, Number.one) shouldBe Number.zero
  }

  behavior of "Numeric fromInt"
  it should "work for -1" in {
    nn.fromInt(-1) shouldBe Number.negOne
  }
  it should "work for 0" in {
    nn.fromInt(0) shouldBe Number.zero
  }
  it should "work for 1" in {
    nn.fromInt(1) shouldBe Number.one
  }

  behavior of "Numeric parseString"
  it should "work for -1" in {
    nn.parseString("-1") shouldBe Some(Number.negOne)
  }
  it should "work for 0" in {
    nn.parseString("0") shouldBe Some(Number.zero)
  }
  it should "work for 1" in {
    nn.parseString("1") shouldBe Some(Number.one)
  }
  it should "work for 6.67430(15)E-11" in {
    nn.parseString("6.67430(15)E-11") shouldBe Constants.G.asNumber
  }

  // NOTE: Following are tests of Fractional[Number]
  private val nf: Fractional[Number] = summon[Fractional[Number]]

  behavior of "Numeric div"
  it should "work for 1/2" in {
    val target = Number.one
    nf.div(target, Number.two) shouldBe Number.half
  }
  it should "work for 2/2" in {
    val target = Number.two
    nf.div(target, Number.two) shouldBe Number.one
  }
  it should "work for 2/3" in {
    val target = Number.two
    import Rational.RationalOps
    nf.div(target, Number(3)) shouldBe Number(2 :/ 3)
  }

  behavior of "NumberOps"

  import com.phasmidsoftware.number.core.numerical.Number.NumberOps

  it should "work for 2 + Number(3)" in {
    val x: Number = 2 + Number(3)
    x shouldBe Number(5)
  }
  it should "work for 2 * Number(3)" in {
    val x: Number = 2 * Number(3)
    x shouldBe Number(6)
  }
  it should "work for 1 :/ 2" in {
    val x: Number = 1 :/ 2
    x shouldBe Number(Rational.half)
  }

  behavior of "isImaginary"
  it should "be true for i and its multiples" in {
    Number.i.isImaginary shouldBe true
    Number.i.multiply(Constants.two).asNumber map (_.isImaginary) shouldBe Some(true)
  }
  it should "be false for all ordinary numbers" in {
    Number.one.isImaginary shouldBe false
    Number.pi.isImaginary shouldBe false
    Constants.G.isImaginary shouldBe false
    Number.root2.isImaginary shouldBe false
  }

  behavior of "multiply"
  it should "work for pure numbers" in {
    Number.root2 `multiply` Constants.root2 shouldBe Constants.two
    Number.two `multiply` Constants.two shouldBe RealField(4)
  }
  it should "work for complex numbers" in {
    (Number.two `multiply` ComplexCartesian(2, 3)).isSame(ComplexCartesian(4, 6)) shouldBe true
    ComplexCartesian(2, 3) `multiply` Constants.two shouldBe ComplexCartesian(4, 6)
  }
  it should "work for i" in {
    (Number.two `multiply` Constants.i).isSame(ComplexCartesian(0, 2)) shouldBe true
    (ComplexCartesian(2, 3) `multiply` Constants.i).isSame(ComplexCartesian(-3, 2)) shouldBe true
  }
  it should "multiply root2 and 3" in {
    root2 `doMultiply` Number(3) shouldBe ExactNumber(Value.fromInt(18), SquareRoot)
  }
  it should "multiply cube-root2 and 3" in {
    Number(2, CubeRoot) `doMultiply` Number(3) shouldBe ExactNumber(Value.fromInt(54), CubeRoot)
  }
  it should "multiply 3 and root2" in {
    Number(3) `doMultiply` root2 shouldBe ExactNumber(Value.fromInt(18), SquareRoot)
  }
  it should "multiply 3 and cube-root2" in {
    Number(3) `doMultiply` Number(2, CubeRoot) shouldBe ExactNumber(Value.fromInt(54), CubeRoot)
  }

  behavior of "field operations"
  it should "work with asReal" in {
    val target = Number.one
    target.asReal shouldBe Some(RealField(1))
  }
}
