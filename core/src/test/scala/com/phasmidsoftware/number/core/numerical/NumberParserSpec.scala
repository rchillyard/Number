/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.numerical.*
import com.phasmidsoftware.number.core.inner.Notation.Asterisk
import com.phasmidsoftware.number.core.inner.ValuableNumber
import com.phasmidsoftware.number.core.numerical.NumberParser
import org.scalatest.flatspec
import org.scalatest.matchers.should

import com.phasmidsoftware.number.core.numerical.Constants.boltzmannDigits
import scala.util.{Failure, Left, Success, Try}

/**
  * @author scalaprof
  */
class NumberParserSpec extends flatspec.AnyFlatSpec with should.Matchers {
  private val p = NumberParser

  behavior of "percentage"
  it should "parse 10%" in {
    val r: p.ParseResult[FuzzyNumber] = p.parseAll(p.number, "10%")
    r should matchPattern { case p.Success(_, _) => }
    r.get shouldBe FuzzyNumber(Right(10), Percent, None)
    r.get.render shouldBe "10%"
  }
  it should "parse 10.35%" in {
    val r: p.ParseResult[FuzzyNumber] = p.parseAll(p.number, "10.35%")
    r should matchPattern { case p.Success(_, _) => }
    r.get shouldBe FuzzyNumber(Value.fromRational(Rational(1035, 100)), Percent, None)
    r.get.render shouldBe "10.35%"
  }
  it should "parse 10.352%" in {
    val r: p.ParseResult[FuzzyNumber] = p.parseAll(p.number, "10.352%")
    r should matchPattern { case p.Success(_, _) => }
    //    x shouldBe FuzzyNumber(Value.fromRational(Rational(10352, 1000)), Percent, Some(AbsoluteFuzz(0.0005, Box)))
    r.get.render shouldBe "10.352%"
  }
  behavior of "degree"
  it should "parse 180°" in {
    val r: p.ParseResult[FuzzyNumber] = p.parseAll(p.number, "180°")
    r.successful shouldBe true
    val x: FuzzyNumber = r.get
    x shouldBe FuzzyNumber(Right(180), Degree, None)
    x.render shouldBe "180°"
    val radians: Option[Value] = Degree.convert(x.nominalValue, Radian)
    radians shouldBe Some(Left(Left(Some(1))))
  }
  it should "parse -180°" in {
    val r: p.ParseResult[FuzzyNumber] = p.parseAll(p.number, "-180°")
    r.successful shouldBe true
    r.get shouldBe FuzzyNumber(Right(-180), Degree, None)
    r.get.render shouldBe "-180°"
  }
  it should "parse 0°" in {
    val r: p.ParseResult[FuzzyNumber] = p.parseAll(p.number, "0°")
    r.successful shouldBe true
    val x: FuzzyNumber = r.get
    x shouldBe FuzzyNumber(Right(0), Degree, None)
    x.render shouldBe "0°"
  }

  behavior of "numberWithFuzziness"
  it should "parse 1.0*" in {
    val r = p.parseAll(p.numberWithFuzziness, "1.0*")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational.one
  }
  it should "reject 1.0 *" in {
    val r = p.parseAll(p.numberWithFuzziness, "1.0 *")
    r should matchPattern { case p.Failure(_, _) => }
  }
  it should "parse 1.*" in {
    val r = p.parseAll(p.numberWithFuzziness, "1.*")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational.one
  }
  it should "reject 1.* " in {
    val r = p.parseAll(p.numberWithFuzziness, "1.* ")
    r should matchPattern { case p.Failure(_, _) => }
  }
  it should "parse 3.1415927*" in {
    val r = p.parseAll(p.numberWithFuzziness, "3.1415927*")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational(BigDecimal.valueOf(3.1415927))
  }
  it should "parse 3.1415927..." in {
    val r = p.parseAll(p.numberWithFuzziness, "3.1415927...")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational(BigDecimal.valueOf(3.1415927))
  }
  it should "parse 3.1415927*E1" in {
    val np: p.ParseResult[p.NumberWithFuzziness] = p.parseAll(p.numberWithFuzziness, s"3.1415927${Asterisk}E1")
    np should matchPattern { case p.Success(_, _) => }
    val n: p.NumberWithFuzziness = np.get
    n should matchPattern { case p.NumberWithFuzziness(p.RealNumber(false, "3", Some("1415927"), None), Some(Asterisk), Some("1")) => }
    n.value.get shouldBe Rational.createExact(31.415927).get
    n.fuzz should matchPattern { case Some(AbsoluteFuzz(_, Box)) => }
  }
  it should "reject 3.1415927* E1" in {
    val np: p.ParseResult[p.NumberWithFuzziness] = p.parseAll(p.numberWithFuzziness, s"3.1415927$Asterisk E1")
    np should matchPattern { case p.Failure(_, _) => }
  }
  it should "parse 1.00(5)" in {
    val r = p.parseAll(p.numberWithFuzziness, "1.00(5)")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational.one
  }
  it should "reject 1.00 (5)" in {
    val r = p.parseAll(p.numberWithFuzziness, "1.00 (5)")
    r should matchPattern { case p.Failure(_, _) => }
  }


  behavior of "generalNumber"
  it should "parse 1.0" in {
    val r = p.parseAll(p.generalNumber, "1.0")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational.one
  }
  it should "parse 1.*" in {
    val r = p.parseAll(p.generalNumber, "1.*")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational.one
  }
  it should "work for 3.14" in {
    val r: p.ParseResult[FuzzyNumber] = p.parseAll(p.number, "3.14")
    r should matchPattern { case p.Success(_, _) => }
    r.get shouldBe FuzzyNumber.create(Left(Right(Rational(314, 100))))
  }
  it should "work for 3.1415927" in {
    val r = p.parseAll(p.generalNumber, "3.1415927")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational(31415927, 10000000)
  }
  it should "parse 3.1415927*" in {
    val r = p.parseAll(p.generalNumber, "3.1415927*")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational(BigDecimal.valueOf(3.1415927))
  }
  it should "parse 2.9979245800E8" in {
    val r = p.parseAll(p.generalNumber, "2.9979245800E8")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational(BigDecimal.valueOf(299792458))
  }
  it should "parse 3.1415927*E1" in {
    val r = p.parseAll(p.generalNumber, "3.1415927*E1")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational.createExact(31.415927).get
  }
  it should "parse 1/2" in {
    val r = p.parseAll(p.generalNumber, "1/2")
    r should matchPattern { case p.Success(_, _) => }
    val ry = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational.half
  }
  it should "work for 1.00(5)" in {
    val np: p.ParseResult[ValuableNumber] = p.parseAll(p.generalNumber, "1.00(5)")
    np should matchPattern { case p.Success(_, _) => }
    val n = np.get
    val ry: Try[Rational] = n.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational.one
    val z: String = n match {
      case p.NumberWithFuzziness(_, fo, _) => fo.get
    }
    z shouldBe "(5)"
  }

  behavior of "fuzz"
  it should "parse (17)" in {
    val r: p.ParseResult[Option[String]] = p.parseAll(p.fuzz, "(17)")
    r should matchPattern { case p.Success(_, _) => }
    r.get should matchPattern { case Some("(17)") => }
  }
  it should "parse *" in {
    val r: p.ParseResult[Option[String]] = p.parseAll(p.fuzz, Asterisk)
    r should matchPattern { case p.Success(_, _) => }
    r.get should matchPattern { case Some(Asterisk) => }
  }

  behavior of "number"
  it should "parse 1.*" in {
    val np: p.ParseResult[numerical.FuzzyNumber] = p.parseAll(p.number, "1.*")
    np should matchPattern { case p.Success(_, _) => }
    val n: numerical.FuzzyNumber = np.get
    n shouldBe FuzzyNumber(Right(1), PureNumber, Some(AbsoluteFuzz(0.5, Box)))
  }
  it should "work for 3.14" in {
    val np = p.parseAll(p.number, "3.14")
    np should matchPattern { case p.Success(_, _) => }
    val n: numerical.FuzzyNumber = np.get
    n shouldBe FuzzyNumber(Left(Right(Rational(314, 100))), PureNumber, None)
  }
  it should "work for 3.1415927*" in {
    val np = p.parseAll(p.number, "3.1415927*")
    np should matchPattern { case p.Success(_, _) => }
    val n: numerical.FuzzyNumber = np.get
    n shouldBe FuzzyNumber(Left(Right(Rational(31415927, 10000000))), PureNumber, Some(AbsoluteFuzz(0.00000005, Box)))
  }
  it should "parse 3.1415927*" in {
    val np = p.parseAll(p.number, "3.1415927*")
    np should matchPattern { case p.Success(_, _) => }
    val n: numerical.FuzzyNumber = np.get
    n shouldBe FuzzyNumber(Left(Right(Rational(31415927, 10000000))), PureNumber, Some(AbsoluteFuzz(0.00000005, Box)))
  }
  it should "parse 3.1415927*E1" in {
    val np: p.ParseResult[numerical.FuzzyNumber] = p.parseAll(p.number, "3.1415927*E1")
    np should matchPattern { case p.Success(_, _) => }
    val n: numerical.FuzzyNumber = np.get
    n shouldBe FuzzyNumber(Left(Right(Rational(31415927, 1000000))), PureNumber, Some(AbsoluteFuzz(0.0000005, Box)))
  }
  it should "parse 3.141592653589793*" in {
    val np: p.ParseResult[numerical.FuzzyNumber] = p.parseAll(p.number, "3.141592653589793*")
    np should matchPattern { case p.Success(_, _) => }
    val n = np.get
    n should matchPattern { case FuzzyNumber(_, _, _) => }
  }
  it should "parse \uD835\uDED1" in {
    val np: p.ParseResult[numerical.FuzzyNumber] = p.parseAll(p.number, "\uD835\uDED1")
    np should matchPattern { case p.Success(_, _) => }
    val n = np.get
    n should matchPattern { case FuzzyNumber(_, Radian, None) => }
    n.nominalValue shouldBe Right(1)
  }
  it should "parse 1\uD835\uDED1" in {
    val np: p.ParseResult[numerical.FuzzyNumber] = p.parseAll(p.number, "1\uD835\uDED1")
    np should matchPattern { case p.Success(_, _) => }
    val n = np.get
    n should matchPattern { case FuzzyNumber(_, Radian, None) => }
    n.nominalValue shouldBe Right(1)
  }
  it should "reject 1 \uD835\uDED1" in {
    val np: p.ParseResult[numerical.FuzzyNumber] = p.parseAll(p.number, "1 \uD835\uDED1")
    np should matchPattern { case p.Failure(_, _) => }
  }

  behavior of "realNumber"
  it should "parse 2.9979245800E8" in {
    val r = p.parseAll(p.realNumber, "2.9979245800E8")
    r should matchPattern { case p.Success(_, _) => }
    val ry: Try[Rational] = r.get.value
    ry should matchPattern { case scala.util.Success(_) => }
    ry.get shouldBe Rational(BigDecimal.valueOf(299792458))
  }

  behavior of "exponent"
  it should "parse E-1" in {
    p.parseAll(p.exponent, "E-1") should matchPattern { case p.Success(_, _) => }
  }
  it should "parse E+1" in {
    p.parseAll(p.exponent, "E+1") should matchPattern { case p.Success(_, _) => }
  }

  behavior of "root signs (#827)"
  it should "parse a square root the way it renders" in {
    val x = p.parseNumber("√2").get
    x.render shouldBe "√2"
    x shouldBe FuzzyNumber(2).sqrt
  }
  it should "parse a cube root with the sign it renders with, and with the sign before 1.13.3" in {
    p.parseNumber("∛5").get.render shouldBe "∛5"
    p.parseNumber("³√5").get shouldBe p.parseNumber("∛5").get
  }
  it should "read back what a root renders as" in {
    val x = FuzzyNumber(7).sqrt
    p.parseNumber(x.render).get shouldBe x
  }
  it should "not parse a root sign with nothing after it" in {
    p.parseNumber("√").isFailure shouldBe true
  }

  // NOTE these were in NumberSpec until #386.
  behavior of "Number.parse"
  private val sPlanck = "6.6260701500E-34" // J Hz ∧ -1
  private val sAvagadro = "6.0221407600E23" // mole ∧ -1

  it should "parse boltzmann" in {
    val zy = FuzzyNumber.parse(boltzmannDigits)
    zy should matchPattern { case Success(_) => }
    zy.get.isExact shouldBe true
    zy.get.toNominalDouble shouldBe Some(1.380649E-23)
  }
  it should "fail to parse boltzmann with alternative minus" in {
    val zy = FuzzyNumber.parse("1.380649E−23")
    zy should matchPattern { case Failure(_) => }
  }
  it should "parse planck" in {
    val z = FuzzyNumber.parse(sPlanck)
    z should matchPattern { case Success(_) => }
    z.get.isExact shouldBe true
  }
  it should "parse c" in {
    val z = FuzzyNumber.parse("299792458") // m sec ∧ -1
    z should matchPattern { case Success(_) => }
    z.get.isExact shouldBe true
  }
  it should "parse avagadro" in {
    val z = FuzzyNumber.parse(sAvagadro)
    z should matchPattern { case Success(_) => }
    z.get.isExact shouldBe true
  }

  behavior of "the exact-decimal settings (#927)"

  it should "default to fourteen places and a marker of two zeros" in {
    val config = com.typesafe.config.ConfigFactory.load()
    config.getInt("number.parse.exact-decimal-places") shouldBe 14
    config.getInt("number.parse.exact-trailing-zeros") shouldBe 2
  }
  it should "read up to fourteen places as exact" in {
    NumberParser.parseValueWithFuzziness("0.12345678901234").map(_._2) shouldBe Success(None)
  }
  it should "read a fifteenth place as uncertain by half a unit" in {
    // DERIVED: half a unit in the fifteenth place is 5E-16 (Fuzziness.halfLastPlace(15)).
    NumberParser.parseValueWithFuzziness("0.123456789012345").map(_._2) shouldBe Success(Some(AbsoluteFuzz(5.0E-16, Box)))
  }
  it should "read a longer fractional part as exact when it ends in two zeros, and only then" in {
    NumberParser.parseValueWithFuzziness("0.12345678901234500").map(_._2) shouldBe Success(None)
    // DERIVED: one zero is not the marker, so sixteen places are uncertain by 5E-17.
    NumberParser.parseValueWithFuzziness("0.1234567890123450").map(_._2) shouldBe Success(Some(AbsoluteFuzz(5.0E-17, Box)))
  }

  behavior of "a stated tolerance (#201)"

  it should "read an absolute or relative tolerance as a Box, as render writes it" in {
    // DERIVED: ±0.005 is a half-width of 0.005; ±0.61% is a relative half-width of 0.0061; ±1% of 0.01.
    NumberParser.parseValueWithFuzziness("9.81±0.005") shouldBe Success(Rational(981, 100) -> Some(AbsoluteFuzz(0.005, Box)))
    NumberParser.parseValueWithFuzziness("67.65±0.61%") shouldBe Success(Rational(6765, 100) -> Some(RelativeFuzz(0.0061, Box)))
    NumberParser.parseValueWithFuzziness("9.81±1%") shouldBe Success(Rational(981, 100) -> Some(RelativeFuzz(0.01, Box)))
    NumberParser.parseValueWithFuzziness("9.81±1%").map(_._2.collect { case f: RelativeFuzz[Double] => f.stated }) shouldBe Success(Some(Some(Rational(1, 100))))
  }
  it should "read back a percentage that render writes, which failed at the ± (Robin's comment on #201)" in {
    for (w <- Seq("4.4816890703380645±5.1%", "67.6514577348514±0.66%"))
      withClue(s"$w: ") {
        FuzzyNumber.parse(w).map(_.render) shouldBe Success(w)
      }
  }
  it should "not read a tolerance with no digits" in {
    FuzzyNumber.parse("9.81±").isFailure shouldBe true
    FuzzyNumber.parse("9.81±%").isFailure shouldBe true
  }
}
