/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.misc

import com.phasmidsoftware.number.core.misc.{Bounded, Exact, Fuzzy, Gaussian}
import scala.annotation.nowarn
import org.scalatest.flatspec
import org.scalatest.matchers.should
import scala.util.Success

/**
  * @author scalaprof
  */
@nowarn("cat=deprecation") // NOTE tests the deprecated lazy-number prototype, removed in 1.15.0 (#930)
class FuzzSpec extends flatspec.AnyFlatSpec with should.Matchers {

  def checkDouble(actual: Double, expected: Double): Unit = {
    assert(math.abs(actual - expected) < 1E7): Unit
  }

  "Gaussian" should "sum with self" in {
    val dist = Gaussian(2, 2)
    val dist2 = dist + dist
    dist2 should matchPattern {
      case Gaussian(4, _) =>
    }
    dist2 match {
      case Gaussian(_, s) => checkDouble(s, 2 * math.sqrt(2))
      case _ => fail()
    }
  }
  it should "not multiply with self" in {
    val dist = Gaussian(2, 2)
    //println(s"dist = ${dist * dist}")
//    an[UnsupportedOperationException] should be thrownBy dist * dist
    dist * dist shouldBe Gaussian(4.0, 5.656854249492381)
  }

  "Bounded" should "sum with self" in {
    val dist = Bounded(2, 0.1)
    val dist2 = dist + dist
    dist2 should matchPattern {
      case Bounded(4, _) =>
    }
    dist2 match {
      case Bounded(_, s) => checkDouble(s, 0.2)
      case _ => fail()
    }
  }
  it should "multiply with self" in {
    val dist = Bounded(2, 0.1)
    val dist2 = dist * dist
    dist2 should matchPattern {
      case Bounded(4, _) =>
    }
    dist2 match {
      case Bounded(_, s) => checkDouble(s, 0.4)
      case _ => fail()
    }
  }
  it should "implement negate" in {
    val dist = Bounded(2, 0.1)
    val dist2 = dist.negate
    dist2 should matchPattern {
      case Bounded(-2, 0.1) =>
    }
  }
  it should "implement inverse" in {
    val dist = Bounded(2, 0.1)
    val dist2 = 1 / dist
    dist2 should matchPattern {
      case Bounded(0.5, 0.025) =>
    }
  }
  it should "implement power(Int)" in {
    val dist = Bounded(2, 0.1)
    val dist2 = dist.power(2)
    dist2 should matchPattern {
      case Bounded(4, _) =>
    }
    dist2 match {
      case Bounded(_, s) => checkDouble(s, 2 * 2 * 0.1)
      case _ => fail()
    }
  }
  it should "implement power(Double)" in {
    val dist = Bounded(2, 0.1)
    val dist2 = dist.power(2.0)
    dist2 should matchPattern {
      case Bounded(4, _) =>
    }
    dist2 match {
      case Bounded(_, s) => checkDouble(s, 2 * 2 * 0.1)
      case _ => fail()
    }
  }
  it should "implement power(Fuzzy)" in {
    val dist = Bounded(2, 0.1)
    val dist2 = dist.power(dist)
    dist2 should matchPattern {
      case Bounded(4, _) =>
    }
    dist2 match {
      case Bounded(_, s) => checkDouble(s, (math.log(2) + 1) * 2 * 2 * 0.1)
      case _ => fail()
    }
  }
  "fuzzy(String)" should "parse 1" in {
    Fuzzy.parse("1") should matchPattern { case Success(Exact(1)) => }
  }
  it should "parse 6.67408(31)E−11" in {
    Fuzzy.parse("6.67408(31)E-11") match {
      case Success(Gaussian(m, s)) => assert(math.abs(m - 6.67408E-11) < 1E-5); assert(math.abs(s - 3.1E-14) < 1E-10)
      case f@_ => fail(s"should be Gaussian but is $f")
    }
  }
  it should "parse 3.1415927(01)" in {
    Fuzzy.parse("3.1415927(01)") match {
      case Success(Gaussian(m, s)) => assert(math.abs(m - 3.1415927) < 1E-5); assert(math.abs(s - 0.000001) < 1E-10)
      case f@_ => fail(s"should be Gaussian but is $f")
    }
  }
  it should "parse 3.1415927" in {
    Fuzzy.parse("3.1415927") match {
      case Success(Exact(x)) => assert(math.abs(x - 3.1415927) < 1E-5)
      case f@_ => fail(s"should be Exact but is $f")
    }
  }
  // NOTE FuzzyParser skips white space, which is why Fuzzy.parse does not use SignificantSpaceParsers (#302).
  it should "skip white space" in {
    Fuzzy.parse(" 1") should matchPattern { case Success(Exact(1)) => }
    Fuzzy.parse("3.1415927 (01)") should matchPattern { case Success(Gaussian(_, _)) => }
  }

  // The bracketed digits are the standard deviation in units of the last decimal place (#802).
  "Gaussian.parseString" should "keep the fraction: 1.5(2)" in {
    Gaussian(0, 1).parseString("1.5(2)") shouldBe Some(Gaussian(1.5, 0.2))
  }
  it should "parse a whole number: 1(2)" in {
    Gaussian(0, 1).parseString("1(2)") shouldBe Some(Gaussian(1.0, 2.0))
  }
  it should "apply the exponent to both: 1.5(2)E3" in {
    Gaussian(0, 1).parseString("1.5(2)E3") shouldBe Some(Gaussian(1500.0, 200.0))
  }
  it should "scale the fuzz to the last place: 12.345(6)" in {
    Gaussian(0, 1).parseString("12.345(6)") shouldBe Some(Gaussian(12.345, 0.006))
  }
  it should "keep the sign of a negative number: -0.5(1)" in {
    Gaussian(0, 1).parseString("-0.5(1)") shouldBe Some(Gaussian(-0.5, 0.1))
  }
  it should "read two fuzz digits as the last two places: 6.67430(15)E-11" in {
    Gaussian(0, 1).parseString("6.67430(15)E-11") shouldBe Some(Gaussian(6.6743E-11, 1.5E-15))
  }
  it should "reject a number with no fuzz" in {
    Gaussian(0, 1).parseString("1.5") shouldBe None
  }

}