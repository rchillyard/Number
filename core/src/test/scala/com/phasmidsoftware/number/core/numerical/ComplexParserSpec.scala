/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, ComplexPolar, FuzzyNumber}
import com.phasmidsoftware.number.core.numerical.ComplexParser
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import scala.util._

class ComplexParserSpec extends AnyFlatSpec with should.Matchers {

  behavior of "ComplexParser"

  it should "doParse" in {

    val parser = new ComplexParser
    parser.doParse("1i0") should matchPattern { case Success(ComplexCartesian(FuzzyNumber.one, FuzzyNumber.zero)) => }
    parser.doParse("1i1") should matchPattern { case Success(ComplexCartesian(FuzzyNumber.one, FuzzyNumber.one)) => }
    parser.doParse("0i1") should matchPattern { case Success(ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.one)) => }
    parser.doParse("1ipi") should matchPattern { case Success(ComplexPolar(FuzzyNumber.one, FuzzyNumber.pi, 1)) => }
    parser.doParse("1i0.5pi") should matchPattern { case Success(ComplexPolar(FuzzyNumber.one, FuzzyNumber.piBy2, 1)) => }
    parser.doParse("0ipi") should matchPattern { case Success(ComplexPolar(FuzzyNumber.zero, FuzzyNumber.pi, 1)) => }

    parser.doParse("1+i0") should matchPattern { case Success(ComplexCartesian(FuzzyNumber.one, FuzzyNumber.zero)) => }
    parser.doParse("1+i1") should matchPattern { case Success(ComplexCartesian(FuzzyNumber.one, FuzzyNumber.one)) => }
    parser.doParse("0+i1") should matchPattern { case Success(ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.one)) => }
    parser.doParse("1+ipi") should matchPattern { case Success(ComplexPolar(FuzzyNumber.one, FuzzyNumber.pi, 1)) => }
    parser.doParse("1i0.5pi") should matchPattern { case Success(ComplexPolar(FuzzyNumber.one, FuzzyNumber.piBy2, 1)) => }
    parser.doParse("0+ipi") should matchPattern { case Success(ComplexPolar(FuzzyNumber.zero, FuzzyNumber.pi, 1)) => }

    parser.doParse("1-i0") should matchPattern { case Success(ComplexCartesian(FuzzyNumber.one, FuzzyNumber.zero)) => }
    parser.doParse("1-i1") should matchPattern { case Success(ComplexCartesian(FuzzyNumber.one, FuzzyNumber.negOne)) => }
    parser.doParse("0-i1") should matchPattern { case Success(ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.negOne)) => }
    parser.doParse("1-ipi") should matchPattern { case Success(ComplexPolar(FuzzyNumber.one, FuzzyNumber.minusPi, 1)) => }
//    parser.doParse("1-i0.5pi") should matchPattern { case Success(ComplexPolar(Number.one, negate(Number.piBy2), 1)) => }
    parser.doParse("0-ipi") should matchPattern { case Success(ComplexPolar(FuzzyNumber.zero, FuzzyNumber.minusPi, 1)) => }
  }

}
