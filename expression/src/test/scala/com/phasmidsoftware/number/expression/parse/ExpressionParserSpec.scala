/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.eager.{Eager, NaturalExponential, WholeNumber}
import com.phasmidsoftware.number.expression.algebraic.QuadraticEquation
import com.phasmidsoftware.number.expression.expr.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class ExpressionParserSpec extends AnyFlatSpec with should.Matchers {

  behavior of "ExpressionParser"

  import com.phasmidsoftware.number.expression.parse.ExpressionParser.*

  it should "puremath number expressions" in {
    puremath"-1" shouldBe UniFunction(One, Negate)
    puremath"-(42)" shouldBe UniFunction(Literal(WholeNumber(42))(Some("42")), Negate)
    puremath"1+2" shouldBe BiFunction(One, Two, Sum)
    puremath"6*7" shouldBe BiFunction(Literal(WholeNumber(6))(Some("6")), Literal(WholeNumber(7))(Some("7")), Product)
    puremath"42/7" shouldBe BiFunction(Literal(WholeNumber(42))(Some("42")), UniFunction(Literal(WholeNumber(7))(Some("7")), Reciprocal), Product)
    puremath"6*(3+4)" shouldBe BiFunction(Literal(WholeNumber(6))(Some("6")), BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(4))(Some("4")), Sum), Product)
    puremath"\frac{42}{6}" shouldBe BiFunction(Literal(WholeNumber(42))(Some("42")), UniFunction(Literal(WholeNumber(6))(Some("6")), Reciprocal), Product)
    puremath"3^2" shouldBe BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(2))(Some("2")), Power)
    // NOTE this pinned the defect: -3^2 was (-3)^2. It is -(3^2) (#776).
    puremath"-3^2" shouldBe UniFunction(BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(2))(Some("2")), Power), Negate)
    puremath"2+3*4" shouldBe BiFunction(Two, BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(4))(Some("4")), Product), Sum)
    puremath"3^2+4" shouldBe BiFunction(BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(2))(Some("2")), Power), Literal(WholeNumber(4))(Some("4")), Sum)
    puremath"3^2+4*5" shouldBe BiFunction(BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(2))(Some("2")), Power), BiFunction(Literal(WholeNumber(4))(Some("4")), Literal(WholeNumber(5))(Some("5")), Product), Sum)
  }
  it should "render a difference as a difference, and read it back (#1008)" in {
    val latex = summon[com.phasmidsoftware.number.algebra.util.LatexRenderer[Expression]]
    val e = lazymath"\pi - 1"
    e.render shouldBe "𝛑 - 1"
    latex.toLatex(e) shouldBe "\\pi - 1"
    PlainParser.parse(e.render).get shouldBe puremath"\pi - 1"
    puremath"${latex.toLatex(e)}" shouldBe puremath"\pi - 1"
    // a sum of three terms, as an Aggregate, which orders its terms
    Aggregate(Sum, Seq(Pi, MinusOne, Two)).render shouldBe "-1 + 2 + 𝛑"
    Aggregate(Sum, Seq(Pi, UniFunction(E, Negate), Two)).render shouldBe "2 - (e) + 𝛑" // the parentheses are Negate's own
    // a negative first term keeps its sign
    BiFunction(MinusOne, Pi, Sum).render shouldBe "-1 + 𝛑"
  }

  it should "lazymath number expressions" in {
    lazymath"1" shouldBe One
    lazymath"-1" shouldBe MinusOne
    lazymath"-(42)" shouldBe Literal(WholeNumber(-42))(Some("-42"))
    lazymath"1+2" shouldBe Literal(WholeNumber(3))(Some("3"))
    lazymath"6*7" shouldBe Literal(WholeNumber(42))(Some("42"))
    lazymath"42/7" shouldBe Literal(WholeNumber(6))(Some("6"))
    lazymath"6*(3+4)" shouldBe Literal(WholeNumber(42))(Some("42"))
    lazymath"\frac{42}{6}" shouldBe Literal(WholeNumber(7))(Some("7"))
    lazymath"3^2" shouldBe Literal(WholeNumber(9))(Some("9"))
    // NOTE this pinned the defect: -3^2 was (-3)^2 = 9. It is -(3^2) = -9 (#776).
    lazymath"-3^2" shouldBe Literal(WholeNumber(-9))(Some("-9"))
    lazymath"2+3*4" shouldBe Literal(WholeNumber(14))(Some("14"))
    lazymath"3^2+4" shouldBe Literal(WholeNumber(13))(Some("13"))
    lazymath"3^2+4*5" shouldBe Literal(WholeNumber(29))(Some("29"))
  }
  // NOTE don't worry about highlighting issues here. The code is good.
  it should "puremath pi" in {
    puremath"""\pi""" shouldBe Pi
    puremath"""2\pi""" shouldBe BiFunction(Two, Pi, Product)
    puremath"""2*\pi""" shouldBe BiFunction(Two, Pi, Product)
    puremath"""\pi^2""" shouldBe BiFunction(Pi, Two, Power)
  }
  it should "lazymath pi" in {
    lazymath"""\pi""" shouldBe Pi
    lazymath"""2\pi""" shouldBe BiFunction(Two, Pi, Product)
    lazymath"""2*\pi""" shouldBe BiFunction(Two, Pi, Product)
    lazymath"""\pi^2""" shouldBe BiFunction(Pi, Two, Power)
  }
  // NOTE gamma had no test here at all, which is how it went unnoticed that it was the one
  // constant on that list parsing to a Literal of the Double-backed core value rather than to
  // the symbolic constant its neighbours use. It now gives EulerMascheroni, and so carries all
  // fifty of gamma's places rather than a Double's sixteen (#689, item 2).
  it should "puremath gamma" in {
    puremath"""𝛾""" shouldBe EulerMascheroni
    puremath"""2𝛾""" shouldBe BiFunction(Two, EulerMascheroni, Product)
    // Wolfram: N[EulerGamma, 50] truncated to 50 places, which is Constants.gammaDigits.
    puremath"""𝛾""".materialize.render shouldBe
        "0.57721566490153286060651209008240243104215933593992*"
  }
  it should "lazymath gamma" in {
    lazymath"""𝛾""" shouldBe EulerMascheroni
    lazymath"""𝛾""".materialize.render shouldBe
        "0.57721566490153286060651209008240243104215933593992*"
  }
  it should "puremath e" in {
    puremath"""\e""" shouldBe E
    puremath"""\mathrm{e}""" shouldBe E
    puremath"""\e^2""" shouldBe BiFunction(E, Two, Power)
  }
  it should "lazymath e" in {
    lazymath"""\e""" shouldBe E
    lazymath"""\mathrm{e}""" shouldBe E
    lazymath"""\e^2""" shouldBe Literal(NaturalExponential(WholeNumber(2))) // #906: e² is exact; was exp(2)
  }
  it should "puremath functions" in {
    puremath"""\sin(\pi)""" shouldBe UniFunction(Pi, Sine)
    puremath"""\cos(\pi)""" shouldBe UniFunction(Pi, Cosine)
    puremath"""\tan(\pi)""" shouldBe BiFunction(UniFunction(Pi, Sine), UniFunction(UniFunction(Pi, Cosine), Reciprocal), Product)
    puremath"""\ln(\e)""" shouldBe UniFunction(E, Ln)
    puremath"""\sin(\pi * -1)""" shouldBe UniFunction(BiFunction(Pi, UniFunction(One, Negate), Product), Sine)
  }
  it should "lazymath functions" in {
    val result = UniFunction(BiFunction(Pi, UniFunction(One, Negate), Product), Sine).operandsMatcher(
      UniFunction(BiFunction(Pi, UniFunction(One, Negate), Product), Sine)
    )
    result.successful shouldBe true
    println(result.get.debug)

    lazymath"""\sqrt{2}""" shouldBe QuadraticRoot(QuadraticEquation(0, -2), 0)
    lazymath"√2" shouldBe QuadraticRoot(QuadraticEquation(0, -2), 0)
    lazymath"""\sin(\pi)""" shouldBe Zero
    lazymath"""\cos(\pi)""" shouldBe MinusOne
    lazymath"""\tan(\pi)""" shouldBe Zero
    lazymath"""\ln(\e)""" shouldBe One
    math"""\sin(\pi * -1)""" shouldBe Eager.zero
    val actual = lazymath"""\sin(\pi * -1)"""
    val expected = UniFunction(UniFunction(Pi, Negate), Sine)
    withClue(s"actual: ${actual.debug}\nexpected: ${expected.debug}\n") {
      actual shouldBe expected // NOTE that we accept that this does not simplify down to Zero
    }
    lazymath"""\exp(2)""" shouldBe Literal(NaturalExponential(WholeNumber(2))) // #906: e² is exact; was exp(2)
  }
  it should "puremath symbols" in {
    puremath"½" shouldBe Half
    puremath"2𝛑" shouldBe BiFunction(Two, Pi, Product)
    puremath"2*π" shouldBe BiFunction(Two, Pi, Product)
    puremath"∞" shouldBe Infinity
  }
  it should "lazymath symbols" in {
    lazymath"½" shouldBe Half
    lazymath"2𝛑" shouldBe BiFunction(Two, Pi, Product)
    lazymath"2*π" shouldBe BiFunction(Two, Pi, Product)
    lazymath"∞" shouldBe Infinity
  }

  it should "give a Noop, not throw, when only part of the input parses (#588)" in {
    ExpressionParser.parse("1)") shouldBe a[Noop]
    ExpressionParser.parse("1+") shouldBe a[Noop]
  }

}
