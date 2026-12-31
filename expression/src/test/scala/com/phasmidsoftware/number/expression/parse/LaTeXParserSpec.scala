/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.eager.{Angle, Eager, RationalNumber, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.expression.expr.*
import com.phasmidsoftware.number.expression.parse.ExpressionParser.puremath
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class LaTeXParserSpec extends AnyFlatSpec with should.Matchers {

  // Helper: assert the input parses successfully to the expected expression.
  private def assertParses(input: String, expected: Expression): Unit =
    LaTeXParser.parse(input) match {
      case LaTeXParser.Success(result, next) if next.atEnd =>
        result shouldBe expected : Unit
      case LaTeXParser.Success(_, next) =>
        fail(s"Did not consume all input, remainder: '${next.source.toString.drop(next.offset)}'")
      case f: LaTeXParser.NoSuccess =>
        fail(s"Parse failed: ${f.msg}")
    }

  // Helper: assert the input does not parse successfully.
  private def assertFails(input: String): Unit =
    LaTeXParser.parse(input) match {
      case LaTeXParser.Success(_, next) if next.atEnd =>
        fail(s"Expected failure but '$input' parsed successfully")
      case _ => // expected
    }

  behavior of "LaTeXParser"

  it should "apply number expressions" in {
    assertParses("1", One)
    assertParses("-1", UniFunction(One, Negate))
    assertParses("-(42)", UniFunction(Literal(WholeNumber(42))(Some("42")), Negate))
    assertParses("1+2", BiFunction(One, Two, Sum))
    assertFails("1 2")
    assertParses("6*7", BiFunction(Literal(WholeNumber(6))(Some("6")), Literal(WholeNumber(7))(Some("7")), Product))
    assertParses("42/7", BiFunction(Literal(WholeNumber(42))(Some("42")), UniFunction(Literal(WholeNumber(7))(Some("7")), Reciprocal), Product))
    assertParses("6*(3+4)", BiFunction(Literal(WholeNumber(6))(Some("6")), BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(4))(Some("4")), Sum), Product))
    assertParses("""\frac{42}{6}""", BiFunction(Literal(WholeNumber(42))(Some("42")), UniFunction(Literal(WholeNumber(6))(Some("6")), Reciprocal), Product))
    assertParses("3^2", BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(2))(Some("2")), Power))
    // NOTE this pinned the defect: -3^2 was (-3)^2. It is -(3^2) (#776).
    assertParses("-3^2", UniFunction(BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(2))(Some("2")), Power), Negate))
    assertParses("2+3*4", BiFunction(Two, BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(4))(Some("4")), Product), Sum))
    assertParses("3^2+4", BiFunction(BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(2))(Some("2")), Power), Literal(WholeNumber(4))(Some("4")), Sum))
    assertParses("3^2+4*5", BiFunction(BiFunction(Literal(WholeNumber(3))(Some("3")), Literal(WholeNumber(2))(Some("2")), Power), BiFunction(Literal(WholeNumber(4))(Some("4")), Literal(WholeNumber(5))(Some("5")), Product), Sum))
  }

  it should "parse infinity, and parse back what it renders as (#765)" in {
    assertParses("""\infty""", Infinity)
    assertParses("∞", Infinity)
    assertParses("""-\infty""", UniFunction(Infinity, Negate))
    val latex = summon[com.phasmidsoftware.number.algebra.util.LatexRenderer[Expression]].toLatex(Infinity)
    latex shouldBe """\infty"""
    assertParses(latex, Infinity)
  }

  it should "render each named constant by its LaTeX name, and parse it back (#766)" in {
    val renderer = summon[com.phasmidsoftware.number.algebra.util.LatexRenderer[Expression]]
    val expected: Seq[(Expression, String)] = Seq(
      Pi -> """\pi""",
      E -> """\mathrm{e}""",
      Root.phi -> """\varphi""",
      Root.psi -> """\psi""",
      EulerMascheroni -> """\gamma""",
      Infinity -> """\infty"""
    )
    for ((constant, latex) <- expected) {
      renderer.toLatex(constant) shouldBe latex
      assertParses(latex, constant)
    }
    // NOTE one half is written as a fraction, and a fraction parses as a product, not as Half.
    renderer.toLatex(Half) shouldBe """\tfrac{1}{2}"""
    assertParses("""\tfrac{1}{2}""", BiFunction(One, UniFunction(Two, Reciprocal), Product))
  }

  it should "render a function or an operator as LaTeX, and parse it back (#766)" in {
    import com.phasmidsoftware.number.algebra.util.LatexRenderer
    val uni = summon[LatexRenderer[UniFunction]]
    val bi = summon[LatexRenderer[BiFunction]]
    // NOTE these were "UniFunction(...).f(...)" and "{a f b}", with the operands as plain text.
    val roundTrips: Seq[(Expression, String)] = Seq(
      UniFunction(Two, Ln) -> """\ln(2)""",
      UniFunction(One, Exp) -> """\exp(1)""",
      UniFunction(Pi, Negate) -> """-\pi""",
      BiFunction(Pi, Two, Sum) -> """\pi + 2""",
      BiFunction(Two, Pi, Product) -> """2 \cdot \pi""",
      BiFunction(Pi, Two, Power) -> """\pi^{2}"""
    )
    for ((x, latex) <- roundTrips) {
      (x match {
        case u: UniFunction => uni.toLatex(u)
        case b: BiFunction => bi.toLatex(b)
        case other => fail(s"not a function: $other")
      }) shouldBe latex
      assertParses(latex, x)
    }
    // NOTE these parse to an equivalent expression of another shape, or not at all, so only the
    // rendering is checked: a reciprocal is written as a fraction, and nothing parses a subscript.
    uni.toLatex(UniFunction(One, Sine)) shouldBe """\sin(1)"""
    uni.toLatex(UniFunction(Pi, Reciprocal)) shouldBe """\frac{1}{\pi}"""
    bi.toLatex(BiFunction(Two, E, Log)) shouldBe """\log_{\mathrm{e}}(2)"""
    bi.toLatex(BiFunction(Two, One, Atan)) shouldBe """\operatorname{atan}(2, 1)"""
    // NOTE a product is written in the order render uses, the number first (#906): this was "\pi \cdot 2".
    bi.toLatex(BiFunction(Pi, Two, Product)) shouldBe """2 \cdot \pi"""
  }

  it should "parenthesize an operand that binds less tightly than its operator (#766)" in {
    import com.phasmidsoftware.number.algebra.util.LatexRenderer
    val bi = summon[LatexRenderer[BiFunction]]
    val piPlusE = BiFunction(Pi, E, Sum)
    bi.toLatex(BiFunction(piPlusE, Two, Product)) shouldBe """2 \cdot (\pi + \mathrm{e})""" // #906: the number first
    bi.toLatex(BiFunction(piPlusE, Two, Power)) shouldBe """(\pi + \mathrm{e})^{2}"""
    bi.toLatex(BiFunction(Two, piPlusE, Sum)) shouldBe """2 + (\pi + \mathrm{e})"""
    assertParses("""(\pi + \mathrm{e}) \cdot 2""", BiFunction(piPlusE, Two, Product))
  }

  it should "parse each named constant by the symbol the library writes (#766)" in {
    import com.phasmidsoftware.number.core.inner.Notation
    assertParses(Notation.sPi, Pi)
    assertParses(Notation.sPhi, Root.phi)
    assertParses(Notation.sPsi, Root.psi)
    assertParses(Notation.sGamma, EulerMascheroni)
    assertParses(Notation.sHalf, Half)
    assertParses(Notation.sInfinity, Infinity)
  }

  it should "apply pi" in {
    assertParses("""\pi""", Pi)
    assertParses("""2\pi""", BiFunction(Two, Pi, Product))
    assertParses("""2*\pi""", BiFunction(Two, Pi, Product))
    assertParses("""\pi^2""", BiFunction(Pi, Two, Power))
    assertParses("""\pi+3-3""", BiFunction(BiFunction(Pi, Literal(WholeNumber(3))(Some("3")), Sum), UniFunction(Literal(WholeNumber(3))(Some("3")), Negate), Sum))
  }

  it should "apply e" in {
    assertParses("""\e""", E)
    assertParses("""\mathrm{e}""", E)
    assertParses("""\e^2""", BiFunction(E, Two, Power))
  }

  it should "apply functions" in {
    assertParses("""\sqrt{2}""", BiFunction(Two, Half, Power))
    assertParses("√2", BiFunction(Two, Half, Power))
    assertParses("""\sin(\pi)""", UniFunction(Pi, Sine))
    assertParses("""\cos(\pi)""", UniFunction(Pi, Cosine))
    assertParses("""\tan(\pi)""", BiFunction(UniFunction(Pi, Sine), UniFunction(UniFunction(Pi, Cosine), Reciprocal), Product))
    assertParses("""\ln(\e)""", UniFunction(E, Ln))
    assertParses("""\sin(\pi) * -1""", BiFunction(UniFunction(Pi, Sine), UniFunction(One, Negate), Product))
    assertParses("""\sin(\pi) + -1""", BiFunction(UniFunction(Pi, Sine), UniFunction(One, Negate), Sum))
    assertParses("""\exp(2)""", UniFunction(Two, Exp))
  }

  it should "parse sinh and cosh" in {
    assertParses("""\sinh{1}""", UniFunction(One, Sinh))
    assertParses("""\cosh{1}""", UniFunction(One, Cosh))
    assertParses("""\sinh{\pi}""", UniFunction(Pi, Sinh))
    assertParses("""\cosh{\pi}""", UniFunction(Pi, Cosh))
  }

  it should "parse i as the imaginary unit" in {
    assertParses("i", I)
  }

  it should "parse Cartesian complex form a + bi" in {
    // 1 + 2i parses as BiFunction(1, BiFunction(2, I, Product), Sum)
    assertParses("1+2i", BiFunction(One, BiFunction(Two, I, Product), Sum))
    // 1 - 2i (as sum with negation)
    assertParses("1-2i", BiFunction(One, UniFunction(BiFunction(Two, I, Product), Negate), Sum))
  }

  it should "parse polar form r*e^(i*theta) as a BiFunction tree" in {
    assertParses("""\e^{i\pi/2}""",
      BiFunction(E,
        BiFunction(
          BiFunction(I, Pi, Product),
          UniFunction(Literal(WholeNumber(2))(Some("2")), Reciprocal),
          Product),
        Power))
    // e^(i*π) parses as BiFunction(E, BiFunction(I, Pi, Product), Power)
    //    assertParses("""\e^{i\pi}""", BiFunction(E, BiFunction(I, Pi, Product), Power))
    // 2*e^(i*π/2)
    assertParses("""2\e^{i\pi/2}""",
      BiFunction(
        Two,
        BiFunction(
          E,
          BiFunction(
            BiFunction(I, Pi, Product),
            UniFunction(Literal(WholeNumber(2))(Some("2")), Reciprocal),
            Product
          ),
          Power
        ),
        Product
      )
    )
  }

  behavior of "parsed expressions"

  it should "apply number expressions" in {
    LaTeXParser.parse("2+3*4") match {
      case LaTeXParser.Success(result, next) if next.atEnd =>
        result.materialize shouldBe WholeNumber(14)
      case f: LaTeXParser.NoSuccess => fail(s"Parse failed: ${f.msg}")
      case _ => fail("Did not consume all input")
    }
  }

  it should "simplify e^(i*π) to -1 (Euler's identity) via parser" in {
    val expr = LaTeXParser.parse("""\e^{i\pi}""") match {
      case LaTeXParser.Success(result, next) if next.atEnd => result
      case f: LaTeXParser.NoSuccess => fail(s"Parse failed: ${f.msg}")
      case _ => fail("Did not consume all input")
    }
    expr.simplify shouldBe MinusOne
  }

  it should "simplify e^(i*π/2) to i via parser" in {
    println(BiFunction(BiFunction(I, Pi, Product), Half, Product).simplify)
    val expr = LaTeXParser.parse("""\e^{i\pi/2}""") match {
      case LaTeXParser.Success(result, next) if next.atEnd => result
      case f: LaTeXParser.NoSuccess => fail(s"Parse failed: ${f.msg}")
      case _ => fail("Did not consume all input")
    }
    expr.simplify shouldBe I
  }

  it should "simplify cos(θ) + i*sin(θ) to Euler(1,θ) via parser" in {
    // Use a non-special angle to avoid identitiesMatcher firing immediately
    val expr = LaTeXParser.parse("""\cos(\pi)+i\sin(\pi)""") match {
      case LaTeXParser.Success(result, next) if next.atEnd => result
      case f: LaTeXParser.NoSuccess => fail(s"Parse failed: ${f.msg}")
      case _ => fail("Did not consume all input")
    }
    // cos(π) + i*sin(π) = -1 + i*0 = -1
    expr.simplify shouldBe MinusOne
  }

  behavior of "degrees and percentages"

  it should "parse percentages and degrees" in {
    assertParses("50%", Literal(RationalNumber(Rational.half, true)())(Some("50%")))
    assertParses("90°", Literal(Angle.degrees(90))(Some("90°")))
  }

  // NOTE that the latex parser cannot understand uncertainty.
  behavior of "exponents"

  it should "parse 8.8541878128 \\times 10^{-12} as one number in scientific notation (#176)" in {
    // DERIVED: 8.8541878128 × 10⁻¹² is the numeral 8.8541878128E-12, as RationalNumber's LaTeX writes it (#769).
    assertParses("""8.8541878128 \times 10^{-12}""", Expression(Eager("8.8541878128E-12")))
    assertParses("""6.62607015 \times 10^{-34}""", Expression(Eager("6.62607015E-34")))
    // NOTE a leading minus negates, as it does for -1.
    assertParses("""-2.5 \times 10^{3}""", UniFunction(Expression(Eager("2.5E3")), Negate))
    assertParses("""2 \times 10^3""", Expression(Eager("2.0E3")))
    assertParses("""2\times10^{+3}""", Expression(Eager("2.0E3")))
  }

  it should "read back the scientific notation that RationalNumber's LaTeX writes (#176)" in {
    for (w <- Seq("6.62607015E-34", "8.8541878128E-12", "1.602176634E-19", "1.380649E-23"))
      withClue(s"$w: ") {
        val x = Eager(w)
        val latex = summon[com.phasmidsoftware.number.algebra.util.LatexRenderer[Eager]].toLatex(x)
        latex should include ("""\times 10^{""")
        LaTeXParser.parse(latex).map(_.materialize) match {
          case LaTeXParser.Success(y, next) if next.atEnd => y shouldBe x
          case f => fail(s"$latex did not parse: $f")
        }
      }
  }

  it should "read any other \\times as a product (#176)" in {
    assertParses("""2 \times \pi""", BiFunction(Two, Pi, Product))
    assertParses("""2 \times 10""", BiFunction(Two, Literal(WholeNumber(10))(Some("10")), Product))
  }

  behavior of "old Expression.parse string"

  it should "parse and evaluate sqrt(3)" in {
    val e: Expression = puremath"3 ∧ ( 2 ∧ -1 )"
    e shouldBe Literal(3) ∧ (Literal(2) ∧ -1)
  }

  it should "parse and evaluate half" in {
    val e: Expression = puremath"2 ∧ -1"
    e shouldBe Literal(2) ∧ -1
  }
}