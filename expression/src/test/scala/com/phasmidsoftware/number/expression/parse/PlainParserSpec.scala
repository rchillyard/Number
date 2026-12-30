/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.eager.{Eager, Real, WholeNumber}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Fuzziness, Gaussian, Rational, RelativeFuzz}
import com.phasmidsoftware.number.expression.expr.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.Success

/**
  * The plain-text parser builds an `Expression` (#777); until then it was expression's
  * `ExpressionParser`, which built a token sequence that nothing read. The grammar's structure is tested on its own in algebra's PlainGrammarSpec;
  * these tests are of what `ExpressionAlgebra` builds from it.
  */
class PlainParserSpec extends AnyFlatSpec with should.Matchers {

  behavior of "PlainParser"

  private val p = PlainParser

  private def literal(n: Int): Expression = Literal(WholeNumber(n))

  it should "apply number expressions" in {
    p.apply("1") shouldBe Success(One)
    p.apply("1+2") shouldBe Success(BiFunction(One, Two, Sum))
    p.apply("6*7") shouldBe Success(BiFunction(literal(6), literal(7), Product))
    p.apply("6*(3+4)") shouldBe Success(BiFunction(literal(6), BiFunction(literal(3), literal(4), Sum), Product))
    p.apply("42/6") shouldBe Success(BiFunction(literal(42), UniFunction(literal(6), Reciprocal), Product))
    p.apply("1-2") shouldBe Success(BiFunction(One, UniFunction(Two, Negate), Sum))
  }
  it should "apply powers, with a leading minus looser than a power" in {
    p.apply("2^2") shouldBe Success(BiFunction(Two, Two, Power))
    p.apply("-2^2") shouldBe Success(UniFunction(BiFunction(Two, Two, Power), Negate))
  }
  it should "apply pi" in {
    p.apply("pi") shouldBe Success(Pi)
    // NOTE this parser did not take "PI", which core's did; both now read Lexicon.pi (#772).
    p.apply("PI") shouldBe Success(Pi)
    p.apply("π") shouldBe Success(Pi)
    p.apply("𝛑") shouldBe Success(Pi)
    p.apply("\uD835\uDED1") shouldBe Success(Pi)
  }
  it should "not take the text of a unicode escape for pi (#766)" in {
    // NOTE a triple-quoted string does not process a unicode escape, so this is twelve characters,
    // a backslash, "u", "D835" and so on, not the bold pi. It used to parse as Pi because the
    // parser had the same twelve characters as one of its alternatives.
    val text = """\uD835\uDED1"""
    text.length shouldBe 12
    p.apply(text).isSuccess shouldBe false
  }
  it should "apply e" in {
    p.apply("e") shouldBe Success(E)
    p.apply("𝜀") shouldBe Success(E)
  }
  it should "fail with a PlainParserException" in {
    p.apply("1+").failed.get shouldBe a[PlainParserException]
  }

  behavior of "a rational times a square root or an angle (#1060, #1061, #1062, #1063)"

  /**
    * The class, rendering and exactness of what a formula materializes to.
    */
  private def materialized(w: String): scala.util.Try[(String, String, Boolean)] =
    p.apply(w).map(_.materialize).map(x => (x.getClass.getSimpleName, x.render, x.isExact))

  it should "give an exact value for a whole number times a square root, in either order (#1060)" in {
    // DERIVED: (2√3)² = 4·3 = 12, so 2√3 = √12, just as ½√3 = √¾.
    for (w <- Seq("2*sqrt(3)", "sqrt(3)*2", "sqrt(3)+sqrt(3)"))
      materialized(w) shouldBe Success(("InversePower", "√12", true))
    materialized("1/2*sqrt(3)") shouldBe Success(("InversePower", "√¾", true))
  }
  it should "multiply by a root, not raise to its power: √9·2 is 6, not 8 (#1063)" in {
    for (w <- Seq("sqrt(9)*2", "2*sqrt(9)"))
      materialized(w) shouldBe Success(("WholeNumber", "6", true))
  }
  it should "keep the sign of a negative multiplier of a square root (#1063)" in {
    // NOTE -½·√3 was the exact, and wrong, √¾. It is approximate now, with the right sign (see the CONSIDER in Product.matchExact).
    for (w <- Seq("-1/2*sqrt(3)", "sqrt(3)*(-1/2)", "-2*sqrt(3)"))
      p.apply(w).get.materialize.signum shouldBe -1
    // DERIVED: -2√3 + 2√3 = 0, and 2√3·√3 = 2·3 = 6.
    materialized("-2*sqrt(3)+2*sqrt(3)") shouldBe Success(("WholeNumber", "0", true))
    materialized("2*sqrt(3)*sqrt(3)") shouldBe Success(("WholeNumber", "6", true))
  }
  it should "multiply a whole number and an angle exactly, in either order (#1061)" in {
    p.apply("2*pi").map(_.materialize) shouldBe p.apply("pi*2").map(_.materialize)
    p.apply("3*pi").map(_.materialize) shouldBe p.apply("pi*3").map(_.materialize)
    materialized("2*pi").map(_._3) shouldBe Success(true)
    materialized("pi/2") shouldBe Success(("Angle", "½𝛑", true))
  }
  it should "render the angle it holds, not the point it reduces to (#1061)" in {
    // NOTE these rendered as 0𝛑, 𝛑, -½𝛑 and 𝛑 until #1061, when the angle was normalized to (-𝛑, 𝛑] first.
    for (w <- Seq("2*pi", "pi*2", "pi+pi"))
      materialized(w) shouldBe Success(("Angle", "2𝛑", true))
    materialized("3*pi").map(_._2) shouldBe Success("3𝛑")
    materialized("pi*7/2").map(_._2) shouldBe Success("3.5𝛑")
    materialized("pi*(-1)").map(_._2) shouldBe Success("-𝛑")
    materialized("-pi/2").map(_._2) shouldBe Success("-½𝛑")
    materialized("pi").map(_._2) shouldBe Success("𝛑")
    materialized("pi-pi").map(_._2) shouldBe Success("0𝛑")
  }
  it should "divide an angle by itself to give 1, not the zero angle (#1062)" in {
    for (w <- Seq("pi/pi", "(pi/2)/(pi/2)", "(2*pi)/(2*pi)"))
      materialized(w) shouldBe Success(("WholeNumber", "1", true))
    materialized("pi-pi") shouldBe Success(("Angle", "0𝛑", true))
  }

  behavior of "a quotient of two angles (#1064)"

  it should "be the exact rational, whatever the divisor" in {
    // DERIVED: n𝛑 / m𝛑 = n/m. These were exact only when the divisor was the constant 𝛑.
    for ((w, expected) <- Seq("pi/(2*pi)" -> "½", "pi/(pi*2)" -> "½", "pi/(pi/2)" -> "2", "(pi/3)/(pi/2)" -> "⅔",
                              "(pi/2)/(2*pi)" -> "¼", "(2*pi)/(pi/2)" -> "4", "pi/(pi+pi)" -> "½", "3*pi/(2*pi)" -> "1.5"))
      materialized(w).map(x => (x._2, x._3)) shouldBe Success((expected, true))
  }
  it should "still cancel with the constant 𝛑 as divisor" in {
    materialized("(pi/2)/pi").map(_._2) shouldBe Success("½")
    materialized("(2*pi)/pi").map(_._2) shouldBe Success("2")
  }
  it should "leave a number over an angle, and an angle over a number, as they were" in {
    materialized("1/(2*pi)").map(_._3) shouldBe Success(false)
    materialized("e/(2*pi)").map(_._3) shouldBe Success(false)
    materialized("(pi/3)/(2/3)") shouldBe Success(("Angle", "½𝛑", true))
  }

  behavior of "sine and cosine of a multiple of 𝛑/6 or 𝛑/4 (#1070)"

  it should "give the exact values in the table" in {
    // DERIVED: sin(𝛑/6) = cos(𝛑/3) = ½; sin(𝛑/3) = cos(𝛑/6) = ½√3 = √¾; sin(𝛑/4) = cos(𝛑/4) = √½.
    for ((w, expected) <- Seq("sin(pi/6)" -> "½", "cos(pi/3)" -> "½", "sin(pi/3)" -> "√¾", "cos(pi/6)" -> "√¾",
                              "sin(5*pi/6)" -> "½", "sin(7*pi/6)" -> "-½", "cos(2*pi/3)" -> "-½", "sin(3*pi/4)" -> "√½",
                              "cos(-pi/3)" -> "½", "sin(-pi/6)" -> "-½"))
      materialized(w).map(x => (x._2, x._3)) shouldBe Success((expected, true))
  }
  it should "be exact, with the right value, for every multiple of 𝛑/6 and 𝛑/4 in a turn" in {
    // NOTE a negative root, such as cos(5𝛑/6) = -√¾, is QuadraticSolution(0, √¾, -1), which renders as -√¾.
    for {
      k <- 0 until 24 if k % 2 == 0 || k % 3 == 0
      (f, g) <- Seq("sin" -> ((x: Double) => math.sin(x)), "cos" -> ((x: Double) => math.cos(x)))
    } {
      val x = p.apply(s"$f($k*pi/12)").get.materialize
      withClue(s"$f(${k}𝛑/12) = ${x.render}: ") {
        x.isExact shouldBe true
        x.toDouble shouldBe g(k * math.Pi / 12) +- 1E-15
      }
    }
  }
  it should "square a negative root exactly" in {
    materialized("cos(5*pi/6)") shouldBe Success(("QuadraticSolution", "-√¾", true))
    materialized("cos(5*pi/6)^2") shouldBe Success(("RationalNumber", "¾", true))
  }
  it should "leave the other multiples of 𝛑/12 approximate" in {
    for (w <- Seq("sin(pi/12)", "cos(5*pi/12)"))
      materialized(w).map(_._3) shouldBe Success(false)
  }

  behavior of "a product or quotient of two roots of the same degree (#1068)"

  it should "combine two different square roots" in {
    // DERIVED: √a·√b = √(ab) for a, b ≥ 0: √6; √16 = 4; √36 = 6.
    materialized("sqrt(2) * sqrt(3)") shouldBe Success(("InversePower", "√6", true))
    materialized("sqrt(2) * sqrt(8)") shouldBe Success(("WholeNumber", "4", true))
    materialized("sqrt(2) * sqrt(18)") shouldBe Success(("WholeNumber", "6", true))
    materialized("sqrt(2) * sqrt(3) * sqrt(6)") shouldBe Success(("WholeNumber", "6", true))
    p.apply("sqrt(2) * sqrt(3)").map(_.simplify.materialize.render) shouldBe Success("√6")
  }
  it should "still combine equal square roots and cube roots" in {
    materialized("sqrt(3) * sqrt(3)") shouldBe Success(("WholeNumber", "3", true))
    materialized("∛2 * ∛4") shouldBe Success(("WholeNumber", "2", true))
  }
  it should "divide a root by a root" in {
    materialized("sqrt(5) / sqrt(5)") shouldBe Success(("WholeNumber", "1", true))
    // DERIVED: 𝛗 - 𝛙 = √5, a literal root, over the parsed √5.
    materialized("(𝛗 - 𝛙)/sqrt(5)") shouldBe Success(("WholeNumber", "1", true))
    // DERIVED: √8/√2 = √4 = 2.
    materialized("sqrt(8) / sqrt(2)") shouldBe Success(("WholeNumber", "2", true))
  }
  it should "not combine roots of negative radicands" in {
    // DERIVED: i·i = -1, which √1 would get wrong.
    materialized("sqrt(-1) * sqrt(-1)").map(_._2) shouldBe Success("-1")
  }

  behavior of "powers of 𝛗 and Binet's formula (#1069)"

  /**
    * The value a formula materializes to, as a Double, with whether it is exact.
    */
  private def exactValue(w: String): scala.util.Try[(Double, Boolean)] =
    p.apply(w).map(_.materialize).map(x => (x.toDouble, x.isExact))

  it should "give exact powers of 𝛗" in {
    // DERIVED: 𝛗ⁿ = F(n-1) + F(n)·𝛗, so 𝛗³ = 1 + 2𝛗 = 2 + √5, and 𝛗¹⁰ = 34 + 55𝛗 = (123 + 55√5)/2.
    materialized("𝛗^3") shouldBe Success(("QuadraticSolution", "(2 + √5)", true))
    // DERIVED: 𝛗¹⁰ = (L₁₀ + F₁₀√5)/2 = (123 + 55√5)/2 (OEIS: A000032, A000045); (61.5 + √3781.25) until #1085.
    materialized("𝛗^10") shouldBe Success(("QuadraticSolution", "(123 + 55√5)/2", true))
    // And the plain grammar reads that form back, as it reads every form render writes; √8 is 2√2 (#1085).
    for ((w, x) <- Seq("(123 + 55√5)/2" -> "(123 + 55√5)/2", "(-1 + √5)/2" -> "(-1 + √5)/2", "2*sqrt(2)+1" -> "(1 + 2√2)", "(3 - √5)/2" -> "(3 - √5)/2"))
      withClue(s"$w: ") {
        materialized(w).map(_._2) shouldBe Success(x)
      }
    exactValue("𝛗^10").map(_._1) shouldBe Success((123 + 55 * math.sqrt(5)) / 2)
  }
  it should "give 𝛗² - 𝛙² as √5" in {
    // DERIVED: 𝛗² - 𝛙² = (𝛗 - 𝛙)(𝛗 + 𝛙) = √5 · 1.
    materialized("𝛗^2 - 𝛙^2") shouldBe Success(("InversePower", "√5", true))
  }
  it should "give the Fibonacci numbers exactly by Binet's formula" in {
    // OEIS: A000045, F(1) … F(20).
    val fibonacci = Seq(1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377, 610, 987, 1597, 2584, 4181, 6765)
    for ((f, n) <- fibonacci.zipWithIndex.map((f, i) => (f, i + 1)))
      withClue(s"F($n): ") {
        materialized(s"(𝛗^$n - 𝛙^$n)/sqrt(5)") shouldBe Success(("WholeNumber", f.toString, true))
      }
  }

  behavior of "a fuzzy numeral in the forms render writes (#1072)"

  /**
    * The value and fuzz of the Real that a formula materializes to.
    */
  private def fuzzy(w: String): scala.util.Try[(Rational, Option[Fuzziness[Double]])] =
    p.apply(w).map(_.materialize).collect { case r: Real => (r.value, r.fuzz) }

  it should "read the starred form as a Box of half a unit in the last place" in {
    fuzzy("9.81*") shouldBe Success((Rational(981, 100), Some(AbsoluteFuzz(0.005, Box))))
    fuzzy("3.1416*") shouldBe Success((Rational(31416, 10000), Some(AbsoluteFuzz(5.0E-5, Box))))
    fuzzy("68.*") shouldBe Success((Rational(68), Some(AbsoluteFuzz(0.5, Box))))
    fuzzy("7.*E+01") shouldBe Success((Rational(70), Some(AbsoluteFuzz(5.0, Box))))
  }
  it should "read a stated tolerance, absolute or relative, as a Box: ± states an interval" in {
    fuzzy("9.81±0.005") shouldBe Success((Rational(981, 100), Some(AbsoluteFuzz(0.005, Box))))
    fuzzy("67.65±0.61%") shouldBe Success((Rational(6765, 100), Some(RelativeFuzz(0.0061, Box))))
  }
  it should "read a Box in bracket form, as core does, but only after a decimal point (#1092)" in {
    // DERIVED: [5] after 9.810 is 5 in the last place, a half-width of 0.005; with E+02 the value and the half-width scale by 100.
    fuzzy("9.810[5]") shouldBe Success((Rational(981, 100), Some(AbsoluteFuzz(0.005, Box))))
    fuzzy("9.810[5]E+02") shouldBe Success((Rational(981), Some(AbsoluteFuzz(0.5, Box))))
    materialized("2 * 9.810[5]").map(_._1) shouldBe Success("Real")
    // NOTE 68(1) is a product (#1072); 68[1] has no reading at all, since [ means nothing else here.
    // And Eager.parse, through core, reads a tolerance the same way as the plain grammar (#201).
    Eager.parse("67.65±0.61%").map(_.render) shouldBe Success("67.65±0.61%")
    Eager.parse("9.81±0.005").map(_.render) shouldBe p.apply("9.81±0.005").map(_.materialize.render)
    p.apply("68[1]").isFailure shouldBe true
  }
  it should "render a written box as it was written, where a star cannot state it exactly (#1109)" in {
    // DERIVED: a star states ±5 in the place after its last digit, so ±0.005 is 9.81* and ±0.012 has no star of its own:
    // 9.8* would claim ±0.05.
    for ((w, x) <- Seq("9.810[5]" -> "9.81*", "9.810[12]" -> "9.810[12]", "9.810[25]" -> "9.810[25]", "9.81[1]" -> "9.81[1]",
      "9.81±0.012" -> "9.810[12]", "9.81±0.05" -> "9.8*"))
      withClue(s"$w: ") {
        materialized(w).map(_._2) shouldBe Success(x)
      }
    // NOTE render(width) shows it as written where it fits, and the star, which never understates it, where it does not.
    p.apply("9.810[12]").map(_.materialize.render(9)) shouldBe Success("9.810[12]")
    p.apply("9.810[12]").map(_.materialize.render(8)) shouldBe Success("9.8*")
  }
  it should "read a fuzzy numeral within a formula" in {
    materialized("9.81* + 1").map(_._1) shouldBe Success("Real")
    materialized("(9.81*)").map(_._1) shouldBe Success("Real")
    materialized("2 * 67.65±0.61%").map(_._1) shouldBe Success("Real")
  }
  it should "still read an asterisk followed by an operand as a product" in {
    for ((w, x) <- Seq("2*3" -> "6", "2 * 3" -> "6", "1.5*2" -> "3", "1.5 * 2" -> "3", "1.5*-2" -> "-3", "1.5* 2" -> "3"))
      withClue(s"$w: ") {
        materialized(w).map(_._2) shouldBe Success(x)
      }
  }
  // NOTE the pendulum is Gaussian, but its own rendering, 67.6514577348514±0.61%, reads back as a Box, since ±
  // states an interval: the string round-trips and the value does not, until render stops writing ± for a
  // Gaussian (#1081). Its render(width) forms, 67.65(41) and 67.7(4), read back as Gaussian.
  it should "read back what render and render(width) write" in {
    val values: Seq[Eager] = Seq(Eager("9.810(5)"), Eager("3.1415927(12)"), Eager("9.81*"), Eager("9.810[5]"),
      // NOTE a written box that a star cannot state exactly renders as written (#1109).
      Eager("9.810[12]"), Eager("9.810[25]"), Eager("9.81[1]"),
      Real(Rational(BigInt("676514577348514"), BigInt("10000000000000")), Some(RelativeFuzz(0.0061, Gaussian)))())
    for (v <- values; w <- v.render +: Seq(6, 8, 10, 12, 14, 20).map(v.render(_)) if !w.contains('#'))
      withClue(s"${v.render} as $w: ") {
        p.apply(w).map(_.materialize).map(x => x.render(w.length)) shouldBe Success(w)
      }
  }

  behavior of "a parse error (#1087)"

  /**
    * The message a formula fails with: the formula, then a caret under the fault and what is wrong there.
    */
  private def error(w: String): Option[String] = p.apply(w).failed.toOption.map(_.getMessage)

  private def caret(w: String, column: Int, problem: String): Option[String] = Some(s"$w\n${" " * column}^ $problem")

  it should "name the fault in each row of the issue's table, where it named the last alternative tried" in {
    error("7. * E+01") shouldBe caret("7. * E+01", 2, "expected a digit after the decimal point")
    error("7.") shouldBe caret("7.", 2, "expected a digit after the decimal point")
    error("7.*e+01") shouldBe caret("7.*e+01", 3, "after the mark *, an exponent is written with a capital E")
    error("E+01") shouldBe caret("E+01", 0, "unknown name E")
  }
  it should "give the same diagnosis whatever the spacing" in {
    error("7 * E+01") shouldBe caret("7 * E+01", 4, "unknown name E")
    error("7*E+01") shouldBe caret("7*E+01", 2, "unknown name E")
  }
  it should "put the caret at the fault after a long valid prefix, counting a 𝛑 as one column" in {
    error("1 + 2 * (3 + 4.)") shouldBe caret("1 + 2 * (3 + 4.)", 15, "expected a digit after the decimal point")
    // NOTE 𝛑 is two UTF-16 units and one character, so the caret is in column 6, not 7.
    error("𝛑 + 7.") shouldBe caret("𝛑 + 7.", 6, "expected a digit after the decimal point")
  }
  it should "name a missing parenthesis, an unknown function and the end of the formula" in {
    error("(1 + 2") shouldBe caret("(1 + 2", 6, "the formula ends too soon: expected )")
    error("sin 3") shouldBe caret("sin 3", 4, "expected (")
    error("foo(2)") shouldBe caret("foo(2)", 0, "unknown function foo")
    error("1 +") shouldBe caret("1 +", 3, "the formula ends too soon: expected a number, a constant, a function or a parenthesized expression")
    error("1 + )") shouldBe caret("1 + )", 4, "')' is not expected here")
    error("68[1]") shouldBe caret("68[1]", 2, "an uncertainty in square brackets follows a decimal point, as in 9.810[5]")
  }
  it should "give the same diagnosis through diagnose, for a caller that shows it its own way" in {
    p.diagnose("7.").map(d => (d.problem, d.column)) shouldBe Some(("expected a digit after the decimal point", 2))
    p.diagnose("1 + 2") shouldBe None
  }
  it should "give the LaTeX parser the same front end" in {
    LaTeXParser.diagnose("\\foo{2}").map(_.display) shouldBe Some("\\foo{2}\n^ unknown command \\foo")
    LaTeXParser.diagnose("7.").map(_.problem) shouldBe Some("expected a digit after the decimal point")
  }

  behavior of "imaginary and complex values (#1080)"

  it should "render i and its multiples as the plain grammar reads them, and read them back" in {
    // DERIVED: √-1 = i; √-4 = 2i; 2·i is held in polar form, 2e∧i½𝛑, which is 2i.
    for ((w, x) <- Seq("i" -> "i", "sqrt(-4)" -> "2i", "2i" -> "2i", "-2i" -> "-2i", "1+2i" -> "(1+2i)", "2i+1" -> "(1+2i)", "i/2" -> "½i"))
      withClue(s"$w: ") {
        materialized(w).map(_._2) shouldBe Success(x)
        p.apply(x).map(_.materialize.render) shouldBe Success(x)
      }
  }
  it should "show a value with no decimal form as it renders, where it fits" in {
    p.apply("i").map(_.materialize.render(20)) shouldBe Success("i")
    p.apply("1+2i").map(_.materialize.render(20)) shouldBe Success("(1+2i)")
    p.apply("1+2i").map(_.materialize.render(6)) shouldBe Success("(1+2i)")
    // NOTE without its outer parentheses, where the whole rendering does not fit; it reads back as the same value.
    p.apply("1+2i").map(_.materialize.render(5)) shouldBe Success("1+2i")
    p.apply("1+2i").map(_.materialize.render(4)) shouldBe Success("1+2i")
    p.apply("1+2i").map(_.materialize.render(3)) shouldBe Success("###")
  }

  behavior of "arithmetic into the complex plane (#1089)"

  it should "keep an imaginary value exact under arithmetic, as the issue's table expects" in {
    // DERIVED: i·√3 = √3·i = i√3; 2·√-3 = 2i√3; 1 + i√3 and 1 + √-3 are the same value.
    for ((w, x) <- Seq("i*sqrt(3)" -> "i√3", "sqrt(3)*i" -> "i√3", "2*sqrt(-3)" -> "2i√3", "1+i√3" -> "(1+i√3)", "1+sqrt(-3)" -> "(1+i√3)", "sqrt(-3)" -> "i√3"))
      withClue(s"$w: ") {
        materialized(w) shouldBe Success(("ExactComplex", x, true))
        p.apply(x).map(_.materialize.render) shouldBe Success(x)
      }
  }

  it should "give an exact real where the imaginary parts cancel" in {
    // DERIVED: i·√-3 = i·i√3 = -√3; (1 + i√3)(1 - i√3) = 1 + 3 = 4; (1 + i√3) + (1 - i√3) = 2; (1 + i√3)³ = -8.
    for ((w, x) <- Seq("i*sqrt(-3)" -> "-√3", "(1+i√3)*(1-i√3)" -> "4", "(1+i√3)+(1-i√3)" -> "2", "(1+i√3)^3" -> "-8"))
      withClue(s"$w: ") {
        materialized(w).map(t => (t._2, t._3)) shouldBe Success((x, true))
      }
  }

  it should "negate, invert and raise to a whole power exactly" in {
    // DERIVED: 1/(1 + i) = (1 - i)/2; 2i/(1 + i) = 1 + i; (1 + i)² = 2i; (1 + i)³ = -2 + 2i; (1 + i)^-2 = 1/(2i) = -½i;
    // ½ - i·√¾ is ½ - i√¾, the value of e^(-i𝛑/3).
    for ((w, x) <- Seq("-(1+i√3)" -> "(-1-i√3)", "-i√3" -> "-i√3", "1/(1+i)" -> "(½-½i)", "(2*i)/(1+i)" -> "(1+i)",
      "(1+i)^2" -> "2i", "(1+i)^3" -> "(-2+2i)", "(1+i)^-2" -> "-½i", "1/2-i*sqrt(3/4)" -> "(½-i√¾)"))
      withClue(s"$w: ") {
        materialized(w) shouldBe Success(("ExactComplex", x, true))
        p.apply(x).map(_.materialize.render) shouldBe Success(x)
      }
  }

  it should "add an imaginary root to a real root of another field" in {
    // NOTE each part is in one field, so this is exact; until 1.16.0 it failed with a logic error.
    materialized("i√2+√3") shouldBe Success(("ExactComplex", "(√3+i√2)", true))
  }

  it should "approximate a product or sum of imaginary roots of different fields, not throw (#1100)" in {
    // DERIVED: i√2·i√3 = i²√6 = -√6 = -2.449489742783178…; i√2 + i√3 = i(√2 + √3) = 3.146264369941973…i.
    // NOTE until 1.16.1 each threw "materialize: logic error", since √2 is a root with no complex approximation.
    // -√6 is exact, but no negative square root is held exactly yet (#1114), so it is approximated.
    for ((w, x) <- Seq("i√2*i√3" -> "-2.449489742783178≈", "sqrt(-2)*sqrt(-3)" -> "-2.449489742783178≈", "i√2+i√3" -> "3.146264369941973≈i"))
      withClue(s"$w: ") {
        materialized(w) shouldBe Success(("FuzzyComplex", x, false))
      }
  }

  behavior of "a stated fuzz, held exactly (#1088)"

  it should "hold the fuzz as it was written" in {
    // DERIVED: 0.005 = 1/200; 0.61% = 61/10000; 1.234% = 617/50000; (5) in the last of three places is 5/1000 = 1/200.
    for ((w, x) <- Seq("9.81±0.005" -> Rational(1, 200), "67.65±0.61%" -> Rational(61, 10000), "67.65±1.234%" -> Rational(617, 50000),
      "9.810(5)" -> Rational(1, 200), "9.81*" -> Rational(1, 200)))
      withClue(s"$w: ") {
        p.apply(w).map(_.materialize).collect { case r: Real => r.fuzz.flatMap(_.stated) } shouldBe Success(Some(x))
      }
  }

  it should "render a stated percentage as it was written, and read it back" in {
    // NOTE until 1.16.0 these were 67.65±1.2% and 2.0±0.012%, which read back as narrower intervals.
    for ((w, x) <- Seq("67.65±1.234%" -> "67.65±1.234%", "2±0.0123%" -> "2.0±0.0123%"))
      withClue(s"$w: ") {
        materialized(w).map(_._2) shouldBe Success(x)
        fuzzy(x) shouldBe fuzzy(w)
      }
  }

  it should "not understate a stated percentage to fit a width" in {
    // NOTE until 1.16.0 this was 67.65±1.2%, which fitted by understating the tolerance; 7.*E+01 claims ±5.
    p.apply("67.65±1.234%").map(_.materialize.render(10)) shouldBe Success("7.*E+01")
  }
}
