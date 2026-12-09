/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.eager.Eager
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Tests of the grammar alone, with no `Expression` involved (#774).
  *
  * The instance writes each parse as a fully parenthesised prefix expression, so what a test
  * sees is the structure the grammar found and nothing else: no constant is recognized and no
  * trig argument rewritten, since those are decisions of the `Expression` instance.
  * Each expected value is derived by hand from the grammar's precedence rules.
  */
class LaTeXGrammarSpec extends AnyFlatSpec with should.Matchers {

  object PrefixAlgebra extends MathAlgebra[String] {
    def number(x: Eager): String = x.render
    def literal(x: Eager): String = s"[${x.render}]"
    def invalid(message: String): String = s"!$message"
    val pi: String = "pi"
    val e: String = "e"
    val phi: String = "phi"
    val psi: String = "psi"
    val gamma: String = "gamma"
    val half: String = "half"
    val infinity: String = "infinity"
    val i: String = "i"
    def sum(a: String, b: String): String = s"(+ $a $b)"
    def product(a: String, b: String): String = s"(* $a $b)"
    def power(a: String, b: String): String = s"(^ $a $b)"
    def negate(x: String): String = s"(- $x)"
    def reciprocal(x: String): String = s"(/ $x)"
    def squareRoot(x: String): String = s"(sqrt $x)"
    def sine(x: String): String = s"(sin $x)"
    def cosine(x: String): String = s"(cos $x)"
    def ln(x: String): String = s"(ln $x)"
    def exp(x: String): String = s"(exp $x)"
    def sinh(x: String): String = s"(sinh $x)"
    def cosh(x: String): String = s"(cosh $x)"
  }

  object PrefixGrammar extends LaTeXGrammar[String](PrefixAlgebra)

  private def parse(w: String): Option[String] = PrefixGrammar.parse(w) match {
    case PrefixGrammar.Success(x, _) => Some(x)
    case _ => None
  }

  behavior of "LaTeXGrammar"

  it should "parse sums and differences, left to right" in {
    parse("1 + 2") shouldBe Some("(+ 1 2)")
    parse("1 - 2") shouldBe Some("(+ 1 (- 2))")
    parse("1 + 2 - 3") shouldBe Some("(+ (+ 1 2) (- 3))")
  }

  it should "parse products and quotients, left to right" in {
    parse("2 * 3") shouldBe Some("(* 2 3)")
    parse("""2 \cdot 3""") shouldBe Some("(* 2 3)")
    parse("2 * 3 / 4") shouldBe Some("(* (* 2 3) (/ 4))")
    parse("""\frac{1}{2}""") shouldBe Some("(* 1 (/ 2))")
  }

  it should "bind a product tighter than a sum" in {
    parse("1 + 2 * 3") shouldBe Some("(+ 1 (* 2 3))")
    parse("(1 + 2) * 3") shouldBe Some("(* (+ 1 2) 3)")
  }

  it should "parse implicit multiplication" in {
    parse("""2\pi""") shouldBe Some("(* 2 pi)")
    parse("""2\pi^2""") shouldBe Some("(* 2 (^ pi 2))")
  }

  it should "parse powers and roots" in {
    parse("2^3") shouldBe Some("(^ 2 3)")
    parse("2^{1 + 2}") shouldBe Some("(^ 2 (+ 1 2))")
    parse("""\sqrt{2}""") shouldBe Some("(sqrt 2)")
    parse("√2") shouldBe Some("(sqrt 2)")
  }

  it should "parse each function, sinh before sin" in {
    parse("""\sin{1}""") shouldBe Some("(sin 1)")
    parse("""\sinh{1}""") shouldBe Some("(sinh 1)")
    parse("""\cos{1}""") shouldBe Some("(cos 1)")
    parse("""\cosh{1}""") shouldBe Some("(cosh 1)")
    parse("""\ln{1}""") shouldBe Some("(ln 1)")
    parse("""\exp{1}""") shouldBe Some("(exp 1)")
    parse("""\rec{2}""") shouldBe Some("(/ 2)")
    parse("""\neg{2}""") shouldBe Some("(- 2)")
  }

  it should "write the tangent as the sine times the reciprocal of the cosine" in {
    parse("""\tan{\pi}""") shouldBe Some("(* (sin pi) (/ (cos pi)))")
  }

  it should "leave a trig argument of zero to the instance" in {
    parse("""\sin{0}""") shouldBe Some("(sin 0)")
  }

  it should "parse each constant" in {
    parse("""\pi""") shouldBe Some("pi")
    parse("π") shouldBe Some("pi")
    parse("""\mathrm{e}""") shouldBe Some("e")
    parse("""\varphi""") shouldBe Some("phi")
    parse("""\psi""") shouldBe Some("psi")
    parse("""\gamma""") shouldBe Some("gamma")
    parse("½") shouldBe Some("half")
    parse("""\infty""") shouldBe Some("infinity")
    parse("i") shouldBe Some("i")
  }

  it should "pass a numeral with a unit suffix to literal" in {
    parse("50%").map(_.startsWith("[")) shouldBe Some(true)
    parse("30°").map(_.startsWith("[")) shouldBe Some(true)
  }

  it should "read an exponent in each of its spellings" in {
    parse("1.5e3").isDefined shouldBe true
    parse("1.5E3") shouldBe parse("1.5e3")
    parse("1.5e+3") shouldBe parse("1.5e3")
    parse("1.5e-3").isDefined shouldBe true
    parse("1.5e-3") should not be parse("1.5e3")
  }

  it should "reject what is not LaTeX" in {
    parse("""\foo{1}""") shouldBe None
    parse("1 +") shouldBe None
  }
}
