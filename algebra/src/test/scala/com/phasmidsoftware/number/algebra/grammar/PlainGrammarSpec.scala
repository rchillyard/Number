/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Tests of the plain-text grammar alone, with no `Expression` involved (#777).
  *
  * `PrefixAlgebra` writes each parse as a fully parenthesised prefix expression, so what a test
  * sees is the structure the grammar found. Each expected value is derived by hand from the
  * grammar's precedence rules.
  */
class PlainGrammarSpec extends AnyFlatSpec with should.Matchers {

  object PrefixGrammar extends PlainGrammar[String](using PrefixAlgebra)

  private def parse(w: String): Option[String] = PrefixGrammar.parse(w) match {
    case PrefixGrammar.Success(x, _) => Some(x)
    case _ => None
  }

  behavior of "PlainGrammar"

  it should "parse a numeral" in {
    parse("1") shouldBe Some("1")
    parse("42") shouldBe Some("42")
  }

  it should "read an asterisk as a mark only where it ends a numeral (#1072)" in {
    parse("9.81*") shouldBe Some("9.81*")
    parse("68.*") shouldBe Some("68.*")
    parse("7.*E+01") shouldBe Some("7.*E+01")
    parse("9.81* + 1") shouldBe Some("(+ 9.81* 1)")
    parse("(9.81*)") shouldBe Some("9.81*")
    parse("2*3") shouldBe Some("(* 2 3)")
    parse("1.5*2") shouldBe Some("(* 1.5 2)")
    parse("1.5 * 2") shouldBe Some("(* 1.5 2)")
    parse("1.5* 2") shouldBe Some("(* 1.5 2)")
    parse("1.5*-2") shouldBe Some("(* 1.5 (- 2))")
  }

  it should "read an exact repeating decimal (#1079)" in {
    parse("3.<142857>") shouldBe Some("22/7")
    parse("0.41<6>") shouldBe Some("5/12")
    parse("0.<3>") shouldBe Some("⅓")
    parse("1 + 0.<3>") shouldBe Some("(+ 1 ⅓)")
  }

  it should "read a stated tolerance after a numeral (#1072)" in {
    // DERIVED: ± states an interval, a Box; ±0.005 is half a unit in the second place, which is what 9.81* claims.
    parse("9.81±0.005") shouldBe Some("9.81*")
    parse("2 * 9.81±0.005") shouldBe Some("(* 2 9.81*)")
    parse("9.81*±0.005") shouldBe None
  }

  it should "parse sums and differences, left to right" in {
    parse("1 + 2") shouldBe Some("(+ 1 2)")
    parse("1 - 2") shouldBe Some("(+ 1 (- 2))")
    parse("1 + 2 - 3") shouldBe Some("(+ (+ 1 2) (- 3))")
    parse("1 − 2") shouldBe Some("(+ 1 (- 2))")
  }

  it should "parse products and quotients, left to right" in {
    parse("6 * 7") shouldBe Some("(* 6 7)")
    parse("6 × 7") shouldBe Some("(* 6 7)")
    parse("42 / 6") shouldBe Some("(* 42 (/ 6))")
    parse("42 ÷ 6") shouldBe Some("(* 42 (/ 6))")
    parse("2 * 3 / 4") shouldBe Some("(* (* 2 3) (/ 4))")
  }

  it should "bind a product tighter than a sum, and parentheses tighter than either" in {
    parse("1 + 2 * 3") shouldBe Some("(+ 1 (* 2 3))")
    parse("6 * (3 + 4)") shouldBe Some("(* 6 (+ 3 4))")
  }

  it should "parse powers, right to left" in {
    parse("2^3") shouldBe Some("(^ 2 3)")
    parse("2∧3") shouldBe Some("(^ 2 3)")
    parse("2^3^2") shouldBe Some("(^ 2 (^ 3 2))")
    parse("2 * 3^2") shouldBe Some("(* 2 (^ 3 2))")
  }

  it should "bind a leading minus looser than a power (unlike #776)" in {
    parse("-2") shouldBe Some("(- 2)")
    parse("-2^2") shouldBe Some("(- (^ 2 2))")
    parse("2^-1") shouldBe Some("(^ 2 (- 1))")
    parse("1 - -2") shouldBe Some("(+ 1 (- (- 2)))")
  }

  it should "parse pi and e in each of Lexicon's spellings" in {
    parse("pi") shouldBe Some("pi")
    parse("PI") shouldBe Some("pi")
    parse("π") shouldBe Some("pi")
    parse("𝛑") shouldBe Some("pi")
    parse("e") shouldBe Some("e")
    parse("𝜀") shouldBe Some("e")
    parse("2 * pi") shouldBe Some("(* 2 pi)")
  }

  it should "read a decimal and an exponent as one numeral" in {
    parse("1.5").isDefined shouldBe true
    parse("1.0e3").isDefined shouldBe true
    parse("1.0e3 * 2").map(_.startsWith("(* ")) shouldBe Some(true)
  }

  it should "not read a numeral with whitespace inside it" in {
    parse(" 1.5 ") shouldBe parse("1.5")
    parse("1 . 5") shouldBe None
    parse("1.0 e3") shouldBe None
    parse("1.0e3") shouldBe parse("1.0E+3")
    parse("1.0e-3") should not be parse("1.0e3")
  }

  it should "fail, not throw, on a numeral core cannot read" in {
    // NOTE core's NumberParser wants a decimal point before the exponent of an exact number.
    parse("1e3") shouldBe None
  }

  it should "reject what is not an expression" in {
    parse("1 +") shouldBe None
    parse("(1 + 2") shouldBe None
    parse("2 pi") shouldBe None
    parse("") shouldBe None
  }
}
