/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * The renderers to each surface syntax, and the round-trip law for each (#781).
  *
  * The law is checked against `PrefixAlgebra`, so it tests renderer and grammar together with no
  * `Expression` involved: parsing a program's rendering builds the program's structure.
  */
class RenderingSpec extends AnyFlatSpec with should.Matchers {

  object PlainPrefix extends PlainGrammar[String](using PrefixAlgebra)

  object LaTeXPrefix extends LaTeXGrammar[String](using PrefixAlgebra)

  private def plain(p: Program): String = p(using PlainRendering).text

  private def latex(p: Program): String = p(using LaTeXRendering).text

  behavior of "PlainRendering"

  it should "write the golden ratio" in {
    plain(Programs.golden) shouldBe "(1 + √(5)) * ½"
  }

  it should "parenthesize only where the grammar needs it" in {
    val all = Programs.all.toMap
    plain(all("right sum")) shouldBe "1 + (2 + 3)"
    plain(all("left sum")) shouldBe "1 + 2 + 3"
    plain(all("difference")) shouldBe "1 - 2"
    plain(all("right difference")) shouldBe "1 - (2 + 3)"
    plain(all("quotient")) shouldBe "1 / 2"
    plain(all("quotient of a product")) shouldBe "1 / (2 * 3)"
    plain(all("reciprocal")) shouldBe "rec(2)"
    plain(all("negated power")) shouldBe "-2^2"
    plain(all("power of a negation")) shouldBe "(-2)^2"
    plain(all("right power")) shouldBe "2^3^2"
    plain(all("left power")) shouldBe "(2^3)^2"
    plain(all("negative exponent")) shouldBe "2^-1"
    plain(all("sum exponent")) shouldBe "2^(1 + 2)"
  }

  behavior of "LaTeXRendering"

  it should "write the golden ratio" in {
    latex(Programs.golden) shouldBe """(1 + \sqrt{5}) \cdot ½"""
  }

  it should "write a quotient as a fraction, and a power with a braced exponent" in {
    val all = Programs.all.toMap
    latex(all("quotient")) shouldBe """\frac{1}{2}"""
    latex(all("reciprocal")) shouldBe """\rec{2}"""
    latex(all("negated power")) shouldBe "-2^{2}"
    latex(all("power of a negation")) shouldBe "(-2)^{2}"
    latex(all("left power")) shouldBe "(2^{3})^{2}"
    latex(all("Euler")) shouldBe """\mathrm{e}^{i \cdot \pi} + 1"""
  }

  behavior of "the round-trip law"

  it should "hold for plain text: parsing a rendering builds the program" in {
    for ((name, p) <- Programs.all) withClue(s"$name, rendered as ${plain(p)}: ") {
      PlainPrefix.parse(plain(p)) match {
        case PlainPrefix.Success(x, _) => x shouldBe p(using PrefixAlgebra)
        case f => fail(f.toString)
      }
    }
  }

  it should "hold for LaTeX: parsing a rendering builds the program" in {
    for ((name, p) <- Programs.all) withClue(s"$name, rendered as ${latex(p)}: ") {
      LaTeXPrefix.parse(latex(p)) match {
        case LaTeXPrefix.Success(x, _) => x shouldBe p(using PrefixAlgebra)
        case f => fail(f.toString)
      }
    }
  }
}
