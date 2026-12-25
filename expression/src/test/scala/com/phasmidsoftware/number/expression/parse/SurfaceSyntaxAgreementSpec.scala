/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.eager.WholeNumber
import com.phasmidsoftware.number.algebra.grammar.{LaTeXRendering, MathAlgebra, PlainRendering, Program}
import com.phasmidsoftware.number.expression.expr.Expression
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * The infix grammar has two surface syntaxes, plain text and LaTeX, and both build through
  * `ExpressionAlgebra`, so an expression written either way should build the same `Expression`
  * (#777).
  */
class SurfaceSyntaxAgreementSpec extends AnyFlatSpec with should.Matchers {

  private val plain = PlainParser

  private def latex(w: String): Option[Expression] = LaTeXParser.parse(w) match {
    case LaTeXParser.Success(x, _) => Some(x)
    case _ => None
  }

  private val pairs: Seq[(String, String)] = Seq(
    "1 + 2" -> "1 + 2",
    "1 - 2" -> "1 - 2",
    "1 + 2 * 3" -> "1 + 2 * 3",
    "2 * 3 / 4" -> "2 * 3 / 4",
    "(1 + 2) * 3" -> "(1 + 2) * 3",
    "pi / 2" -> """\frac{\pi}{2}""",
    "2 * pi" -> """2\pi""",
    "2^3" -> "2^3",
    "2^(1 + 2)" -> "2^{1 + 2}",
    "e^2" -> """\mathrm{e}^2""",
    "π * e" -> """\pi \cdot \mathrm{e}""",
  )

  behavior of "the plain-text and LaTeX parsers"

  it should "build the same Expression for the same expression" in {
    for ((p, l) <- pairs) withClue(s"$p and $l: ") {
      plain(p).toOption shouldBe latex(l)
    }
  }

  it should "agree on a leading minus before a power (#776)" in {
    // NOTE this was pendingUntilFixed: LaTeX made -2^2 (-2)^2, where plain text makes it -(2^2).
    plain("-2^2").toOption shouldBe latex("-2^2")
    plain("-2^2").toOption.isDefined shouldBe true
  }

  it should "both fail, neither throw, on a numeral core cannot read (#779)" in {
    plain("1e3").isFailure shouldBe true
    latex("1e3") shouldBe None
  }

  // NOTE the round-trip law is checked for every constructor in algebra's RenderingSpec, against
  // PrefixAlgebra. The grammars are generic, so the same string makes the same constructor calls
  // whatever the algebra, and the law for Expression follows. These check it for Expression
  // directly, on the programs where the two syntaxes differ most (#781).
  private def w(k: Int) = WholeNumber(k)

  private val programs: Seq[(String, Program)] = Seq(
    "golden" -> Program([E] => (a: MathAlgebra[E]) => a.product(a.sum(a.number(w(1)), a.squareRoot(a.number(w(5)))), a.half)),
    "Euler" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.power(a.e, a.product(a.i, a.pi)), a.number(w(1)))),
    "negated power" -> Program([E] => (a: MathAlgebra[E]) => a.negate(a.power(a.number(w(2)), a.number(w(2))))),
    "quotient of a product" -> Program([E] => (a: MathAlgebra[E]) => a.product(a.number(w(1)), a.reciprocal(a.product(a.number(w(2)), a.number(w(3)))))),
    "reciprocal" -> Program([E] => (a: MathAlgebra[E]) => a.reciprocal(a.number(w(2)))),
    "functions" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.sine(a.product(a.pi, a.half)), a.cosine(a.number(w(0))))),
    "constants" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.sum(a.sum(a.phi, a.psi), a.gamma), a.product(a.infinity, a.i))),
  )

  it should "each parse its own rendering of a program back to the program's Expression (#781)" in {
    for ((name, p) <- programs) {
      val expected = p[Expression]
      val asPlain = p(using PlainRendering).text
      val asLaTeX = p(using LaTeXRendering).text
      withClue(s"$name, as $asPlain: ")(plain(asPlain).toOption shouldBe Some(expected))
      withClue(s"$name, as $asLaTeX: ")(latex(asLaTeX) shouldBe Some(expected))
    }
  }
}
