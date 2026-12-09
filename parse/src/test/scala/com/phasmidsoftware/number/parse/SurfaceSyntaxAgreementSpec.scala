/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.parse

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
}
