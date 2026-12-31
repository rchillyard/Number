/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.core.CellReference
import com.phasmidsoftware.number.algebra.eager.Eager
import com.phasmidsoftware.number.algebra.util.LatexRenderer.{latexCdot, latexE, latexGamma, latexInfinity, latexPhi, latexPi, latexPsi, latexReference}
import com.phasmidsoftware.number.core.inner.Notation.{sCosh, sCosine, sExp, sGamma, sHalf, sI, sInfinity, sLn, sPhi, sPsi, sReciprocal, sSine, sSinh, sSquareRoot}

/**
  * An expression written as text, with what its parent needs in order to place it (#781).
  *
  * A `String` alone cannot say how tightly it binds, so a parent could not tell whether to
  * parenthesize it. Nor could it say that it is a negation or a reciprocal, which a sum or a
  * product writes as a difference or a quotient, the forms the grammars read back to the same
  * structure.
  *
  * @param text       the text.
  * @param precedence how tightly the text binds, from `Rendering.sumPrecedence`, the loosest, to
  *                   `Rendering.atomicPrecedence`.
  * @param negated    for a negation, what it negates.
  * @param inverted   for a reciprocal, what it inverts.
  */
case class Rendering(text: String, precedence: Int, negated: Option[Rendering] = None, inverted: Option[Rendering] = None)

object Rendering {
  // NOTE loosest first, as both grammars have them: a leading minus binds looser than a power (#776).
  val sumPrecedence: Int = 1
  val productPrecedence: Int = 2
  val negationPrecedence: Int = 3
  val powerPrecedence: Int = 4
  val atomicPrecedence: Int = 5

  /**
    * Text that binds as tightly as anything: a numeral, a constant, a function or a parenthesized expression.
    */
  def atom(text: String): Rendering = Rendering(text, atomicPrecedence)
}

/**
  * The `MathAlgebra` of a surface syntax: what each constructor writes, with each operand
  * parenthesized only where the grammar needs it (#781).
  *
  * Each instance is the inverse of its grammar: parsing a rendering builds what was rendered.
  * There is one for each surface syntax, `PlainRendering` and `LaTeXRendering`, so neither is
  * a `given`.
  *
  * A number is written as `Eager.render` writes it, which is a numeral the grammars read back
  * as the same value for a whole number.
  */
abstract class RenderingAlgebra extends MathAlgebra[Rendering] {

  import Rendering.*

  /** The infix operator for a product. */
  protected def times: String

  /** The quotient a / b. */
  protected def quotient(a: Rendering, b: Rendering): Rendering

  /** a raised to the power b. */
  protected def raise(a: Rendering, b: Rendering): Rendering

  /** A function applied to its argument. */
  protected def function(name: String, x: Rendering): String

  /** The square root of x. */
  protected def root(x: Rendering): String

  /**
    * The text of x, parenthesized unless it binds at least as tightly as `minimum`.
    */
  protected def operand(x: Rendering, minimum: Int): String =
    if (x.precedence >= minimum) x.text else s"(${x.text})"

  def number(x: Eager): Rendering = atom(x.render)

  def literal(x: Eager): Rendering = atom(x.render)

  def invalid(message: String): Rendering = atom(message)

  // NOTE the left operand of a sum or a product may be another of the same, since both are left
  // to right; the right operand must bind more tightly.
  def sum(a: Rendering, b: Rendering): Rendering = b.negated match {
    case Some(y) => Rendering(s"${operand(a, sumPrecedence)} - ${operand(y, productPrecedence)}", sumPrecedence)
    case None => Rendering(s"${operand(a, sumPrecedence)} + ${operand(b, productPrecedence)}", sumPrecedence)
  }

  def product(a: Rendering, b: Rendering): Rendering = b.inverted match {
    case Some(y) => quotient(a, y)
    case None => Rendering(s"${operand(a, productPrecedence)} $times ${operand(b, negationPrecedence)}", productPrecedence)
  }

  def power(a: Rendering, b: Rendering): Rendering = raise(a, b)

  def negate(x: Rendering): Rendering =
    Rendering("-" + operand(x, negationPrecedence), negationPrecedence, negated = Some(x))

  def reciprocal(x: Rendering): Rendering =
    atom(function(sReciprocal, x)).copy(inverted = Some(x))

  def squareRoot(x: Rendering): Rendering = atom(root(x))

  def sine(x: Rendering): Rendering = atom(function(sSine, x))

  def cosine(x: Rendering): Rendering = atom(function(sCosine, x))

  def ln(x: Rendering): Rendering = atom(function(sLn, x))

  def exp(x: Rendering): Rendering = atom(function(sExp, x))

  def sinh(x: Rendering): Rendering = atom(function(sSinh, x))

  def cosh(x: Rendering): Rendering = atom(function(sCosh, x))
}

/**
  * Writes plain text, as `PlainGrammar` reads it: "(1 + √(5)) * ½" (#781).
  */
object PlainRendering extends RenderingAlgebra {

  import Rendering.*

  protected def times: String = "*"

  protected def quotient(a: Rendering, b: Rendering): Rendering =
    Rendering(s"${operand(a, productPrecedence)} / ${operand(b, negationPrecedence)}", productPrecedence)

  // NOTE the base must be atomic; the exponent may be a negation or another power, since a power
  // is right to left.
  protected def raise(a: Rendering, b: Rendering): Rendering =
    Rendering(s"${operand(a, atomicPrecedence)}^${operand(b, negationPrecedence)}", powerPrecedence)

  protected def function(name: String, x: Rendering): String = s"$name(${x.text})"

  protected def root(x: Rendering): String = s"$sSquareRoot(${x.text})"

  val pi: Rendering = atom("pi")
  val e: Rendering = atom("e")
  override val phi: Rendering = atom(sPhi)
  override val psi: Rendering = atom(sPsi)
  val gamma: Rendering = atom(sGamma)
  val half: Rendering = atom(sHalf)
  val infinity: Rendering = atom(sInfinity)
  val i: Rendering = atom(sI)

  /** A cell reference as it is written: "A2" or "Sheet2!A2" (#1037). */
  override def reference(r: CellReference): Rendering = atom(r.render)

  override def sequence(name: String): Rendering = atom(name)

  override def convergents(x: Rendering): Rendering = atom(s"convergents(${x.text})")

  override def sequenceFunction(f: String, s: Rendering, n: Rendering): Rendering = atom(s"$f(${s.text}, ${n.text})")

  override def taylor(f: String, a: Rendering, x: Rendering): Rendering = atom(s"taylor($f, ${a.text}, ${x.text})")

  override def series(s: Rendering): Rendering = atom(s"series(${s.text})")
}

/**
  * Writes LaTeX, as `LaTeXGrammar` reads it: "(1 + \sqrt{5}) \cdot ½" (#781).
  *
  * NOTE a reciprocal on its own is `\rec{x}`, since `\frac{1}{x}` reads back as a product of one
  * and a reciprocal; a quotient is `\frac{a}{b}`. One half is ½ for the same reason.
  */
object LaTeXRendering extends RenderingAlgebra {

  import Rendering.*

  protected def times: String = latexCdot

  protected def quotient(a: Rendering, b: Rendering): Rendering = atom(s"\\frac{${a.text}}{${b.text}}")

  // NOTE the base must be atomic; the exponent is braced, so it may be anything.
  protected def raise(a: Rendering, b: Rendering): Rendering =
    Rendering(s"${operand(a, atomicPrecedence)}^{${b.text}}", powerPrecedence)

  protected def function(name: String, x: Rendering): String = s"\\$name{${x.text}}"

  protected def root(x: Rendering): String = s"\\sqrt{${x.text}}"

  val pi: Rendering = atom(latexPi)
  val e: Rendering = atom(latexE)
  override val phi: Rendering = atom(latexPhi)
  override val psi: Rendering = atom(latexPsi)
  val gamma: Rendering = atom(latexGamma)
  val half: Rendering = atom(sHalf)
  val infinity: Rendering = atom(latexInfinity)
  val i: Rendering = atom(sI)

  /** A cell reference in upright type: "\mathrm{A2}" or "\mathrm{Sheet2!A2}" (#1037). */
  override def reference(r: CellReference): Rendering = atom(latexReference(r.render))
}
