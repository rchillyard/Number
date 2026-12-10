/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.{Angle, Eager}
import com.phasmidsoftware.number.algebra.grammar.MathAlgebra
import com.phasmidsoftware.number.core.inner.Rational

/**
  * The constructors with which the infix grammar builds an `Expression` (#774).
  */
object ExpressionAlgebra extends MathAlgebra[Expression] {

  /**
    * A plain numeral, which becomes one of the named constants (Zero, One, Two...) where it is one.
    */
  def number(x: Eager): Expression = Expression(x)

  def literal(x: Eager): Expression = Literal(x)

  def invalid(message: String): Expression = Noop(message)

  val pi: Expression = Pi

  val e: Expression = E

  override val phi: Expression = Root.phi

  override val psi: Expression = Root.psi

  // NOTE this was `Literal(Eager(Constants.gamma))`, the core constant, which is Double-backed
  // under #682 and so knows gamma to sixteen places where Real's gamma knows it to fifty. Every
  // other constant here is already the symbolic one -- Pi, E, Root.phi, Root.psi -- and
  // `EulerMascheroni` is gamma's, wrapping Real's gamma. That the one production caller of the
  // two gamma constants had reached for the less precise one, untested, is what #689's item 2
  // was about: nothing said which to reach for (#689).
  val gamma: Expression = EulerMascheroni

  val half: Expression = Half

  val infinity: Expression = Infinity

  val i: Expression = I

  def sum(a: Expression, b: Expression): Expression = BiFunction(a, b, Sum)

  def product(a: Expression, b: Expression): Expression = BiFunction(a, b, Product)

  def power(a: Expression, b: Expression): Expression = BiFunction(a, b, Power)

  def negate(x: Expression): Expression = UniFunction(x, Negate)

  def reciprocal(x: Expression): Expression = UniFunction(x, Reciprocal)

  def squareRoot(x: Expression): Expression = BiFunction(x, Literal(Rational.half), Power)

  def sine(x: Expression): Expression = UniFunction(trigTransform(x), Sine)

  def cosine(x: Expression): Expression = UniFunction(trigTransform(x), Cosine)

  def ln(x: Expression): Expression = UniFunction(x, Ln)

  def exp(x: Expression): Expression = UniFunction(x, Exp)

  def sinh(x: Expression): Expression = UniFunction(x, Sinh)

  def cosh(x: Expression): Expression = UniFunction(x, Cosh)

  /**
    * A trig function's argument of Zero is the angle zero.
    */
  private def trigTransform(x: Expression): Expression = x match {
    case Zero => Literal(Angle.zero)
    case y => y
  }
}
