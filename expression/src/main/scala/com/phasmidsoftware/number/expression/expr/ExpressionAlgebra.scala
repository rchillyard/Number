/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.{Angle, Eager}
import com.phasmidsoftware.number.algebra.grammar.MathAlgebra
import com.phasmidsoftware.number.algebra.core.{CellReference, Q, RestrictedContext}
import com.phasmidsoftware.number.core.inner.{ContinuedFraction, PureNumber, Rational}
import com.phasmidsoftware.number.expression.algebraic.QuadraticEquation
import scala.util.Try

/**
  * The constructors with which the infix grammar builds an `Expression` (#774).
  *
  * A cell reference, such as "A2", is built as an `External` that looks its value up with
  * `resolve` (#1037). The companion object is the instance whose `resolve` finds nothing, which is
  * the `given` for `Expression`; a spreadsheet makes its own instance with its own `resolve`.
  *
  * @param resolve how to look up the value of a cell reference.
  */
class ExpressionAlgebra(resolve: CellReference.Resolver) extends MathAlgebra[Expression] {

  import ExpressionAlgebra.*

  /**
    * A cell reference, which looks its value up with this algebra's `resolve` (#1037).
    */
  override def reference(r: CellReference): Expression = External(r)(resolve)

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

  /**
    * A sum. A rational plus a square root, such as 1 + √5, is built as the quadratic root it
    * denotes, here the positive root of x² - 2x - 4, so that (1 + √5) · ½ comes out as exactly
    * `Root.phi` rather than as a tree that materializes to a fuzzy Real (#789).
    *
    * NOTE the folding is done here, where a program builds its expression, and only where a sum
    * starts it: a bare -√5 or 2√5 stays a tree. Folding in simplification, or folding every
    * square root, hides structure the simplification rules need (#789).
    */
  def sum(a: Expression, b: Expression): Expression = (a, b) match {
    case (SurdOf(x), ExactRational(r)) =>
      (x + r).expression
    case (ExactRational(r), SurdOf(x)) =>
      (x + r).expression
    case _ =>
      BiFunction(a, b, Sum)
  }

  /**
    * A product. A quadratic root that a sum has built, times a rational or times another such
    * root with the same surd, is built as a root or a rational (#789).
    */
  def product(a: Expression, b: Expression): Expression = (a, b) match {
    case (FoldedSurd(x), ExactRational(k)) =>
      (x * k).expression
    case (ExactRational(k), FoldedSurd(x)) =>
      (x * k).expression
    case (FoldedSurd(x), FoldedSurd(y)) if x.d == y.d =>
      (x * y).expression
    case _ =>
      BiFunction(a, b, Product)
  }

  def power(a: Expression, b: Expression): Expression = BiFunction(a, b, Power)

  /**
    * A negation. The negation of a quadratic root that a sum has built is a root (#789).
    */
  def negate(x: Expression): Expression = x match {
    case FoldedSurd(y) =>
      (y * Rational.negOne).expression
    case _ =>
      UniFunction(x, Negate)
  }

  def reciprocal(x: Expression): Expression = UniFunction(x, Reciprocal)

  def squareRoot(x: Expression): Expression = BiFunction(x, Literal(Rational.half), Power)

  def sine(x: Expression): Expression = UniFunction(trigTransform(x), Sine)

  def cosine(x: Expression): Expression = UniFunction(trigTransform(x), Cosine)

  def ln(x: Expression): Expression = UniFunction(x, Ln)

  def exp(x: Expression): Expression = UniFunction(x, Exp)

  def sinh(x: Expression): Expression = UniFunction(x, Sinh)

  def cosh(x: Expression): Expression = UniFunction(x, Cosh)

  /**
    * A named sequence: "primes" or "fibonacci" (#1101).
    */
  override def sequence(name: String): Expression =
    Sequence.named(name).fold(invalid(s"unknown sequence $name"))(SequenceExpression(_))

  /**
    * The convergents of x (#1101), where x is an exact rational, whose continued fraction is finite, one of the
    * values whose continued fraction Number knows (𝛗, e, 𝛑, √2, √3 and √19), or any other quadratic irrational,
    * such as √7 or (1 + √13)/2, whose continued fraction is periodic (#1108).
    *
    * Where x refers to a cell, the convergents are found from the cell's value when they are asked for (#1108).
    */
  override def convergents(x: Expression): Expression = {
    val formula = s"convergents(${x.render})"
    lazy val known: Option[Sequence] = knownFractions.collectFirst {
      case (y, cf) if y == x || Try(y.materialize == x.materialize).getOrElse(false) => Sequence.convergents(formula, cf)
    }
    lazy val quadratic: Option[Sequence] = Try(x.materialize).toOption.flatMap(Sequence.convergentsOf(formula, _))
    if x.references.nonEmpty then ConvergentsOf(x)
    else ExactRational.unapply(x).map(Sequence.convergents(formula, _)).orElse(known).orElse(quadratic)
      .fold(Noop(s"no continued fraction is known for ${x.render}"))(SequenceExpression(_))
  }

  /**
    * A function of a sequence and a whole number: "term", "sum", "bound" or "take" (#1101).
    *
    * NOTE an argument that refers to a cell is looked up when the function is evaluated. One that does not is
    * checked here, so that "term(2, 3)" or "term(primes, 0)" fails at once, saying why.
    */
  override def sequenceFunction(f: String, s: Expression, n: Expression): Expression = {
    lazy val index: Option[Int] = ExactRational.unapply(n).flatMap(_.maybeInt)
    lazy val positive: Boolean = Try(n.materialize).toOption.exists(x => x.signum > 0)
    if !SequenceFunction.names.contains(f) then Noop(s"unknown function of a sequence: $f")
    else if f == SequenceFunction.limit then
      if s.references.isEmpty && Summation.of(s).isEmpty then Noop(s"limit: ${s.render} is not a series")
      else if n.references.isEmpty && !positive then Noop(s"limit: ${n.render} is not a positive tolerance")
      else SequenceFunction(f, s, n)
    else if s.references.isEmpty && Sequence.of(s).isEmpty && Summation.of(s).isEmpty then Noop(s"$f: ${s.render} is not a sequence")
    else if n.references.isEmpty && !index.exists(_ >= (if f == SequenceFunction.term || f == SequenceFunction.bound then 1 else 0)) then
      Noop(s"$f: ${n.render} is not a whole number that can index a sequence")
    else SequenceFunction(f, s, n)
  }

  /**
    * The Taylor series of f about a, at x (#1113), where f is sin, cos or exp. An argument that refers to a cell is
    * looked up when the series is asked for; one that does not is checked here.
    */
  override def taylor(f: String, a: Expression, x: Expression): Expression = {
    val t = Taylor(f, a, x)
    if !Taylor.names.contains(f) then Noop(s"taylor: no Taylor series is known for $f")
    else if t.references.isEmpty && t.summation.isEmpty then Noop(s"taylor: ${t.render} has no value at ${x.render} about ${a.render}")
    else t
  }

  /**
    * The series of the terms of a sequence (#1113).
    */
  override def series(s: Expression): Expression =
    if s.references.isEmpty && Sequence.of(s).isEmpty then Noop(s"series: ${s.render} is not a sequence")
    else SeriesOfSequence(s)

  /**
    * The values whose continued fraction Number knows, as this algebra builds them.
    */
  private lazy val knownFractions: Seq[(Expression, ContinuedFraction)] = {
    def root(k: Long): Expression = squareRoot(number(Eager(k)))
    Seq(phi -> ContinuedFraction.phi, e -> ContinuedFraction.E, pi -> ContinuedFraction.PiSimple,
      root(2) -> ContinuedFraction.root2, root(3) -> ContinuedFraction.root3, root(19) -> ContinuedFraction.root19)
  }
}

/**
  * The `ExpressionAlgebra` in which no cell reference has a value, which is `Expression`'s `given`.
  */
object ExpressionAlgebra extends ExpressionAlgebra(CellReference.unresolved) {

  /**
    * The number a + k√d, with d positive: the form in which sums and products of rationals and
    * square roots stay exact (#789).
    */
  private case class Surd(a: Rational, k: Rational, d: Rational) {
    def +(r: Rational): Surd = Surd(a + r, k, d)

    def *(r: Rational): Surd = Surd(a * r, k * r, d)

    def *(that: Surd): Surd = Surd(a * that.a + k * that.k * d, a * that.k + k * that.a, d)

    /**
      * A rational when k is zero; otherwise the root of (x - a)² - k²d on the branch with the sign of k.
      */
    def expression: Expression =
      if k.signum == 0 then Expression(a)
      else QuadraticRoot(QuadraticEquation(-2 * a, a * a - k * k * d), if k.signum > 0 then 0 else 1)
  }

  /**
    * Extractor for a quadratic root as a `Surd`.
    */
  private object FoldedSurd {
    def unapply(x: Expression): Option[Surd] = x match {
      case QuadraticRoot(QuadraticEquation(p, q), branch, _) =>
        val d = p * p / 4 - q
        Option.when(d.signum > 0)(Surd(-p / 2, if branch == 0 then Rational.one else Rational.negOne, d))
      case _ =>
        None
    }
  }

  /**
    * Extractor for a square root, possibly negated or times a rational, or a quadratic root, as a `Surd`.
    */
  private object SurdOf {
    def unapply(x: Expression): Option[Surd] = x match {
      case FoldedSurd(s) =>
        Some(s)
      case BiFunction(ExactRational(r), ExactRational(h), Power) if h == Rational.half && r.signum > 0 =>
        Some(new Surd(Rational.zero, Rational.one, r))
      case UniFunction(SurdOf(s), Negate) =>
        Some(s * Rational.negOne)
      case BiFunction(SurdOf(s), ExactRational(k), Product) =>
        Some(s * k)
      case BiFunction(ExactRational(k), SurdOf(s), Product) =>
        Some(s * k)
      case _ =>
        None
    }
  }

  /**
    * Extractor for an expression that evaluates exactly to a rational number.
    * NOTE evaluating some expressions throws rather than giving None, so it is guarded.
    * NOTE an expression with a cell reference is not one: its value is the reference's value when
    * it is evaluated, which is not known when the expression is built (#1037).
    */
  private object ExactRational {
    def unapply(x: Expression): Option[Rational] =
      if x.references.nonEmpty then None
      else Try(x.evaluate(RestrictedContext(PureNumber))).toOption.flatten match {
        case Some(q: Q) => Some(q.toRational)
        case _ => None
      }
  }

  /**
    * A trig function's argument of Zero is the angle zero.
    */
  private def trigTransform(x: Expression): Expression = x match {
    case Zero => Literal(Angle.zero)
    case y => y
  }
}
