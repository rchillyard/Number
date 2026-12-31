/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.core.{Context, Q, Valuable}
import com.phasmidsoftware.number.algebra.eager.{Eager, Real}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Rational, RationalStyle, Representation}
import com.phasmidsoftware.number.expression.expr.Expression.em

import scala.util.Try

/**
  * A series that a formula can hold (#1113): its terms, which may be infinite, and a bound on what the terms
  * not yet summed add up to, so that it can be summed to a tolerance.
  *
  * The terms are `Real`s, exact where they can be: a series of a sequence of rationals, or the Taylor series of
  * sin about 0 at a rational, has exact terms, and its partial sums are exact.
  *
  * Its terms are counted from 1, as a sequence's are, so `term(s, 1)` is always the first (Robin, #1113).
  *
  * @param name      the formula that makes it, such as "taylor(sin, 0, 𝛑/6)".
  * @param terms     the terms, from the first.
  * @param finite    true if `terms` is finite.
  * @param remainder where it is known, a bound on the absolute value of the sum of every term after the first n.
  */
class Summation(val name: String, val terms: LazyList[Real], val finite: Boolean, val remainder: Option[Int => Double] = None) {

  /**
    * The nth term, counting from 1.
    */
  def term(n: Int): Option[Real] =
    Option.when(n >= 1)(terms.drop(n - 1).headOption).flatten

  /**
    * The sum of the first n terms, which is exact where they are.
    */
  def sum(n: Int): Option[Real] =
    Option.when(n >= 0) {
      val xs = terms.take(n).toList
      Option.when(xs.size == n)(xs.foldLeft(Real(Rational.zero))(_ + _))
    }.flatten

  /**
    * The first n terms, as a finite series.
    */
  def take(n: Int, formula: String): Option[Summation] =
    Option.when(n >= 0)(new Summation(formula, terms.take(n), true))

  /**
    * The sum of the series to within `epsilon`: the sum of every term of a finite series, exact where they are;
    * or of an infinite one's terms up to the first n whose remainder is at most half of `epsilon`, with that
    * remainder added as a Box, so that the value's fuzz states its distance from the limit.
    *
    * @param epsilon the tolerance, which must be positive.
    * @return `Some` value, or `None` where the tolerance is not positive, or an infinite series' remainder is
    *         not known, or is not within the tolerance after ten thousand terms.
    */
  def limit(epsilon: Double): Option[Real] =
    if epsilon <= 0 then None
    else if finite then sum(terms.size)
    else for {
      r <- remainder
      n <- (0 to Summation.most).find(k => r(k) <= epsilon / 2)
      s <- sum(n)
    } yield s + new Real(Rational.zero, Some(AbsoluteFuzz(r(n), Box)))()

  /**
    * The first ten terms, followed by an ellipsis where there are more.
    */
  lazy val render: String = renderTerms(Summation.shown)

  /**
    * The terms that fit in `width` characters, as `Sequence.render(width)` shows them.
    */
  def render(width: Int): String = {
    require(width > 0, s"Summation.render: width must be positive: $width")
    LazyList.from(1).takeWhile(k => terms.drop(k - 1).nonEmpty).map(renderTerms)
      .takeWhile(s => s.codePointCount(0, s.length) <= width)
      .lastOption.getOrElse(if terms.isEmpty then "" else "#" * width)
  }

  private def renderTerms(n: Int): String = {
    // NOTE an exact term is written as a fraction, as a sequence's are; an inexact one as a Real renders.
    val shown = terms.take(n).toList.map(t => if t.fuzz.isEmpty then t.value.renderLossless(RationalStyle.Fraction, false, 0) else t.render)
    val more = terms.drop(n).nonEmpty
    (if more then shown :+ "…" else shown).mkString(", ")
  }

  override def equals(obj: Any): Boolean = obj match {
    case s: Summation => s.name == name
    case _ => false
  }

  override def hashCode(): Int = name.hashCode

  override def toString: String = s"Summation($name)"
}

object Summation {

  /**
    * How many terms `render` shows.
    */
  val shown: Int = 10

  /**
    * The most terms `limit` sums before it gives up.
    */
  val most: Int = 10000

  /**
    * The series that `x` is, or that it refers to.
    *
    * @param x a value, such as the formula "taylor(sin, 0, 1)", or a cell reference whose value is a series.
    * @return `Some` series, or `None` where `x` is not a series or a reference to one.
    */
  def of(x: Valuable): Option[Summation] = x match {
    case s: SummationExpression => s.summation
    case f: SequenceFunction => f.summation
    case e: External => e.resolved.flatMap(of)
    case _ => None
  }

  /**
    * The value of `x` as a `Real`: exact where `x` is an exact rational, else its approximation.
    */
  private[expr] def real(x: Expression): Option[Real] =
    Try(x.materialize).toOption.flatMap {
      case q: (Eager & Q) @unchecked if q.isExact => Some(Real(q.toRational))
      case r: Real => Some(r)
      case y => y.approximation(true)
    }
}

/**
  * A formula whose value is a series (#1113). Like `ConvergentsOf`, it keeps its arguments, so its `references`
  * name the cells they refer to, and it finds the series from their values when it is asked for one.
  */
sealed trait SummationExpression extends AtomicExpression {

  /**
    * The series, from the arguments' values now, where they have values that make one.
    */
  def summation: Option[Summation]

  /**
    * The arguments, which may refer to cells.
    */
  def arguments: Seq[Expression]

  def isExact: Boolean = false

  def isZero: Boolean = false

  def isUnity: Boolean = false

  def signum: Int = 0

  def maybeRep(context: Context): Option[Representation] = None

  def evaluate(context: Context): Option[Eager] = None

  def maybeDouble: Option[Double] = None

  def approximation(force: Boolean): Option[Real] = None

  /**
    * A series has no single value, so this fails, saying so.
    */
  override lazy val materialize: Eager =
    throw ExpressionException(s"materialize: $render is a series, which has no single value: limit gives its sum, Summation.of its terms")

  lazy val maybeName: Option[String] = Some(render)

  override def protectedName: Boolean = true

  def simplifyAtomic: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("SummationExpression:simplifyAtomic") {
    e => em.Miss[Expression, Expression]("SummationExpression: a series does not simplify", e)
  }
}

/**
  * The Taylor series of `f` about `a`, at `x` (#1113): the terms f⁽ᵏ⁾(a)(x - a)ᵏ/k!, leaving out those that are
  * exactly zero, as every other term of sin and cos about 0 is.
  *
  * Its remainder is Lagrange's: after the terms up to degree d, the rest is at most M|x - a|ᵈ⁺¹/(d + 1)!, where M
  * bounds every derivative of `f` between a and x: 1 for sin and cos, e^max(a, x) for exp.
  *
  * @param f "sin", "cos" or "exp".
  * @param a the point it is about.
  * @param x the point it is at.
  */
case class Taylor(f: String, a: Expression, x: Expression) extends SummationExpression {

  lazy val render: String = s"taylor($f, ${a.render}, ${x.render})"

  def arguments: Seq[Expression] = Seq(a, x)

  def summation: Option[Summation] = for {
    av <- Summation.real(a)
    xv <- Summation.real(x)
    ad = av.value.toDouble
    // The derivatives of f at a, from the zeroth, repeating.
    derivatives <- {
      val zero = av.value.signum == 0 && av.fuzz.isEmpty
      lazy val (s, c, e) = (Real(math.sin(ad)), Real(math.cos(ad)), Real(math.exp(ad)))
      val one = Real(Rational.one)
      val nought = Real(Rational.zero)
      def minus(r: Real): Real = r * Rational(-1)
      f match {
        case Taylor.sin => Some(if zero then Seq(nought, one, nought, minus(one)) else Seq(s, c, minus(s), minus(c)))
        case Taylor.cos => Some(if zero then Seq(one, nought, minus(one), nought) else Seq(c, minus(s), minus(c), s))
        case Taylor.exp => Some(Seq(if zero then one else e))
        case _ => None
      }
    }
    bound = if f == Taylor.exp then math.exp(math.max(ad, xv.value.toDouble)) * (1 + 1E-9) else 1.0
  } yield {
    val h = xv + av * Rational(-1)
    val habs = math.abs(h.value.toDouble) * (1 + 1E-12)
    // (x - a)ᵏ/k!, with its degree k.
    val powers = LazyList.iterate((Real(Rational.one), 0)) { case (p, k) => (p * h * Rational(1, k + 1), k + 1) }
    val kept = powers.flatMap { case (p, k) =>
      val d = derivatives(k % derivatives.size)
      if d.value.signum == 0 && d.fuzz.isEmpty then None else Some((d * p, k))
    }
    // NOTE the remainder after n terms follows the degree of the nth; none taken is the remainder of degree -1.
    def lagrange(n: Int): Double = {
      val degree = if n == 0 then -1 else kept(n - 1)._2
      (1 to degree + 1).foldLeft(bound)((m, i) => m * habs / i)
    }
    new Summation(render, kept.map(_._1), false, Some(lagrange))
  }
}

object Taylor {
  val sin = "sin"
  val cos = "cos"
  val exp = "exp"

  /**
    * The functions whose Taylor series a formula can hold.
    */
  val names: Seq[String] = Seq(sin, cos, exp)
}

/**
  * The series whose terms are those of a sequence (#1113): "series(take(primes, 5))" sums to 28.
  *
  * Its remainder is known only where the sequence is finite, so only a finite one has a limit.
  *
  * @param s the sequence.
  */
case class SeriesOfSequence(s: Expression) extends SummationExpression {

  lazy val render: String = s"series(${s.render})"

  def arguments: Seq[Expression] = Seq(s)

  def summation: Option[Summation] =
    Sequence.of(s).map(q => new Summation(render, q.terms.map(Real(_)), q.finite))
}
