/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.core.{Context, Q, RestrictedContext, Valuable}
import com.phasmidsoftware.number.algebra.eager.{Eager, InversePower, QuadraticSolution, RationalNumber, Real}
import com.phasmidsoftware.number.core.inner.{ContinuedFraction, Primes, PureNumber, Rational, RationalStyle, Representation}
import com.phasmidsoftware.number.expression.expr.Expression.em

import scala.util.Try

/**
  * A lazy, possibly infinite, sequence of exact rationals, such as the primes, the Fibonacci numbers or the
  * convergents of a continued fraction, which a formula can hold (#1101).
  *
  * NOTE it is not a case class: its terms may be infinite, so equality and hashing see only the name, which
  * is the formula that made it, such as "primes" or "convergents(𝛑)".
  *
  * @param name   the formula that makes the sequence.
  * @param terms  the terms, from the first.
  * @param finite true if `terms` is finite.
  * @param bounds the error bound of each term, where the terms approximate a value: for convergents, the
  *               distance to the next convergent, and zero for the last convergent of a rational.
  */
class Sequence(val name: String, val terms: LazyList[Rational], val finite: Boolean, val bounds: Option[LazyList[Rational]] = None) {

  /**
    * The nth term, counting from 1.
    *
    * @param n the index.
    * @return `Some` term, or `None` where n is less than 1 or beyond the end of a finite sequence.
    */
  def term(n: Int): Option[Rational] =
    Option.when(n >= 1)(terms.drop(n - 1).headOption).flatten

  /**
    * The error bound of the nth term, counting from 1.
    *
    * @param n the index.
    * @return `Some` bound, or `None` where the sequence has no bounds or there is no nth term.
    */
  def bound(n: Int): Option[Rational] =
    Option.when(n >= 1)(bounds.flatMap(_.drop(n - 1).headOption)).flatten

  /**
    * The sum of the first n terms.
    *
    * @param n how many terms.
    * @return `Some` sum, or `None` where n is negative or the sequence is shorter than n.
    */
  def sum(n: Int): Option[Rational] =
    Option.when(n >= 0) {
      val xs = terms.take(n).toList
      Option.when(xs.size == n)(xs.foldLeft(Rational.zero)(_ + _))
    }.flatten

  /**
    * The first n terms, as a finite sequence.
    *
    * @param n how many terms.
    * @param formula the formula that takes them.
    * @return `Some` sequence, or `None` where n is negative.
    */
  def take(n: Int, formula: String): Option[Sequence] =
    Option.when(n >= 0)(new Sequence(formula, terms.take(n), true, bounds.map(_.take(n))))

  /**
    * The terms, as many as `Sequence.shown` of them, separated by commas and followed by an ellipsis where
    * there are more: "2, 3, 5, 7, 11, 13, 17, 19, 23, 29, …".
    */
  lazy val render: String = renderTerms(Sequence.shown)

  /**
    * The terms that fit in `width` characters, separated by commas and followed by an ellipsis where there
    * are more: "2, 3, 5, …" in 10. At least the first term is shown, or `#`s where even that does not fit.
    *
    * @param width the most characters the result may have; at least one.
    * @return a String of at most `width` characters.
    */
  def render(width: Int): String = {
    require(width > 0, s"Sequence.render: width must be positive: $width")
    // NOTE the rendering of k terms grows with k, so the longest that fits is the last of those that do.
    LazyList.from(1).takeWhile(k => terms.drop(k - 1).nonEmpty).map(renderTerms)
      .takeWhile(s => s.codePointCount(0, s.length) <= width)
      .lastOption.getOrElse(if terms.isEmpty then "" else "#" * width)
  }

  /**
    * The first n terms, followed by an ellipsis where there are more.
    */
  private def renderTerms(n: Int): String = {
    // NOTE a term is written as a fraction, so that the convergents read alike: 3/2 and 7/5, not 1.5 and 1.4.
    val shown = terms.take(n).toList.map(_.renderLossless(RationalStyle.Fraction, false, 0))
    val more = terms.drop(n).nonEmpty
    (if more then shown :+ Sequence.sEllipsis else shown).mkString(", ")
  }

  override def equals(obj: Any): Boolean = obj match {
    case s: Sequence => s.name == name
    case _ => false
  }

  override def hashCode(): Int = name.hashCode

  override def toString: String = s"Sequence($name)"
}

object Sequence {

  /**
    * How many terms `render` shows.
    */
  val shown: Int = 10

  private val sEllipsis = "…"

  /**
    * The primes: 2, 3, 5, 7...
    */
  lazy val primes: Sequence = new Sequence("primes", Primes.allPrimes.map(p => Rational(p.n)), false)

  /**
    * The Fibonacci numbers, from the first: 1, 1, 2, 3, 5...
    */
  lazy val fibonacci: Sequence =
    new Sequence("fibonacci", LazyList.iterate((BigInt(1), BigInt(1))) { case (a, b) => (b, a + b) }.map(p => Rational(p._1)), false)

  /**
    * A sequence by its name.
    *
    * @param name "primes" or "fibonacci".
    * @return `Some` sequence, or `None` for any other name.
    */
  def named(name: String): Option[Sequence] = name match {
    case "primes" => Some(primes)
    case "fibonacci" => Some(fibonacci)
    case _ => None
  }

  /**
    * The convergents of a continued fraction, with their error bounds.
    *
    * @param formula the formula, such as "convergents(𝛑)".
    * @param cf      the continued fraction.
    * @return a sequence, infinite where `cf` is.
    */
  def convergents(formula: String, cf: ContinuedFraction): Sequence =
    new Sequence(formula, cf.convergents, !cf.infinite, Some(cf.errorBounds))

  /**
    * The convergents of a rational's continued fraction, which is finite: the last convergent is the
    * rational itself, and its bound is zero.
    *
    * NOTE the coefficients are found by Euclid's algorithm on the numerator and denominator, as `BigInt`s,
    * so no rational is too large, as it could be for the `Long` coefficients of a `ContinuedFraction`.
    *
    * @param formula the formula, such as "convergents(0.75)".
    * @param r       the rational.
    * @return a finite sequence.
    */
  def convergents(formula: String, r: Rational): Sequence = {
    def coefficients(p: BigInt, q: BigInt): LazyList[BigInt] =
      if q == 0 then LazyList.empty
      else {
        // NOTE floor division, so that a negative rational's first coefficient is its floor.
        val a = floorDivide(p, q)
        a #:: coefficients(q, p - a * q)
      }

    fromCoefficients(formula, coefficients(r.n, r.d), finite = true)
  }

  /**
    * The convergents of the quadratic irrational a + sign·√r, whose continued fraction is periodic (#1108).
    *
    * The value is written as (P + √D)/Q in whole numbers, with Q dividing D - P², and each coefficient is
    * found by the standard recurrence: a = ⌊(P + √D)/Q⌋, then P' = aQ - P and Q' = (D - P'²)/Q. Where r is a
    * perfect square, the value is rational, and its continued fraction is finite.
    *
    * @param formula the formula, such as "convergents(√7)".
    * @param a       the rational part.
    * @param r       the radicand, which must not be negative.
    * @param sign    the sign of the root: 1 or -1.
    * @return an infinite sequence, or a finite one where the value is rational.
    */
  def convergents(formula: String, a: Rational, r: Rational, sign: Int): Sequence = {
    require(r.signum >= 0, s"Sequence.convergents: the radicand must not be negative: $r")
    val m = r.n * r.d
    val root = isqrt(m)
    if root * root == m then convergents(formula, a + Rational(root, r.d) * sign)
    else {
      // a + sign·√(m)/r.d, over the common denominator l of a and the root.
      val l = lcm(a.d, r.d)
      val k = l / r.d
      val (p0, d0, q0) = (a.n * (l / a.d), k * k * m, l)
      val (p1, q1) = if sign < 0 then (-p0, -q0) else (p0, q0)
      // NOTE the recurrence needs Q to divide D - P²; where it does not, scale P, Q by |Q| and D by Q².
      val (p, d, q) = if (d0 - p1 * p1) % q1 == 0 then (p1, d0, q1) else (p1 * q1.abs, d0 * q1 * q1, q1 * q1.abs)
      val s = isqrt(d)

      def coefficients(p: BigInt, q: BigInt): LazyList[BigInt] = {
        // NOTE √D is irrational, so ⌊(P + √D)/Q⌋ is ⌊(P + ⌊√D⌋)/Q⌋ where Q is positive, and one less than the
        // ceiling of that where Q is negative.
        val c = if q > 0 then floorDivide(p + s, q) else -(floorDivide(p + s, -q) + 1)
        val pNext = c * q - p
        c #:: coefficients(pNext, (d - pNext * pNext) / q)
      }

      fromCoefficients(formula, coefficients(p, q), finite = false)
    }
  }

  /**
    * The convergents of a value, where its continued fraction can be found: an exact rational, a square root of
    * one, or a quadratic irrational a ± √r with a and r rational (#1108).
    *
    * @param formula the formula, such as "convergents(A1)".
    * @param x       the value.
    * @return `Some` sequence, or `None` for any other value.
    */
  def convergentsOf(formula: String, x: Eager): Option[Sequence] = {
    def rational(y: Any): Option[Rational] = y match {
      case q: (Eager & Q) @unchecked if q.isExact => Some(q.toRational)
      case _ => None
    }

    def surd(y: Any): Option[Rational] = y match {
      case InversePower(2, n) => rational(n).filter(_.signum >= 0)
      case _ => None
    }

    x match {
      case q: Q if q.isExact => Some(convergents(formula, q.toRational))
      case y: InversePower => surd(y).map(convergents(formula, Rational.zero, _, 1))
      case QuadraticSolution(base, offset, c, false) =>
        for (a <- rational(base); o <- surd(offset).orElse(rational(offset).map(z => z * z))) yield
          convergents(formula, a, o * Rational(c) * Rational(c), c.sign)
      case _ => None
    }
  }

  /**
    * The convergents of a continued fraction's coefficients, each bound by the distance to the next convergent,
    * which is 1/(kₙkₙ₊₁), and the last, where there is one, by zero.
    */
  private def fromCoefficients(formula: String, as: LazyList[BigInt], finite: Boolean): Sequence = {
    def inner(h2: BigInt, h1: BigInt, k2: BigInt, k1: BigInt, as: LazyList[BigInt]): LazyList[Rational] = as match {
      case a #:: tail =>
        val h = a * h1 + h2
        val k = a * k1 + k2
        Rational(h, k) #:: inner(h1, h, k1, k, tail)
      case _ =>
        LazyList.empty
    }

    val xs = inner(0, 1, 1, 0, as)
    new Sequence(formula, xs, finite, Some(xs.zip(xs.drop(1)).map { case (x, y) => (y - x).abs } :+ Rational.zero))
  }

  private def floorDivide(p: BigInt, q: BigInt): BigInt = {
    val (d, m) = p /% q
    if m != 0 && (m < 0) != (q < 0) then d - 1 else d
  }

  private def isqrt(n: BigInt): BigInt = n.bigInteger.sqrt()

  private def lcm(a: BigInt, b: BigInt): BigInt = a / a.gcd(b) * b

  /**
    * The sequence that `x` is, or that it refers to.
    *
    * @param x a value, such as the formula "primes", or a cell reference whose value is a sequence.
    * @return `Some` sequence, or `None` where `x` is not a sequence or a reference to one.
    */
  def of(x: Valuable): Option[Sequence] = x match {
    case SequenceExpression(s) => Some(s)
    case f: SequenceFunction => f.sequence
    case e: External => e.resolved.flatMap(of)
    case c: ConvergentsOf => c.sequence
    case _ => None
  }
}

/**
  * A formula whose value is a sequence, such as "primes" or "convergents(𝛑)" (#1101).
  *
  * It has no `Eager` value, so it does not evaluate and does not materialize. `Sequence.of` gives the
  * sequence, and `Sequence.render(width)` its terms. Its `render` is the formula, which parses back.
  *
  * @param sequence the sequence.
  */
case class SequenceExpression(sequence: Sequence) extends AtomicExpression {

  def isExact: Boolean = false

  def isZero: Boolean = false

  def isUnity: Boolean = false

  def signum: Int = 0

  def maybeRep(context: Context): Option[Representation] = None

  def evaluate(context: Context): Option[Eager] = None

  def maybeDouble: Option[Double] = None

  def approximation(force: Boolean): Option[Real] = None

  lazy val render: String = sequence.name

  /**
    * A sequence has no single value, so this fails, saying so.
    */
  override lazy val materialize: Eager =
    throw ExpressionException(s"materialize: $render is a sequence, which has no single value: Sequence.of gives its terms")

  lazy val maybeName: Option[String] = Some(sequence.name)

  override def protectedName: Boolean = true

  def simplifyAtomic: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("SequenceExpression:simplifyAtomic") {
    e => em.Miss[Expression, Expression]("SequenceExpression: a sequence does not simplify", e)
  }
}

/**
  * The convergents of a value that refers to a cell, such as "convergents(A1)" (#1108).
  *
  * Like a function of a sequence, it keeps its argument, so its `references` name the cells it depends on, and
  * it finds the sequence when it is asked for one, from the value the cell has then. A value with no
  * continued fraction that Number can find, or a reference with no value, gives no sequence.
  *
  * @param x the value, which refers to a cell.
  */
case class ConvergentsOf(x: Expression) extends AtomicExpression {

  /**
    * The convergents of x's value now, where it has one whose continued fraction can be found.
    */
  def sequence: Option[Sequence] =
    Try(x.materialize).toOption.flatMap(Sequence.convergentsOf(render, _))

  def isExact: Boolean = false

  def isZero: Boolean = false

  def isUnity: Boolean = false

  def signum: Int = 0

  def maybeRep(context: Context): Option[Representation] = None

  def evaluate(context: Context): Option[Eager] = None

  def maybeDouble: Option[Double] = None

  def approximation(force: Boolean): Option[Real] = None

  lazy val render: String = s"convergents(${x.render})"

  /**
    * A sequence has no single value, so this fails, saying so.
    */
  override lazy val materialize: Eager =
    throw ExpressionException(s"materialize: $render is a sequence, which has no single value: Sequence.of gives its terms")

  lazy val maybeName: Option[String] = Some(render)

  override def protectedName: Boolean = true

  def simplifyAtomic: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("ConvergentsOf:simplifyAtomic") {
    e => em.Miss[Expression, Expression]("ConvergentsOf: a sequence does not simplify", e)
  }
}

/**
  * A function of a sequence and a whole number (#1101):
  *
  * - "term", the nth term, counting from 1;
  * - "sum", the sum of the first n terms;
  * - "bound", the error bound of the nth term, for a sequence of convergents;
  * - "take", the first n terms, which is a sequence, and so has no `Eager` value.
  *
  * Either argument may be, or contain, a cell reference: the function keeps it, so its `references` name the
  * cells it depends on, and looks the value up when it is evaluated, as `External` does.
  *
  * @param f the function: "term", "sum", "bound" or "take".
  * @param s the sequence.
  * @param n the whole number.
  */
case class SequenceFunction(f: String, s: Expression, n: Expression) extends AtomicExpression {

  /**
    * The whole number n, where it has one now.
    */
  private lazy val index: Option[Int] =
    Try(n.materialize).toOption.collect { case q: Q => q.toRational }.flatMap(_.maybeInt)

  /**
    * The sequence this function gives, for "take"; `None` for the others.
    */
  lazy val sequence: Option[Sequence] =
    if f == SequenceFunction.take then for (x <- Sequence.of(s); k <- index; y <- x.take(k, render)) yield y
    else None

  /**
    * The series this function gives, for "take" of a series (#1113); `None` otherwise.
    */
  lazy val summation: Option[Summation] =
    if f == SequenceFunction.take then for (x <- Summation.of(s); k <- index; y <- x.take(k, render)) yield y
    else None

  /**
    * The value this function gives, for "term", "sum", "bound" and "limit"; `None` for "take".
    *
    * NOTE term and sum take from a series as from a sequence; limit needs a series, and its second argument is a
    * tolerance, not an index (#1113).
    */
  private lazy val value: Option[Eager] = {
    lazy val ofSequence = (for (x <- Sequence.of(s); k <- index; r <- f match {
      case SequenceFunction.term => x.term(k)
      case SequenceFunction.sum => x.sum(k)
      case SequenceFunction.bound => x.bound(k)
      case _ => None
    }) yield RationalNumber(r).normalize).collect { case e: Eager => e }
    lazy val tolerance: Option[Double] =
      Try(n.materialize).toOption.collect { case q: Q => q.toRational.toDouble }
    lazy val ofSeries: Option[Eager] = for (x <- Summation.of(s); r <- f match {
      case SequenceFunction.term => index.flatMap(x.term)
      case SequenceFunction.sum => index.flatMap(x.sum)
      case SequenceFunction.limit => tolerance.flatMap(x.limit)
      case _ => None
    }) yield if r.fuzz.isEmpty then RationalNumber(r.value).normalize.asInstanceOf[Eager] else r
    if Sequence.of(s).nonEmpty then ofSequence else ofSeries
  }

  def evaluate(context: Context): Option[Eager] =
    value.filter(context.valuableQualifies)

  def isExact: Boolean = value.nonEmpty

  def isZero: Boolean = value.exists(_.isZero)

  def isUnity: Boolean = value.exists(_.isUnity)

  lazy val signum: Int = value.map(_.signum).getOrElse(0)

  def maybeRep(context: Context): Option[Representation] =
    evaluate(context).flatMap(_.maybeRep(context))

  def maybeDouble: Option[Double] =
    evaluate(RestrictedContext(PureNumber)).flatMap(_.maybeDouble)

  def approximation(force: Boolean): Option[Real] = value.flatMap(_.approximation(force))

  /**
    * The formula, which parses back: "term(primes, 10)".
    */
  lazy val render: String = s"$f(${s.render}, ${n.render})"

  /**
    * The value, as `evaluate` finds it; or, failing that, an exception that says why.
    */
  override lazy val materialize: Eager = value.getOrElse {
    lazy val unresolved = externals.filter(_.resolved.isEmpty).map(_.reference).distinct.sorted
    throw ExpressionException(
      if f == SequenceFunction.take then s"materialize: $render is a sequence, which has no single value: Sequence.of gives its terms"
      else if unresolved.nonEmpty then s"materialize: unresolved references: ${unresolved.map(_.render).mkString(", ")}"
      else if f == SequenceFunction.limit then
        s"materialize: $render has no value: ${s.render} is not a series whose remainder is known, or ${n.render} is not a positive tolerance"
      else s"materialize: $render has no value: ${s.render} is not a sequence, or has no term ${n.render}")
  }

  lazy val maybeName: Option[String] = Some(render)

  override def protectedName: Boolean = true

  /**
    * A function of a sequence does not simplify: it stands for its value, which `evaluate` finds.
    */
  def simplifyAtomic: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("SequenceFunction:simplifyAtomic") {
    e => em.Miss[Expression, Expression]("SequenceFunction: a function of a sequence does not simplify", e)
  }
}

object SequenceFunction {
  val term = "term"
  val sum = "sum"
  val bound = "bound"
  val take = "take"
  val limit = "limit"

  /**
    * The functions of a sequence and a whole number, and "limit", of a series and a tolerance (#1113).
    */
  val names: Seq[String] = Seq(term, sum, bound, take, limit)
}
