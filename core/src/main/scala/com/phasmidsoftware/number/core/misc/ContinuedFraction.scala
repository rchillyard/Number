package com.phasmidsoftware.number.core.misc

import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical.CoreException

import scala.annotation.tailrec

/**
  * This Class defines a Continued Fraction. See [[https://en.wikipedia.org/wiki/Continued_fraction Continued Fraction]].
  *
  * Continued fractions are an interesting way of defining irrational (or rational) numbers.
  * There are two distinct types:
  * <dl>
  * <dt>Finite</dt><dd>Gives rise to a rational number or an approximation to an irrational number</dd>
  * <dt>Infinite</dt><dd>Gives rise to an irrational number</dd>
  * </dl>
  *
  * @param cf       the ConFrac that defines this ContinuedFraction.
  * @param infinite whether this ContinuedFraction is infinite (defaults to true).
  */
case class ContinuedFraction(cf: ConFrac, infinite: Boolean = true) {

  /**
    * Method to prepend a pair to the start of a continued fraction.
    *
    * @param p the coefficient to prepend.
    * @return a new ContinuedFraction with x prepended.
    */
  def +:(p: Pair): ContinuedFraction =
    ContinuedFraction(p +: cf, infinite)

  /**
    * Yield a finite ContinuedFraction from this by considering only a prefix of the coefficients.
    *
    * @param n the number of coefficients (terms) to consider.
    *          If n = 0, we get the number 1, if n = 1, we get a sub 0. and so on.
    * @return a ContinuedFraction which is a prefix of this.
    */
  def prefix(n: Int): ContinuedFraction =
    ContinuedFraction(cf.take(n), infinite = false)

  /**
    * Method to get the coefficient pairs.
    *
    * @see ConFrac#coefficients.
    * @return a LazyList of Pairs.
    */
  lazy val coefficients: LazyList[Pair] =
    cf.coefficients

  /**
    * Method to get the convergents.
    *
    * @see ConFrac#convergents.
    * @return a LazyList of Rationals.
    */
  lazy val convergents: LazyList[Rational] =
    cf.convergents

  /**
    * Method to get the error bounds of the convergents.
    *
    * @see ConFrac#errorBounds.
    * @return a LazyList of positive Rationals, one shorter than `convergents`.
    */
  lazy val errorBounds: LazyList[Rational] =
    cf.errorBounds

  /**
    * Method to get the approximation quality of each convergent.
    *
    * @see ConFrac#qualities.
    * @return a LazyList of Doubles.
    */
  lazy val qualities: LazyList[Double] =
    cf.qualities

  /**
    * Method to estimate the Markov constant of the value of this ContinuedFraction.
    *
    * @see ConFrac#markovEstimate.
    * @param n the number of convergents to consider.
    * @return a lower bound on the Markov constant.
    */
  def markovEstimate(n: Int): Double =
    cf.markovEstimate(n)

  /**
    * Method to get the coefficients in reverse order, providing that this ContinuedFraction is not infinite.
    *
    * NOTE: this is never currently used.
    *
    * @return the coefficients in reverse order
    * @note Throws ConFracException if cf is infinite.
    */
  lazy val reverseCoefficients: LazyList[Pair] =
    if (!infinite)
      cf.reverseCoefficients
    else
      throw ConFracException("cannot get coefficients for infinite ConFrac")

  /**
    * Method to yield a Rational from the first n elements of this ContinuedFraction.
    *
    * @param n the number of elements (coefficient pairs) to use in the evaluation.
    * @return a Rational.
    */
  def toRational(n: Int): Rational = cf.take(n).toRational

  /**
    * Method to approximate this ContinuedFraction according to the value of epsilon.
    * The result is the first convergent whose error bound is less than epsilon.
    *
    * @see ConFrac#errorBounds.
    * @param epsilon a small positive number.
    * @return an optional Rational approximation to the value of the infinite series.
    */
  def toRational(epsilon: Double): Option[Rational] = cf.toRational(epsilon)

  /**
    * Method to approximate this ContinuedFraction according to the value of epsilon.
    * The result is the first convergent whose error bound is less than epsilon.
    *
    * @see ConFrac#errorBounds.
    * @param epsilon a small positive number.
    * @return an optional Double approximation to the value of the infinite series.
    */
  def toDouble(epsilon: Double): Option[Double] = cf.toDouble(epsilon)

  override lazy val toString: String = s"${cf.render(5)}"
}

/**
  * This object represents utility methods and predefined constants for working
  * with continued fractions. It provides functionality to construct, transform,
  * and manipulate ContinuedFraction instances.
  */
object ContinuedFraction {
  /**
    * Construct a ContinuedFraction based on a LazyList of Pairs.
    *
    * @param ps       a lazy list of Pairs.
    * @param infinite true if xs is infinite (defaults to true).
    * @return a ContinuedFraction
    */
  def apply(ps: LazyList[Pair], infinite: Boolean): ContinuedFraction =
    ContinuedFraction(ConFrac(ps), infinite)

  /**
    * Construct a ContinuedFraction whose nth coefficient pair is given by a function of n.
    *
    * This is the natural way to express a generated fraction, where the coefficients are defined by
    * position rather than listed: the series for pi below are all of this shape. Compare the overload
    * above, which takes the `LazyList` directly.
    *
    * NOTE: `f` is applied lazily, so an `f` defined for every non-negative Int gives an infinite
    * fraction, and the caller pays only for the coefficients actually evaluated.
    *
    * @param f        a function from a zero-based index to the `Pair` at that index.
    * @param infinite true if `f` is defined for every non-negative index (defaults to true).
    * @return a `ContinuedFraction`
    */
  def apply(f: Int => Pair, infinite: Boolean): ContinuedFraction =
    ContinuedFraction(LazyList.from(0).map(f), infinite)

  /**
    * The Hurwitz bound: the smallest Markov constant of any irrational number, i.e. the square root of 5.
    *
    * Hurwitz's theorem states that, for every irrational x, there are infinitely many rationals p/q with
    * |x - p/q| < 1 / (Hurwitz * q * q), and that no constant larger than Hurwitz has that property.
    * Equality is achieved only by those numbers equivalent to the golden ratio, so this is a universal
    * FLOOR on `markovEstimate`, never a bound on the error of any PARTICULAR convergent.
    *
    * @see ConFrac#markovEstimate for the Markov constant of an individual continued fraction.
    * @see https://en.wikipedia.org/wiki/Hurwitz%27s_theorem_(number_theory)
    * @see https://en.wikipedia.org/wiki/Markov_constant
    */
  val Hurwitz: Double = math.sqrt(5)

  /**
    * Construct a ContinuedFraction based on an initial pair sequence and a transforming function.
    *
    * @param sequence a sequence of Pairs which will be form the initial pattern.
    * @param f        a function which repeatedly transforms the current sequence.
    * @return a ContinuedFraction.
    */
  def createInfinite(sequence: List[Pair], f: List[Pair] => List[Pair]): ContinuedFraction =
    ContinuedFraction(LazyList.iterate(sequence)(f).flatten, infinite = true)

  /**
    * Construct a ContinuedFraction based on an initial pattern and a transforming function.
    *
    * @param start a starting Pair value.
    * @param f     a function which repeatedly transforms the current Pair value.
    * @return a ContinuedFraction
    */
  def createInfinite(start: Pair, f: Pair => Pair): ContinuedFraction =
    ContinuedFraction(LazyList.iterate(start)(f), infinite = true)

  /**
    * Construct a ContinuedFraction based on a function.
    *
    * @param sequence a sequence of Pairs which will be repeated.
    * @return a ContinuedFraction
    */
  def createInfinite(sequence: List[Pair]): ContinuedFraction =
    ContinuedFraction(LazyList.continually(sequence).flatten, infinite = true)

  /**
    * Construct a ContinuedFraction based on a repeated pair.
    *
    * @param p a Pair which will be repeated continually to create the coefficients of a ContinueFraction.
    * @return a ContinuedFraction
    */
  def createInfinite(p: Pair): ContinuedFraction =
    ContinuedFraction(LazyList.continually(p), infinite = true)

  /**
    * Construct a simple ContinuedFraction based on a repeated constant.
    * Basically, this creates the series for phi.
    *
    * @param x a Long value which will be repeated continually to create the simple ContinuedFraction.
    * @return a (simple) ContinuedFraction.
    */
  def createInfinite(x: Long): ContinuedFraction =
    createInfinite(Pair(x))

  /**
    * ContinuedFaction representing the square root of 19.
    */
  val root19: ContinuedFraction = Pair(4) +: ContinuedFraction.createInfinite(Pair.list(List(2, 1, 3, 1, 2, 8)))

  /**
    * ContinuedFaction representing the square root of 2.
    */
  val root2: ContinuedFraction = Pair(1) +: ContinuedFraction.createInfinite(Pair(2))

  /**
    * ContinuedFaction representing the square root of 3.
    */
  val root3: ContinuedFraction = Pair(1) +: ContinuedFraction.createInfinite(Pair.list(List(1, 2)))

  /**
    * ContinuedFaction representing the golden ratio (phi).
    */
  val phi: ContinuedFraction = ContinuedFraction.createInfinite(Pair(1))

  /**
    * ContinuedFaction representing e.
    */
  val E: ContinuedFraction = Pair(2) +: ContinuedFraction.createInfinite(Pair.list(List(1, 2, 1)), eFunction)

  /**
    * ContinuedFaction representing pi.
    */
  val PiSimple: ContinuedFraction = ContinuedFraction(ConFrac.PiSimple, infinite = true)

  /**
    * This is the Leibniz formula for pi.
    */
  val fPiBy4Leibniz: LazyList[Pair] = Pair.zip(1L +: LazyList.continually(2L), LazyList.from(0).map(2L * _ + 1).map(x => x * x))
  /**
    * Represents the continued fraction for 4 divided by Pi, derived using the Leibniz series.
    *
    * This is an infinite continued fraction built using the function `fPiBy4Leibniz`.
    *
    * NOTE: this is a GENERALIZED continued fraction, so its `errorBounds` are the gaps between
    * successive convergents and are very much larger than `1 / (q_n * q_n+1)` would suggest.
    */
  val FourOverPiLeibniz: ContinuedFraction = ContinuedFraction(fPiBy4Leibniz, infinite = true)

  /**
    * This is the Somayaji formula for pi: b is 3 then 6 for ever, and the nth a is the square of
    * the nth odd number.
    */
  private val fPiSomayaji: Int => Pair = n => Pair(if (n == 0) 3L else 6L, square(2L * n + 1))
  /**
    * Represents an infinite continued fraction of Pi based on the fPiSomayaji function.
    *
    * This specific continued fraction is constructed using the fPiSomayaji generator function,
    * designating it to be infinite.
    *
    * NOTE: this is a GENERALIZED continued fraction, and a slowly converging one: its convergents
    * are far less accurate than their denominators suggest.
    */
  val PiSomayaji: ContinuedFraction = ContinuedFraction(fPiSomayaji, infinite = true)

  /**
    * This is the most direct and fastest-converging formula for pi (I think): after the leading
    * Pair(0, 4), the nth b is the nth odd number and the nth a is n squared.
    */
  private val fPi: Int => Pair = {
    case 0 => Pair(0L, 4L)
    case n => Pair(2L * n - 1, square(n))
  }

  /**
    * Utility to square a Long, used by the generated series above.
    *
    * @param x the value to square.
    * @return x * x.
    */
  private def square(x: Long): Long = x * x
  /**
    * Represents the continued fraction representation of π (Pi) using a specific functional series,
    * denoting an infinite continued fraction approximation of the mathematical constant π.
    *
    * This value is built using the `fPi` function as its series function and specifies that the
    * continued fraction is infinite.
    */
  val PiA: ContinuedFraction = ContinuedFraction(fPi, infinite = true)

  /**
    * NOTE: match may not be exhaustive.
    *
    * @param xs a list of pairs.
    * @return a list of pairs.
    */
  private def eFunction(xs: List[Pair]): List[Pair] = xs match {
    case List(x, y, z) => List(x, Pair(y.b + 2, y.a), z)
    case _ => throw CoreException("logic error")
  }
}

/**
  * This Class defines a lazily-evaluated Generalized Continued Fraction, somewhat like a LazyList.
  *
  * @param b  the (additive) coefficient, represented on the Wikipedia page (Generalized CF) as b.
  * @param co an optional reference to a ConFrac.
  */
class ConFrac(val b: Long, co: => Option[CF]) extends Evaluatable with Takeable {

  /**
    * Alias method because we can't make co a val.
    *
    * @return the value of co.
    */
  lazy val tailOption: Option[CF] = co

  /**
    * Method to prepend an (b, a) pair of coefficients to this ConFrac.
    * This is particularly useful if the value before the semi-colon (in the standard representation)
    * is not part of a repeating sequence.
    *
    * @param p the coefficient pair to prepend before this ConFrac. Typically, this will be (b, 1).
    * @return a new ConFrac whose initial value is y and whose co value is Some(this).
    */
  def +:(p: Pair): ConFrac =
    new ConFrac(p.b, Some(CF(p.a, this)))

  /**
    * Method to convert an infinite continued fraction into a finite continued fraction.
    *
    * NOTE: this method is not tail-recursive, thus you should limit n to about 100
    *
    * @param n the number of elements to take.
    * @return a ConFrac which starts out the same as this, but after n elements, the tail (co) will be None.
    */
  def take(n: Int): ConFrac =
    if (n <= 0)
      new ConFrac(b, None)
    else
      co match {
        case None => this
        case Some(cf) => new ConFrac(b, Some(CF(cf.a, cf.c.take(n - 1))))
      }

  /**
    * Method to convert an infinite continued fraction into a finite continued fraction.
    *
    * NOTE: this method is not tail-recursive.
    *
    * @param predicate the predicate which operates on the current rational approximation, such that,
    *                  as long as true is returned, we continue to take elements.
    * @return a ConFrac which starts out the same as this but, once the predicate has failed on this, the tail (co) will be None.
    */
  def takeWhile(predicate: Rational => Boolean): ConFrac =
    ConFrac.innerTakeWhile(predicate, this, Rational.infinity)

  /**
    * Method to yield the "convergents" from this ConFrac.
    *
    * @return a lazy list of Rationals.
    */
  lazy val convergents: LazyList[Rational] = {
    def inner(an_2: BigInt, an_1: BigInt, bn_2: BigInt, bn_1: BigInt, w: => LazyList[Pair]): LazyList[Rational] = w match {
      case LazyList() => LazyList()
      case p #:: tail =>
        val an = p.b * an_1 + p.a * an_2
        val bn = p.b * bn_1 + p.a * bn_2
        Rational(an, bn) #:: inner(an_1, an, bn_1, bn, tail)
    }

    // NOTE: coefficients always returns a lazy list of at least one pair.
    val h #:: z = coefficients: @unchecked
    Rational(h.b) #:: inner(1, h.b, 0, 1, z)
  }

  /**
    * The error bound of each convergent: `errorBounds(n)` is the distance from `convergents(n)`
    * to `convergents(n + 1)`.
    *
    * Successive convergents of a continued fraction straddle its value, so this gap is a strict
    * upper bound on the error of the earlier of the two:
    * {{{
    *   | value - convergents(n) | < errorBounds(n)
    * }}}
    *
    * For a SIMPLE continued fraction, the determinant identity `p_n+1 q_n - p_n q_n+1 = +-1` makes
    * this exactly `1 / (q_n * q_n+1)`, and the bound is tight to within a factor of
    * `1 + q_n / q_n+1`, which is always less than two.
    *
    * For a GENERALIZED continued fraction the determinant is the product of the `a` coefficients
    * rather than one, so the gap is `(a_1 * ... * a_n+1) / (q_n * q_n+1)`, which can be larger than
    * `1 / (q_n * q_n+1)` by many orders of magnitude. That is why this is defined as the gap between
    * convergents, which is correct in both cases, rather than by the simple-fraction formula.
    *
    * NOTE: the straddling property is automatic for a simple continued fraction and holds for the
    * alternating generalized fractions defined in the companion object of `ContinuedFraction`, but
    * it is not guaranteed for an arbitrary generalized fraction. Where it does not hold, read this
    * as a measure of convergence rather than as a bound.
    *
    * NOTE: this list is one shorter than `convergents`, because the final convergent of a finite
    * continued fraction has no successor. For an infinite continued fraction, it is infinite.
    *
    * @return a LazyList of non-negative Rationals.
    */
  lazy val errorBounds: LazyList[Rational] =
    convergents.zip(convergents.tail).map { case (x, y) => (y - x).abs }

  /**
    * The approximation quality of each convergent, i.e. the number of units of `1 / (d * d)` of
    * accuracy that convergent buys, where `d` is its (fully reduced) denominator:
    * {{{
    *   qualities(n) = 1 / (errorBounds(n) * d * d)
    * }}}
    *
    * For a simple continued fraction this is `q_n+1 / q_n`, which is `a_n+1 + q_n-1 / q_n`: a large
    * partial quotient yields an unusually good convergent, which is why 355/113 approximates pi so
    * well (the following partial quotient is 292).
    *
    * NOTE: because `errorBounds` is an upper bound on the error, this is a LOWER bound on the true
    * quality `1 / (d * d * |value - convergents(n)|)`, and understates it by less than one unit.
    *
    * @return a LazyList of Doubles, each one positive.
    */
  lazy val qualities: LazyList[Double] =
    convergents.zip(errorBounds).map { case (c, e) => (e * c.d * c.d).invert.toDouble }

  /**
    * An estimate of the Markov constant of the value of this ConFrac.
    *
    * The Markov (or Lagrange) constant of an irrational x is `limsup 1 / (q * q * |x - p/q|)`: how well
    * x can be approximated by rationals infinitely often, measured in units of `1 / (q * q)`.
    * Hurwitz's theorem puts it at or above the square root of 5 for every irrational, with equality only
    * for those numbers equivalent to the golden ratio; numbers with unbounded partial quotients, such as
    * pi and e, have an infinite Markov constant, for which this returns ever larger values as n grows.
    *
    * Note that this is NOT the maximum of `qualities`, for two reasons. First, `qualities` is built on
    * `errorBounds`, which overstates the error, so it would understate the constant: for the golden
    * ratio it would converge to 1.618 rather than to the correct 2.236. This method therefore measures
    * each convergent against a much later convergent, which stands in for the true value. Secondly, a
    * limsup is a property of the tail, whereas the first few convergents of any continued fraction are
    * a transient which can exceed it, so the first n convergents are skipped.
    *
    * In total, `3 * n` convergents are evaluated: n of burn-in, then the n which are measured, and the
    * last of all as the stand-in for the true value. For a finite ConFrac with fewer than `2 * n + 2`
    * convergents, the window shrinks accordingly and the result is correspondingly less reliable.
    *
    * @see ContinuedFraction#Hurwitz
    * @see https://en.wikipedia.org/wiki/Markov_constant
    * @param n the number of convergents to measure (must be positive). Values around 20 are plenty for
    *          a periodic continued fraction.
    * @return an estimate of the Markov constant, or NaN if this ConFrac is too short to measure.
    */
  def markovEstimate(n: Int): Double = {
    require(n > 0, s"markovEstimate: n must be positive: $n")
    val cs: Vector[Rational] = convergents.take(3 * n).toVector
    val reference: Rational = cs.last
    val qs = for {
      k <- n until math.min(2 * n, cs.length - 1)
      gap = (reference - cs(k)).abs
      if !gap.isZero
    } yield (gap * cs(k).d * cs(k).d).invert.toDouble
    qs.maxOption.getOrElse(Double.NaN)
  }

  /**
    * Method to get the coefficients.
    *
    * NOTE: this method is not tail-recursive but it will only recurse as deeply
    * as required by the number of elements which must be evaluated.
    *
    * @return a LazyList[Pair] which can never be empty.
    */
  lazy val coefficients: LazyList[Pair] = {
    def inner(_b: Long, a: Long, co: Option[CF]): LazyList[Pair] =
      Pair(_b, a) #:: {
        co match {
          case None => LazyList()
          case Some(cf) => inner(cf.c.b, cf.a, cf.c.tailOption)
        }
      }

    inner(b, 0, tailOption)
  }

  /**
    * Convert this ConFrac into a (lazy) list of coefficients.
    *
    * NOTE: currently, this does not support infinite ConFrac objects.
    * However, we don't currently use this method, other than in the Spec file.
    *
    * @return a lazy list of the coefficients, ending with x.
    */
  lazy val reverseCoefficients: LazyList[Pair] = {
    @tailrec def inner(r: LazyList[Pair], w: Option[CF]): LazyList[Pair] = w match {
      case Some(x) => inner(Pair(x.c.b, x.a) +: r, x.c.tailOption)
      case None => r
    }

    inner(LazyList(), co) :+ Pair(b)
  }

  /**
    * This method is solely for evaluating FINITE continued fractions.
    * You will throw a Stack exception if you attempt this with an infinite (continuous) fraction.
    *
    * @return the Rational equivalent of this finite continued fraction.
    */
  lazy val toRational: Rational = {
    def inner(w: LazyList[Pair]): Rational = w match {
      case LazyList() => Rational.zero
      case p #:: tail => p.a / (p.b + inner(tail))
    }

    val h #:: z = coefficients: @unchecked
    inner(z) + h.b
  }

  /**
    * This method is solely for evaluating continued fractions according to a numerical criterion (z).
    *
    * NOTE: this method is not tail-recursive.
    *
    * @return the Rational equivalent of this continued fraction.
    */
  def toRationalOption(z: Rational): Option[Rational] = co match {
    case Some(c) =>
      val r = z.invert / (c.c.b + c.a)
      if (r.compare(Rational.one) > 0) c.c.toRationalOption(r.invert * c.a) match {
        case Some(cc) => Some(cc.invert * c.a + c.c.b)
        case None => None
      }
      else Some(c.c.b)
    case None => None
  }

  /**
    * Method to convert this ConFrac to an (optional) Rational, according to the epsilon value.
    *
    * The result is the first convergent whose error bound is less than epsilon, so the error of
    * the result really is less than epsilon (subject to the straddling caveat on `errorBounds`).
    *
    * Note that, if this ConFrac is finite and too short to achieve epsilon, the result is None.
    *
    * NOTE: for an infinite ConFrac which does not converge at all, this does not terminate. Every
    * such fraction defined in the companion objects does converge.
    *
    * @see ConFrac#errorBounds.
    * @param epsilon the desired tolerance from the ideal values.
    * @return either Some(r), where r approximates this ConFrac, or None if the tolerance value could not be achieved.
    */
  def toRational(epsilon: Double): Option[Rational] =
    convergents.zip(errorBounds).collectFirst { case (c, e) if e.toDouble < epsilon => c }

  /**
    * Method to convert this ConFrac to an (optional) Double, according to the epsilon value.
    *
    * @see ConFrac#toRational(Double).
    * @param epsilon the maximum allowable error.
    * @return an optional approximate value.
    */
  def toDouble(epsilon: Double): Option[Double] =
    toRational(epsilon).map(_.toDouble)

  def render(depth: Int): String = (depth, tailOption) match {
    case (0, _) | (_, None) => s"..."
    case (n, Some(x)) => s"$b + ${x.render(n - 1)}"
  }

  def renderConvergents(length: Int): String = convergents.take(length).toList.mkString("", ", ", ", ...")

  override lazy val toString: String = render(5)

}

/**
  * Companion object for ConFrac.
  *
  * This object defines an apply method which takes a LazyList of Pairs and returns a ConFrac.
  * This object defines a "simple" method which takes a LazyList of Int and returns a ConFrac.
  *
  * In addition, several ConFrac objects are defined, one each for pi, e, phi, and sqrt(19).
  *
  */
object ConFrac {
  /**
    * Method to construct a General ConFrac from a lazy list of Pair elements.
    *
    * @param ps a lazy list of Pairs.
    * @return a ConFrac where the a and b coefficients derive from successive Pairs.
    */
  def apply(ps: LazyList[Pair]): ConFrac = ps match {
    case p #:: LazyList() =>
      new ConFrac(p.b, None)
    case p #:: tail =>
      new ConFrac(p.b, Some(CF(p.a, ConFrac(tail))))
  }

  /**
    * Method to construct a Simple ConFrac from a lazy list of Int elements.
    *
    * @param xs a lazy list of Ints.
    * @return a ConFrac where all the "a" coefficients (the ones on top) are 1.
    */
  def simple(xs: LazyList[Long]): ConFrac =
    ConFrac(Pair.zip(xs, LazyList.continually(1L)))

  /**
    * Utility method to construct a LazyList[Long] of increasing values, starting at m.
    *
    * @param n the starting value (an Int).
    * @return a LazyList[Long] whose first value is n as a Long.
    */
  def LongLazyListFrom(n: Int): LazyList[Long] =
    LazyList.from(n).map(_.toLong)

  /**
    * Method to evaluate a ConFrac until either it encounters a None for the tailOption (in which case an exception is thrown);
    * or the value of z fails the predicate.
    *
    * @param predicate the predicate which evaluates a Rational.
    * @param cf        a ConFrac.
    * @param r         a Rational.
    * @return a newly constructed ConFrac.
    * @note Throws ConFracException if the predicate never fails (typically implies that cf is too short for the required precision).
    */
  private def innerTakeWhile(predicate: Rational => Boolean, cf: ConFrac, r: Rational): ConFrac =
    cf.tailOption match {
      case None =>
        throw ConFracException("predicate is never fails")
      case Some(c) =>
        val z = r.invert * c.a + cf.b
        if (predicate(z)) new ConFrac(cf.b, Some(CF(c.a, innerTakeWhile(predicate, c.c, z))))
        else new ConFrac(cf.b, None)
    }

  /**
    * Unapply method for ConFrac.
    *
    * @param x any object.
    * @return Some((Long), Option[CF]) is x is a ConFrac, otherwise, None.
    */
  def unapply(x: Any): Option[(Long, Option[CF])] = x match {
    case c: ConFrac =>
      Some(c.b, c.tailOption)
    case _ =>
      None
  }

  /**
    * CONSIDER most if not all of the following definitions should be in the Spec file (they are duplicated in ContinuousFraction). (#292)
    */
//  private val lFib: LazyList[Long] =
//    1L #:: lFib.scanLeft(1L)(_ + _)

  /**
    * A LazyList of Long values representing an infinite sequence where each value is `1L`.
    * This sequence is continually repeated and is lazily evaluated.
    */
  private val lPhi: LazyList[Long] =
    LazyList.continually(1L)

  /**
    * A lazy list that generates Euler's number continued fraction representation.
    *
    * The sequence starts with 2L and continues by iterating over nested sequences
    * of Long values, which are flattened into a single LazyList of Long.
    * Each iteration generates a sequence of three values: x, y + 2, and z,
    * where x, y, and z are elements from the previous sequence.
    */
  private val lE: LazyList[Long] =
    2L #:: LazyList.iterate(Seq(1L, 2, 1)) { case Seq(x, y, z) => Seq(x, y + 2, z) }.flatten

  /**
    * Continued Fraction for Pi from the sequence [[https://oeis.org/A001203]].
    * NOTE: there is no repeating sequence.
    */
  val lPi: LazyList[Long] =
    LazyList(3L, 7, 15, 1, 292, 1, 1, 1, 2, 1, 3, 1, 14, 2, 1, 1, 2, 2, 2, 2, 1, 84, 2, 1, 1, 15, 3, 13, 1, 4, 2, 6, 6, 99, 1, 2, 2, 6, 3, 5, 1, 1, 6, 8, 1, 7, 1, 2, 3, 7, 1, 2, 1, 1, 12, 1, 1, 1, 3, 1, 1, 8, 1, 1, 2, 1, 6, 1, 1, 5, 2, 2, 3, 1, 2, 4, 4, 16, 1, 161, 45, 1, 22, 1, 2, 2, 1, 4, 1, 2, 24, 1, 2, 1, 3, 1, 2, 1)

  /**
    * A LazyList representing the continued fraction coefficients for the square root of 19.
    * The sequence is constructed with an initial term of 4 followed by a repeating cycle of [2, 1, 3, 1, 2, 8].
    */
  val lRoot19: LazyList[Long] =
    4L #:: LazyList.continually(Seq(2L, 1, 3, 1, 2, 8)).flatten

  /**
    * A LazyList of Long values starting with 1 and followed by a repeating pattern of values 1 and 2.
    *
    * This structure is formed by prepending the value 1 (`1L`) to a continuously generated LazyList
    * of alternating values 1 (`1L`) and 2 (`2`). The `LazyList.continually` creates an infinite sequence
    * of a given pattern, and the `.flatten` ensures the sequence elements are expanded into the resulting LazyList.
    *
    * The sequence is intended for generating elements of a continued fraction or a related numerical sequence.
    */
  val lRoot3: LazyList[Long] =
    1L #:: LazyList.continually(Seq(1L, 2)).flatten

  /**
    * A LazyList representing the continued fraction coefficients for the square root of 2.
    * The first element is 1, followed by a repeated sequence of 2.
    */
  val lRoot2: LazyList[Long] =
    1L #:: LazyList.continually(2L)

  /**
    * Represents the continued fraction expansion of the square root of 19 as a simple continued fraction.
    * It is constructed using the `ConFrac.simple` method with a predefined lazy list of coefficients (`lRoot19`).
    */
  val root19: ConFrac = ConFrac.simple(lRoot19)

  /**
    * A constant Continued Fraction representation of the square root of 2.
    *
    * Constructs a simple Continued Fraction (ConFrac) using a predefined
    * lazy list `lRoot2` representing the sequence of coefficients providing
    * the continued fraction expansion for the square root of 2.
    */
  val root2: ConFrac = ConFrac.simple(lRoot2)

  /**
    * A constant `ConFrac` representing the continued fraction approximation for the square root of 3.
    * Constructed as a simple continued fraction using a lazy list of integers.
    */
  val root3: ConFrac = ConFrac.simple(lRoot3)

  /**
    * Represents the golden ratio (φ) as a continued fraction.
    * This value is constructed using the `ConFrac.simple` method applied
    * to the predefined lazy list `lPhi`.
    */
  val phi: ConFrac = ConFrac.simple(lPhi)

  /**
    * A constant value representing the continued fraction for the mathematical constant *e*.
    * Defined using the `simple` construction method of the `ConFrac` class,
    * which produces a continued fraction with all "a" coefficients set to 1.
    */
  val E: ConFrac = ConFrac.simple(lE)

  /**
    * Represents a simplified continued fraction for Pi using the `simple` method of `ConFrac`.
    * Constructs a continued fraction where all the "a" coefficients (numerators) are 1,
    * utilizing the predefined lazy list `lPi`.
    */
  val PiSimple: ConFrac = ConFrac.simple(lPi)

}

/**
  * Scaled ConFrac.  The "value" of the ConFrac is "divided" by a.
  *
  * NOTE: this is deliberately a case class and not a trait (#293). It is a two-field carrier used
  * only within this file, and the laziness one might want a trait for is already provided by the
  * by-name `co` parameter of `ConFrac`.
  *
  * @param a the coefficient to apply to c`.
  * @param c a `ConFrac`.
  */
case class CF(a: Long, c: ConFrac) {
  def render(depth: Int): String = s"$a/{${c.render(depth)}}"
}

/**
  * A pair of coefficients.
  * The a value is always 1 in the case of a simple Continued Fraction.
  * The b value is always positive (except for the b which precedes a Continue Fraction, which may be negative).
  *
  * NOTE: deliberately NOT represented as a Rational (#294). The two values are independent
  * coefficients of a generalized continued fraction, not the numerator and denominator of a ratio,
  * so a Rational would assert a relationship that is not there and would reduce by any common
  * factor. Use `toRational` on the rare occasion the ratio itself is wanted.
  *
  * @param b the `b` value.
  * @param a the `a` value.
  */
case class Pair(b: Long, a: Long) {
  /**
    * This method returns a Rational defined as a divided by b.
    * It isn't really useful generally when evaluating continued fractions because we never really need this result
    *
    * @return a/b as a Rational.
    */
  lazy val toRational: Rational = Rational(a, b)
}

/**
  * Companion object for constructing and operating on Pair objects.
  */
object Pair {
  /**
    * Method to construct a Pair from a single Long value (useful for simple continued fractions).
    *
    * @param b the coefficient.
    * @return a Pair of form Pair(b, 1)
    */
  def apply(b: Long): Pair = Pair(b, 1)

  /**
    * Utility method to convert a List[Long] to a List[Pair].
    *
    * @param xs a list of Longs.
    * @return a list of Pairs.
    */
  def list(xs: List[Long]): List[Pair] = xs map (Pair(_))

  /**
    * Method to zip together two LazyLists of Long such that the result is a LazyList of Pair.
    *
    * @param bs the `b` coefficients (according to the figure on [[https://en.wikipedia.org/wiki/Continued_fraction Wikipedia article]] describing Generalized ContinuedFraction).
    * @param as the `a` coefficients (according to the figure on [[https://en.wikipedia.org/wiki/Continued_fraction Wikipedia article]] describing Generalized ContinuedFraction).
    * @return a `LazyList` of `Long`s.
    */
  def zip(bs: LazyList[Long], as: LazyList[Long]): LazyList[Pair] = bs zip as map (t => Pair(t._1, t._2))
}

/**
  * This trait is, essentially, a subset of IterableOnce.
  */
trait Takeable {

  /**
    * Method to convert an infinite continued fraction into a finite continued fraction.
    *
    * @param n the number of elements to take.
    * @return a Takeable which starts out the same as this, but after n elements, the tail (co) will be None.
    */
  def take(n: Int): Takeable

  /**
    * Method to convert an infinite continued fraction into a finite continued fraction.
    *
    * @param p the predicate which operates on the current rational approximation, such that,
    *          as long as true is returned, we continue to take elements.
    * @return a Takeable which starts out the same as this but,
    *         once the predicate has failed on this, the tail (co) will be None.
    */
  def takeWhile(p: Rational => Boolean): Takeable
}

/**
  * A trait representing an entity that can be evaluated for an approximate double value.
  */
trait Evaluatable {
  /**
    * Evaluate this Evaluatable object as a Double such that the absolute error between the true value and the result
    * is less than epsilon.
    *
    * @param epsilon the maximum allowable error.
    * @return an optional approximate value.
    */
  def toDouble(epsilon: Double): Option[Double]
}

/**
  * The `Approximate` trait provides a mechanism to compute approximate representations of values of type `X` as `Double`.
  * Implementations of this trait define how to compute this approximation while adhering to a specified maximum allowable error.
  *
  * This is particularly useful for applications where an approximation with controlled precision is sufficient and can improve performance.
  *
  * It operates based on an implicit `epsilon` value, which determines the acceptable error tolerance between the true value and the approximate result.
  *
  * @tparam X The type of the input object to be approximated.
  */
trait Approximate[X] {
  /**
    * Evaluate this Approximatable object as a Double such that the absolute error between the true value and the result
    * is less than epsilon.
    *
    * @param x       the X value.
    * @param epsilon the maximum allowable error.
    * @return the approximate value.
    */
  def toDouble(x: X)(implicit epsilon: Double): Double
}

/**
  * Represents an exception that is specifically thrown in the context of
  * continued fraction computations or related operations.
  *
  * @constructor Creates a new instance of ConFracException with the
  *              provided error message.
  * @param str The error message associated with this exception.
  */
case class ConFracException(str: String) extends RuntimeException(str)