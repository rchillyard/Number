/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Fuzz, Fuzziness, HasValue, PureNumber}
import com.phasmidsoftware.number.core.inner.Notation
import com.phasmidsoftware.number.core.inner.HasValue.DoubleHasValue

import scala.Option.when
import scala.util.{Failure, Success, Try}

/**
  * A trait representing a mathematical series, where terms can be computed
  * and evaluated up to a certain level of precision or number of terms.
  *
  * CONSIDER extending some trait like HasValue, NumberLike, Numerical, Evaluatable, or Fuzz... (#373)
  *
  * @tparam X the type of the series terms
  */
trait Series[X] {

  /**
    * Evaluates the series to a result of type X, stopping when the increment is below
    * the specified precision epsilon.
    *
    * @param epsilon the desired precision level for the evaluation; the computation halts
    *                when the improvement between terms drops below this value
    * @return a Try containing the result of the evaluation if successful, or a Failure
    *         if the series could not be evaluated
    */
  def evaluateToTolerance(epsilon: Double): Try[X]

  /**
    * Evaluates the series up to a specified number of terms if provided.
    *
    * @param maybeN an optional parameter specifying the maximum number of terms to evaluate;
    *               if None, the evaluation uses all available terms
    * @return an Option containing the evaluation result of the series, or None if the evaluation cannot be performed
    */
  def evaluate(maybeN: Option[Int]): Option[X]

  /**
    * Retrieves the sequence of terms in the series.
    * NOTE that the sequence may be a `List` or a `LazyList` or something else.
    *
    * @return a sequence of terms of type X, representing the elements of the series
    */
  def terms: Seq[X]

  /**
    * Computes the nth term of the series.
    *
    * @param n the index of the term to compute, where the index starts from 0
    * @return an `Option` containing the computed term of type `X` if it exists,
    *         or `None` if the term cannot be computed
    */
  def term(n: Int): Option[X]

  /**
    * Retrieves the total number of terms available in the series, if defined.
    *
    * @return an Option containing the number of terms in the series, or None if the number is undefined
    */
  def nTerms: Option[Int]

  /**
    * Generates a string representation of the series, including up to a specified number of terms.
    * The output is formatted as "Series: (n terms) x1, x2, ..., xn,".
    *
    * @param n the number of terms to include in the rendered representation of the series
    * @return a string that represents the series with up to `n` terms
    */
  def render(n: Int): String = {
    val sb = new StringBuilder().append("Series: ")
    nTerms.foreach(n => sb.append(s"($n terms) "))
    terms.take(n).foreach(x => sb.append(s"$x, "))
    sb.append(Notation.Ellipsis)
    sb.toString()
  }
}

/**
  * Companion object for the `Series` class.
  */
object Series {
  /**
    * Composes a fuzziness value for the given input of type `X` wrapped in a `Try`.
    * The method calculates and adds fuzziness to the input using either the existing fuzziness 
    * or a default no-fuzz value, scaled by a given `ratio`.
    *
    * NOTE designed to be used to two evaluation methods that share same code. Not used at present.
    *
    * @param ratio  the ratio of epsilong / convergenceRate.
    * @param triedX a `Try` wrapping the input value of type `X` that may have associated fuzziness.
    * @return a `Try` wrapping a `Fuzz[X]` instance with composed fuzziness applied to the input value.
    */
  def composeFuzz[X: HasValue](ratio: Double)(triedX: Try[X]): Try[Fuzz[Double]] =
    triedX map {
      case f: Fuzz[X] @unchecked =>
        val r = summon[HasValue[X]].fromDouble(ratio)
        f.fuzz match {
          case Some(z) =>
            f.addFuzz(z.asInstanceOf[Fuzziness[X]].uncertainty(r))
          case None =>
            f.addFuzz(f.noFuzz.uncertainty(r))
        }
    }

  /**
    * Bounds the tail left behind when the first `nTaken` of `terms` were summed and the rest
    * discarded.
    *
    * The bound is asked of the `Convergence` in terms of where the truncation actually fell — the
    * index and magnitude of the FIRST OMITTED term — which is the information a single
    * `convergenceRate: Double` could not carry (#657). It is the first omitted term rather than
    * the last included one because that is where the tail begins, and because the last included
    * term may be zero: sine's Taylor series has a zero at every even index.
    *
    * @param convergence how fast the series converges.
    * @param terms       all the terms of the series.
    * @param nTaken      how many of them were included in the partial sum.
    * @param epsilon     the tolerance that stopped it, used if the series ran out of terms, in
    *                    which case there is no first omitted term to ask about.
    * @param magnitude   how to read the magnitude of a term.
    * @return a non-negative upper bound on the magnitude of the omitted tail.
    */
  def tailBound[X](convergence: Convergence, terms: Seq[X], nTaken: Int, epsilon: Double)(magnitude: X => Double): Double =
    terms.drop(nTaken).headOption match {
      case Some(x) =>
        convergence.tailBound(nTaken, magnitude(x))
      case None =>
        // NOTE a finite series, exhausted: there is no tail, but `epsilon` is what the caller asked
        // for and claiming zero uncertainty would overstate what truncating at all can promise.
        epsilon
    }

  /**
    * The interval the omitted tail is known to lie in, signed: see `Convergence.tailInterval`.
    *
    * @param convergence how fast the series converges.
    * @param terms       all the terms of the series.
    * @param nTaken      how many of them were included in the partial sum.
    * @param epsilon     the tolerance that stopped it, used if the series ran out of terms.
    * @param value       how to read the value of a term, with its sign.
    * @return the least and greatest values of the omitted tail.
    */
  def tailInterval[X](convergence: Convergence, terms: Seq[X], nTaken: Int, epsilon: Double)(value: X => Double): (Double, Double) =
    terms.drop(nTaken).headOption match {
      case Some(x) =>
        convergence.tailInterval(nTaken, value(x))
      case None =>
        (-epsilon, epsilon)
    }

  /**
    * The value of a term, with its sign, as the stopping test and the tail interval read it.
    *
    * NOTE a `FuzzyNumber` in a representation other than `PureNumber` is read as its value, not its
    * coefficient. `Numeric.toDouble` gives the coefficient, so a term of the sine series at 𝛑/100,
    * x⁵/120 = 2.55E-10, read as 8.1E-11, and was left out at a tolerance of 1E-10 (#1001).
    *
    * @param x a term.
    * @return its value as a `Double`.
    */
  def value[X: Numeric](x: X): Double = x match {
    case n: FuzzyNumber if n.rep != PureNumber =>
      n.scale(PureNumber).toNominalDouble getOrElse summon[Numeric[X]].toDouble(x)
    case _ =>
      summon[Numeric[X]].toDouble(x)
  }

  /**
    * Adds the omitted tail, known to lie in `interval`, to a partial sum `x`.
    *
    * The tail is a hard limit, not a random error, so it is a Box. Its centre is the midpoint of the
    * interval, which for a tail of known sign is well away from zero: centring the Box on the partial
    * sum would put the true sum at its edge (#860). A `FuzzyNumber` is moved to that midpoint; any
    * other `Fuzz` keeps its value and takes a Box wide enough to cover the whole interval.
    *
    * @param interval the least and greatest values of the omitted tail.
    * @param x        the partial sum.
    * @return the estimate of the whole sum, with the tail's uncertainty added.
    */
  def addTail(interval: (Double, Double))(x: Fuzz[Double]): Fuzz[Double] = {
    val (low, high) = interval
    x match {
      case n: FuzzyNumber =>
        val mid = (low + high) / 2
        // NOTE the interval is in pure units, as `value` reads the terms, so the partial sum is taken
        // to its pure form first. The interval used to be in n's own units (sine's terms are multiples
        // of 𝛑), because the terms were read as their coefficients (#1001).
        val pure = n.scale(PureNumber)
        val moved = if (mid == 0) pure else pure doAdd FuzzyNumber(mid)
        moved.addFuzz(AbsoluteFuzz((high - low) / 2, Box))
      case f =>
        f.addFuzz(AbsoluteFuzz(math.max(-low, high), Box))
    }
  }

  /**
    * Adds the omitted tail to a partial sum, as `addTail` does, if the sum can carry uncertainty.
    *
    * A truncated sum is only an estimate, and the tail it leaves out can be far larger than the
    * tolerance that stopped it (for the Basel series at 1E-6 it is about 1E-3), so an exact type
    * such as `Rational`, `Int` or `Double` cannot state the result honestly. Such a sum is refused
    * with a `SeriesException` that says so, rather than the bare `MatchError` it used to give (#1028).
    *
    * @param interval the least and greatest values of the omitted tail.
    * @param x        the partial sum.
    * @tparam X the type of the series' terms, which must be a `Fuzz[Double]`, such as `FuzzyNumber`.
    * @return `Success` of the whole sum with the tail's uncertainty added, or `Failure` if `X` is not a `Fuzz`.
    */
  def withTail[X](interval: (Double, Double))(x: X): Try[X] = x match {
    case f: Fuzz[Double] @unchecked =>
      Success(addTail(interval)(f).asInstanceOf[X])
    case _ =>
      Failure(SeriesException(s"evaluateToTolerance: the terms must be fuzzy (a Fuzz[Double] such as FuzzyNumber) so the truncated sum can carry the uncertainty of its omitted tail, but the sum is a ${x.getClass.getSimpleName}: $x"))
  }
}

/**
  * An exception thrown, or returned in a `Failure`, by a `Series`.
  *
  * @param str the message.
  */
case class SeriesException(str: String) extends Exception(str)

/**
  * Represents an abstract mathematical series, inheriting from the `Series` trait.
  * Provides methods for evaluating the series and accessing individual terms.
  * This class facilitates the representation and evaluation of a series where
  * terms are of type `X` and are subject to numerical operations.
  *
  * @tparam X The type of elements in the series, which must have a `Numeric` type-class instance.
  * @param terms A sequence representing the terms of the mathematical series.
  */
abstract class AbstractSeries[X: Numeric](terms: Seq[X]) extends Series[X] {

  /**
    * Evaluates the series by summing the terms until their absolute value falls below a given threshold.
    *
    * @param epsilon The threshold value for determining the cutoff in the series evaluation.
    *                Terms with an absolute value less than this will not be included.
    *
    * @return A `Try` containing the result of the series evaluation if successful, or an exception
    *         if the computation fails.
    *
    * @note `X` must be a `Fuzz[Double]`, such as `FuzzyNumber`: otherwise the result is a `Failure`
    *       of `SeriesException`. See `Series.withTail`.
    */
  def evaluateToTolerance(epsilon: Double): Try[X] = {
    val magnitude: X => Double = x => math.abs(Series.value(x))
    val taken = terms.takeWhile(x => magnitude(x) > epsilon)
    val interval = Series.tailInterval(convergence, terms, taken.length, epsilon)(Series.value(_))
    Try(taken.sum) flatMap Series.withTail(interval)
  }

  /**
    * The model of how fast this series converges, used to bound the error left behind by truncation.
    *
    * NOTE this used to be `convergenceRate: Double`, read as `epsilon / convergenceRate`. That form
    * is linear in `epsilon` and so can only describe a geometric series; see
    * [[Convergence]] and [[https://github.com/rchillyard/Number/issues/657 #657]].
    *
    * @return a `Convergence`.
    */
  def convergence: Convergence

  /**
    * Retrieves the term at the specified index from the series, if the index is valid.
    *
    * A valid index is non-negative and less than the total number of terms in the series, as defined by `nTerms`.
    *
    * @param i The index of the term to retrieve.
    * @return An `Option` containing the term at the given index if the index is valid, or `None` otherwise.
    */
  def term(i: Int): Option[X] =
    when(nTerms.forall(n => i >= 0 && i < n))(terms(i))

  /**
    * Evaluates the series by summing the specified number of terms or a default number of terms if not provided.
    * If any term cannot be evaluated, the method returns `None`.
    *
    * CONSIDER merge with the other implementation of this (#374)
    *
    * @param maybeN An optional integer specifying the number of terms to evaluate. If not provided, the default number of terms will be used.
    * @return An `Option[X]` containing the result of the summation if all terms are successfully evaluated, or `None` if any term evaluation fails.
    */
  def evaluate(maybeN: Option[Int] = None): Option[X] = {
    val xn = summon[Numeric[X]]
    maybeN.orElse(nTerms) flatMap {
      n =>
        val nTerms: Seq[X] = for {
          i <- 0 until n
          term <- term(i)
        } yield term
        Some(nTerms.sum(using xn))
    }
  }
}

/**
  * Represents an abstract mathematical series, inheriting from the `Series` trait.
  * Provides methods for evaluating the series and accessing individual terms.
  * This class facilitates the representation and evaluation of a series where
  * terms are of type `X` and are subject to numerical operations.
  *
  * @tparam X The type of elements in the series, which must have a `Numeric` type-class instance.
  * @param terms A sequence representing the terms of the mathematical series.
  */
abstract class AbstractInfiniteSeries[X: Numeric](terms: LazyList[X]) extends Series[X] {

  /**
    * Evaluates the series by summing the terms until their absolute value falls below a given threshold.
    *
    * @param epsilon The threshold value for determining the cutoff in the series evaluation.
    *                Terms with an absolute value less than this will not be included.
    *
    * @return A `Try` containing the result of the series evaluation if successful, or an exception
    *         if the computation fails.
    *
    * @note `X` must be a `Fuzz[Double]`, such as `FuzzyNumber`: otherwise the result is a `Failure`
    *       of `SeriesException`. See `Series.withTail`.
    */
  def evaluateToTolerance(epsilon: Double): Try[X] = {
    def absDouble(x: X) = math.abs(Series.value(x)(using xn))

    val isValid: X => Boolean = x => x == xn.zero || absDouble(x) > epsilon
    val taken = terms.takeWhile(isValid)
    val interval = Series.tailInterval(convergence, terms, taken.length, epsilon)(Series.value(_)(using xn))
    Try(taken.sum(using xn)) flatMap Series.withTail(interval)
  }

  /**
    * Creates a new series from a lazy list of terms, providing a representation of a mathematical series.
    * The terms of the series are derived from the elements of the provided `LazyList`.
    *
    * @param ys A `LazyList` of terms from which the series will be constructed.
    *           The terms must be of a numeric type, and a `Numeric` context bound is required
    *           for the type parameter `Y`.
    * @return A `Series[Y]`, representing the mathematical series defined by the input terms.
    */
  def unit[Y: Numeric](ys: LazyList[Y]): AbstractInfiniteSeries[Y]

  /**
    * Transforms the elements of the series using the provided function and returns a new series.
    *
    * @param f A function that maps each element of type `X` in the series to a new element of type `Y`.
    * @tparam Y The type of the elements in the resulting series, constrained by the `Numeric` type class.
    * @return A new series where each element is the result of applying the function `f` to the corresponding element in the original series.
    */
  def map[Y: Numeric](f: X => Y): AbstractInfiniteSeries[Y] = unit(terms map f)

  /**
    * The model of how fast this series converges, used to bound the error left behind by truncation.
    *
    * NOTE this used to be `convergenceRate: Double`, read as `epsilon / convergenceRate`. See
    * [[Convergence]] and [[https://github.com/rchillyard/Number/issues/657 #657]].
    *
    * @return a `Convergence`.
    */
  def convergence: Convergence

  /**
    * Retrieves the term at the specified index from the series, if the index is valid.
    *
    * A valid index is non-negative and less than the total number of terms in the series, as defined by `nTerms`.
    *
    * @param i The index of the term to retrieve.
    * @return An `Option` containing the term at the given index if the index is valid, or `None` otherwise.
    */
  def term(i: Int): Option[X] =
    when(nTerms.forall(n => i >= 0 && i < n))(terms(i))

  /**
    * Evaluates the series by summing the specified number of terms or a default number of terms if not provided.
    * If any term cannot be evaluated, the method returns `None`.
    *
    * @param maybeN An optional integer specifying the number of terms to evaluate. If not provided, the default number of terms will be used.
    * @return An `Option[X]` containing the result of the summation if all terms are successfully evaluated, or `None` if any term evaluation fails.
    */
  def evaluate(maybeN: Option[Int] = None): Option[X] = {
    maybeN.orElse(nTerms) flatMap {
      n =>
        val nTerms: Seq[X] = for {
          i <- 0 until n
          term <- term(i)
        } yield term
        Some(nTerms.sum(using xn))
    }
  }

  private val xn: Numeric[X] = summon[Numeric[X]]
}

/**
  * Represents a finite mathematical series with a fixed number of terms.
  *
  * This case class models a series consisting of a finite number of terms, which are stored in a list.
  * Each term in the series is of type `X`, constrained by an implicit `Numeric` type-class for numerical operations.
  *
  * @tparam X The type of the elements (terms) in the series, which must have an associated `Numeric` type-class.
  * @param terms A list of terms that make up the series.
  */
case class FiniteSeries[X: Numeric](terms: Seq[X]) extends AbstractSeries[X](terms) {
  /**
    * Calculates the number of terms in the series.
    *
    * This method returns the count of terms in the finite series as an optional integer.
    * If the series is empty, the result will still be wrapped in `Some`, indicating a count of `0`.
    *
    * @return An `Option[Int]` representing the number of terms in the series.
    */
  def nTerms: Option[Int] =
    Some(terms.length)

  /**
    * A finite series has no tail beyond its own terms, but `evaluateToTolerance` can still stop
    * early, so a bound is still wanted. `Geometric(1)` bounds the remainder by the last term
    * included, which is what the old `convergenceRate = 1` amounted to.
    *
    * CONSIDER a finite series knows its remaining terms exactly and could sum them rather than
    * bound them. (#657)
    *
    * @return a `Convergence`.
    */
  lazy val convergence: Convergence = Convergence.Geometric(1)
}

/**
  * Represents an infinite mathematical series where the terms are lazily evaluated.
  * This class extends the `AbstractSeries` class and serves as a concrete implementation
  * for series that are infinite in nature.
  *
  * @tparam X The type of elements in the series, which must have a `Numeric` type-class instance.
  * @param terms       A lazy sequence representing the terms of the infinite series.
  * @param convergence How fast the series converges, used to bound the truncation error. NOTE this
  *                    was a bare `Double` until 1.12.0; see [[Convergence]] and #657 for why a
  *                    single number could not say enough.
  */
case class InfiniteSeries[X: Numeric](terms: LazyList[X], convergence: Convergence) extends AbstractInfiniteSeries[X](terms) {
  /**
    * Retrieves the number of terms of the series, if defined.
    *
    * @return None.
    */
  def nTerms: Option[Int] = None

  /**
    * Creates a new series from a lazy list of terms, providing a representation of a mathematical series.
    * The terms of the series are derived from the elements of the provided `LazyList`.
    *
    * @param ys A `LazyList` of terms from which the series will be constructed.
    *           The terms must be of a numeric type, and a `Numeric` context bound is required
    *           for the type parameter `Y`.
    *
    * @return   A `Series[Y]`, representing the mathematical series defined by the input terms.
    */
  def unit[Y: Numeric](ys: LazyList[Y]): InfiniteSeries[Y] = copy(terms = ys)

  override def map[Y: Numeric](f: X => Y): InfiniteSeries[Y] = super.map(f).asInstanceOf[InfiniteSeries[Y]]
}
