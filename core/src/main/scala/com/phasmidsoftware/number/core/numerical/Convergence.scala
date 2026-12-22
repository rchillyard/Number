/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

/**
  * A model of how fast a series converges, used to bound the error left behind when the series is
  * truncated.
  *
  * `Series.evaluateToTolerance(epsilon)` stops as soon as a **term** falls below `epsilon`, but the
  * error in the answer is the sum of **every omitted term**. Those are two different quantities, and
  * how they are related depends on the series. A `Convergence` is what carries that relation.
  *
  * This replaces a single `convergenceRate: Double`, which could not express it
  * ([[https://github.com/rchillyard/Number/issues/657 #657]]). That number was read as
  * `epsilon / convergenceRate`, which is linear in `epsilon` and so is only ever right for a
  * geometric series. For the Basel series the omitted tail goes as `√epsilon`, and the two curves
  * cross at exactly one tolerance — `1E-6` with `convergenceRate = 0.001` — which was the one
  * tolerance anybody had tested. One order either side of it the stated fuzz was wrong by a factor
  * of 3.2, and in both directions, so it was not even conservative.
  *
  * NOTE the bound is asked for in terms of the **first omitted** term, not the last included one.
  * That is the term the tail actually begins with, it is always non-zero and no larger than
  * `epsilon`, and it does not go wrong for a series with zeroes among its terms — the sine Taylor
  * series has a zero at every even index, so its last included term is quite often `0`.
  */
trait Convergence {
  /**
    * An upper bound on the magnitude of the sum of the term at `firstOmittedIndex` and all terms
    * after it.
    *
    * @param firstOmittedIndex the zero-based index of the first term NOT included in the partial
    *                          sum, which is therefore also the number of terms that were included.
    * @param firstOmittedTerm  the magnitude of that term; no greater than the `epsilon` that
    *                          stopped the evaluation.
    * @return a non-negative upper bound on the magnitude of the omitted tail.
    */
  def tailBound(firstOmittedIndex: Int, firstOmittedTerm: Double): Double

  /**
    * An interval that the sum of the omitted tail is known to lie in, signed.
    *
    * Where the model knows only a magnitude this is `(-bound, bound)`. Where it also knows the
    * tail's sign, the interval lies on one side of zero, and its midpoint is a better estimate of
    * the tail than zero is: `Series.evaluateToTolerance` adds that midpoint to the partial sum and
    * takes half the interval's width as a Box (#860).
    *
    * @param firstOmittedIndex the zero-based index of the first term NOT included in the partial sum.
    * @param firstOmittedTerm  the value of that term, with its sign.
    * @return the least and greatest values the omitted tail can have.
    */
  def tailInterval(firstOmittedIndex: Int, firstOmittedTerm: Double): (Double, Double) = {
    val bound = tailBound(firstOmittedIndex, math.abs(firstOmittedTerm))
    (-bound, bound)
  }
}

object Convergence {

  /**
    * The convergence of a series whose terms shrink by at least a constant ratio `r` each step.
    * The omitted tail is then `a(1 + r + r² + …)`, which is `a / (1 - r)`, where `a` is the first
    * omitted term.
    *
    * NOTE the model says nothing about the signs of the terms, so its `tailInterval` is symmetric.
    *
    * NOTE `rate` is a different way of writing `r`: `rate = (1 - r) / r`, so the bound is
    * `a * (1 + rate) / rate`. It is written this way because it is the same number that the old
    * `convergenceRate: Double` held, and because `a` is at most `epsilon`, this gives essentially
    * the same answer as the old `epsilon / convergenceRate` — within `rate` itself, which is
    * small. So `Geometric(0.01)` means today what `0.01` meant before, and the geometric series in
    * the library are unaffected by #657.
    *
    * @param rate `(1 - r) / r` for a series with ratio `r`; larger means faster convergence.
    */
  case class Geometric(rate: Double) extends Convergence {
    require(rate > 0, s"Convergence.Geometric: rate must be positive, not $rate")

    def tailBound(firstOmittedIndex: Int, firstOmittedTerm: Double): Double =
      math.abs(firstOmittedTerm) * (1 + rate) / rate
  }

  /**
    * The convergence of a p-series: terms behaving as `c / k^p` for some `p > 1`, indexed from
    * `k = 1`.
    *
    * If `j` terms were taken, the omitted tail is `Σ(k>j) c/k^p`, which is at most
    * `∫(j..∞) c·x^-p dx = c·j^(1-p)/(p-1)`. The first omitted term is `a = c/(j+1)^p`, so the
    * bound in terms of `a` is `a·(j+1)^p·j^(1-p)/(p-1)`.
    *
    * For the Basel series (`p = 2`) that is exactly `1/j`, which matches the measured truncation
    * error to within 0.05% at every tolerance from `1E-4` to `1E-8`.
    *
    * NOTE this is NOT a constant multiple of the omitted term: it grows with `j`, which is exactly
    * what a single `Double` could not say.
    *
    * @param p the exponent; must exceed 1, or the series does not converge.
    */
  case class PSeries(p: Double) extends Convergence {
    require(p > 1, s"Convergence.PSeries: p must exceed 1 for the series to converge, not $p")

    def tailBound(firstOmittedIndex: Int, firstOmittedTerm: Double): Double = {
      val j = firstOmittedIndex
      if (j < 1) math.abs(firstOmittedTerm) / (p - 1)
      else math.abs(firstOmittedTerm) * math.pow(j + 1, p) * math.pow(j, 1 - p) / (p - 1)
    }

    /**
      * Every term has the sign of `c`, so the tail has the sign of the first omitted term `a`. By the
      * integral test it is at least `∫(j+1..∞) c·x^-p dx = a·(j+1)/(p-1)`, and it is never less than
      * `a` itself; the upper end is `tailBound`. For the Basel series that is `1/(j+1)` to `1/j`.
      */
    override def tailInterval(firstOmittedIndex: Int, firstOmittedTerm: Double): (Double, Double) = {
      val a = math.abs(firstOmittedTerm)
      val upper = tailBound(firstOmittedIndex, a)
      val lower = math.min(upper, math.max(a, a * (firstOmittedIndex + 1) / (p - 1)))
      if (firstOmittedTerm >= 0) (lower, upper) else (-upper, -lower)
    }
  }

  /**
    * The convergence of a series whose terms alternate in sign and decrease in magnitude.
    *
    * By the alternating series estimation theorem the tail is no larger than its first term, so the
    * bound is that term and nothing more is needed. This is both rigorous and tight, and it is the
    * right model for the Taylor series of sine and cosine, whose terms fall away factorially —
    * far faster than any geometric model would credit.
    *
    * NOTE zeroes among the terms, as sine's Taylor series has at every even index, do not disturb
    * this: the first OMITTED term is the one that failed the tolerance test, so it is never one of
    * them.
    */
  case object Alternating extends Convergence {
    def tailBound(firstOmittedIndex: Int, firstOmittedTerm: Double): Double =
      math.abs(firstOmittedTerm)

    /**
      * The tail has the sign of its first term and is no larger: it lies between 0 and that term.
      */
    override def tailInterval(firstOmittedIndex: Int, firstOmittedTerm: Double): (Double, Double) =
      (math.min(0, firstOmittedTerm), math.max(0, firstOmittedTerm))
  }

  /**
    * The convergence of a series whose tail is bounded by an arbitrary function of where the
    * truncation fell, for series that are none of the above.
    *
    * @param f a function from the first omitted term's index and magnitude to a bound on the tail.
    */
  case class Bounded(f: (Int, Double) => Double) extends Convergence {
    def tailBound(firstOmittedIndex: Int, firstOmittedTerm: Double): Double =
      math.abs(f(firstOmittedIndex, firstOmittedTerm))
  }
}
