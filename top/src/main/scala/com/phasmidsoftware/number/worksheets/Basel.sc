/**
  * This worksheet illustrates the solution to the Basel problem -- approximation of pi.
  */

import com.phasmidsoftware.number.core.inner.{Rational, Value}
import com.phasmidsoftware.number.core.numerical.FuzzyNumber
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box}

def inverseSquare(x: Int): Rational = Rational.one / (x * x)

val terms: LazyList[Rational] = LazyList.from(1) map inverseSquare

def calculatePiByBaselMethod(tolerance: Double) = {
  val significantTerms = terms takeWhile (x => x.toDouble > tolerance) to List

  // The terms left out, the tail, are positive and decreasing, so the integral test bounds their sum
  // between 1/(n+1) and 1/n. A Box is the right shape for that interval: centred on its midpoint, of
  // half its width, it is certain to hold the true value (#993).
  val n = significantTerms.length
  val (low, high) = (Rational.one / (n + 1), Rational.one / n)

  val piSquared: Rational = (significantTerms.sum + (low + high) / 2) * 6

  val error: Double = ((high - low) / 2 * 6).toDouble

  FuzzyNumber.create(Value.fromRational(piSquared), AbsoluteFuzz(error, Box)).sqrt
}
// Each result is a Box that holds pi. Wolfram: with n = 31 terms, pi is between 3.1411215 and 3.1420841,
// and the estimate, Sqrt[6 (HarmonicNumber[31, 2] + (1/31 + 1/32)/2)], is 3.1416028.
calculatePiByBaselMethod(1E-3)

// n = 999: pi is between 3.1415922 and 3.1415931; the estimate is 3.1415926539.
calculatePiByBaselMethod(1E-6)

// n = 3162: the estimate is 3.14159265360, within 1E-11 of pi. It's slow: the sum is exact.
calculatePiByBaselMethod(1E-7)
