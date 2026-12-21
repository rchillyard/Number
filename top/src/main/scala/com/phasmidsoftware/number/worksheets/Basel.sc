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

  val insignificantTerms = terms map (x => x.toDouble) dropWhile (x => x > tolerance) takeWhile (x => x > tolerance / 10000) to List

  val pi: Rational = significantTerms.sum * 6

  val error: Double = insignificantTerms.sum * 6

  val piSquared: FuzzyNumber = FuzzyNumber.create(Value.fromRational(pi), AbsoluteFuzz(error, Box))

  piSquared.sqrt
}
// The first error bound seems a little off... pi is between 3.08 and 3.14
// NOTE, actually we are using Box for the error which isn't accurate since all terms are positive.
// NOTE, too, that the bound misses pi at every tolerance below: insignificantTerms stops at tolerance/10000, so the rest of the tail is left out (#993).
calculatePiByBaselMethod(1E-3)

// This time, we get pi between 3.13969 and 3.14157 which is, again, a little off.
calculatePiByBaselMethod(1E-6)

// Don't try this at home! It's very slow
calculatePiByBaselMethod(1E-7)
