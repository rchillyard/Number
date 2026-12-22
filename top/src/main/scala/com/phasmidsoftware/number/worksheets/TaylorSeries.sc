// This is an example of creating a Taylor series for a function (sine)
// about a particular a (0)
// We then evaluate the series at x = π/100 and compare with the math function value for the same x value.

import com.phasmidsoftware.number.core.inner.AbsoluteFuzz
import com.phasmidsoftware.number.core.numerical.{FuzzyNumber, RealField, Series, TaylorSeries}
import scala.util.Try

// Create Taylor Series about a = 0
val a = FuzzyNumber.zeroR
val taylorSeries: TaylorSeries = TaylorSeries.createSine(a)

// Calculate the example x value (which is also the expected value of sin x)
val x: FuzzyNumber = FuzzyNumber.pi.divide(RealField(100)).asReal.get.x

// Evaluate the Taylor series at x, resulting in a Series.
val sineXseries: Series[FuzzyNumber] = taylorSeries.apply(x)

// Evaluate the series by summing all the elements whose absolute value is > 1E-8
val estimatedSineX: Try[FuzzyNumber] = sineXseries.evaluateToTolerance(1E-8)

// Get the difference between x and estimatedSineX.
// This is false, as it should be: sin x is close to x for a small x, but not that close.
// DERIVED: they differ by about x³/6 = 5.2E-6, far outside the estimate's fuzz of 1.3E-10.
val probablyTheSame = estimatedSineX.get.doSubtract(x).isProbablyZero(0.25)

val mathSineX = FuzzyNumber.sin(x)
// Now compare estimatedSineX with math.sin(x).
// The omitted tail of an alternating series lies between 0 and its first term, x⁵/120 = 2.55E-10
// (Wolfram), so the estimate is the partial sum plus half that term, with a Box of half-width
// 1.275E-10 (#860). The true tail is x⁵/120 - x⁷/5040 + ..., so sin x (Wolfram: 0.031410759078128294)
// lies inside the Box, 6.0E-15 short of its far edge. That is near the edge, so a probability test
// such as isProbablyZero calls it unlikely; the test that says what is known is containment.
val difference = estimatedSineX.get.doSubtract(mathSineX)
val sinXIsInTheBox = difference.fuzz.collect {
  case AbsoluteFuzz(halfWidth, _) => math.abs(difference.toNominalDouble.get) <= halfWidth
}.contains(true)
