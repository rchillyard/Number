// This is an example of creating a Taylor series for a function (sine)
// about a particular a (0)
// We then evaluate the series at x = π/100 and compare with the math function value for the same x value.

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
// DERIVED: they differ by about x³/6 = 5.2E-6, far outside the estimate's fuzz of 2.6E-10.
val probablyTheSame = estimatedSineX.get.doSubtract(x).isProbablyZero(0.25)

val mathSineX = FuzzyNumber.sin(x)
// Now get the difference between estimatedSineX and math.sin(x). This should be true.
// NOTE the parameter of isProbablyZero is the probability of falling outside the interval, so a
// smaller value is looser: 0.9 would allow only about 0.13σ, and 0.1 allows about 1.6σ.
// The estimate's fuzz is the first term the sum leaves out, x⁵/120 = 2.55E-10 (Wolfram),
// and sin x (Wolfram: 0.031410759078128294) lies about that far from it, at 1σ.
val probablyTheSame2 = estimatedSineX.get.doSubtract(mathSineX).isProbablyZero(0.1)

