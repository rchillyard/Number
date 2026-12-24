// FuzzinessWorksheet.sc

import com.phasmidsoftware.number.core.numerical.FuzzyNumber
// NOTE the `~` operator, `3.1415927 ~ 12`, was removed in 1.15.0 (#900, #910): write the uncertainty in the String.
import FuzzyNumber.NumberIsFractional.given
import com.phasmidsoftware.number.algebra.eager.Eager
import com.phasmidsoftware.number.expression.expr.Expression

val myPi = FuzzyNumber("3.1415927(12)")
myPi.render // Expect "3.1415927(12)"

val alpha = FuzzyNumber("0.0072973525693(11)")
alpha.render // Expect "0.0072973525693(11)"

(myPi * alpha).show // Expect "0.0229253096(88)": DERIVED 0.02292530956 ± 8.76E-9

val g: Expression = FuzzyNumber("9.81*")
val t: Expression = FuzzyNumber("16.5*")

(g * t).show // Expect "161.865±0.35%"

val gTsquared = g * t * t
gTsquared.show // Expect "2670.7725±0.66%": t is used twice, so its fuzz counts twice (#971). DERIVED 2·0.05/16.5 + 0.005/9.81 = 0.657%

val twoPi = FuzzyNumber.twoPi
val twoPiAllSquared = twoPi * twoPi
twoPiAllSquared.show

// The length of the pendulum that swings with period 16.5 seconds
(gTsquared / twoPiAllSquared).show // Expect "67.65145773485139±0.66%": (2π)² is exact to rounding

// Now, let's look at adding and subtracting two fuzzy numbers.
val alphaEstimate = FuzzyNumber("0.007297352569(65)")

val alphaError = alpha - alphaEstimate
alphaError.show // Expect "0(65)E-12" (#970)

// Can we reasonably say that our estimate is correct?
alphaError.isProbablyZero() // Expect true

// What about numbers that have Box-type fuzziness?
// proton-electron mass ratio
val ratio = FuzzyNumber(1836.15267343)
val ratioEstimate = FuzzyNumber(1836.1526734)

// This is supposed to generate a fuzzy number with Trapezoid-type fuzziness.
val ratioError = ratio - ratioEstimate
ratioError.show
ratioError.isProbablyZero()
