/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core

import com.phasmidsoftware.number.core.inner.Fuzziness
import scala.util.Try

package object inner {

  /**
    * This is the (approximate) error bound on double precision numbers.
    * Not all 64-bit floating point numbers will have this much error, and some might have a bit more.
    * The value of 2 to the power of -53 is 1.11E-16 (this is half of the "official value" because we represent
    * error bounds in the form of plus or minus the error).
    *
    * For more detail see:
    * (1) https://en.wikipedia.org/wiki/IEEE_754
    * (2) https://stackoverflow.com/questions/4317988/ieee-754-floating-point-precision-how-much-error-is-allowed
    * which quotes a slightly lower value in one particular case.
    * (3) http://cs.boisestate.edu/~alark/cs354/lectures/ieee754.pdf
    * (4) https://babbage.cs.qc.cuny.edu/IEEE-754.old/64bit.html
    * (5) http://www.h-schmidt.net/FloatConverter/IEEE754.html (single-precision converter)
    *
    * NOTE also: in IEEE 754 binary, pi is 400921fb54442d18
    * this is equivalent to:                             3.141592653589793
    * The true value is:                                 3.1415926535897932384626433...
    * Varying the lowest-order bit down by one gives us: 3.1415926535897927
    * Varying the lowest-order bit up by one gives us:   3.1415926535897936
    * Thus, the absolute d-p error tolerance for Pi should be: +- 0.0000000000000009, i.e. 5E-16
    * Thus, the relative d-p error tolerance for Pi should be: +- 1.6E-16
    */
  val DoublePrecisionTolerance: Double = 1.6E-16

  /**
    * The unit roundoff of IEEE 754 binary64, u = 2^-53 = 1.1102230246251565E-16.
    *
    * This is the standard model of floating-point arithmetic: for round-to-nearest and any of
    * `+`, `-`, `*`, `/` and `sqrt`, the computed result satisfies fl(x op y) = (x op y)(1 + δ)
    * with |δ| ≤ u. It is the bound on ONE correctly rounded operation, and it is the unit in
    * which a `DyadicOperation` states its own contribution to a result's fuzz (#702).
    *
    * NOTE it is NOT the same quantity as `DoublePrecisionTolerance` above, which is 1.6E-16 and
    * is one whole relative ULP, derived there from pi's last bit. The relative ULP of a Double
    * runs from 1.11E-16 to 2.22E-16 across a binade and the relative half-ULP from 5.55E-17 to
    * 1.11E-16, so u is the tight upper bound of the latter and 1.6E-16 is 1.44 times it. The
    * monadic operations are stated in multiples of `DoublePrecisionTolerance`, which is right for
    * them: a transcendental function is not correctly rounded and its error bound is an estimate
    * in the first place. The dyadic ones are exactly rounded and can say exactly what they cost.
    */
  val UnitRoundoff: Double = math.pow(2, -53)

  /**
    * The fuzz below which a `FuzzyNumber` stops stating its uncertainty and simply marks the value
    * with an asterisk. A fuzz is stated when it EXCEEDS this and marked when it does not.
    *
    * NOTE it is NOT the same quantity as either of its neighbours above, and the difference is the
    * reason it is a constant of its own rather than derived from one of them. Both of those are
    * RELATIVE -- dimensionless ratios, one whole relative ULP and the unit roundoff -- whereas this
    * is compared against `FuzzyNumber.absoluteWiggle`, a half-width in the units of the value
    * itself. Their being within a factor of two of each other is a coincidence of magnitude, not a
    * relationship: substituting `DoublePrecisionTolerance` here would move the boundary for no
    * stated reason and change which numbers get a mark instead of a figure.
    *
    * This lived as a bare `1E-16` inside `FuzzyNumber.render` until #689, when `algebra.eager.Real.render` grew a
    * branch that has to agree with it: `algebra.eager.Real` serves the marked case itself, from its `Rational`,
    * so that a value known to fifty places shows fifty rather than a `Double`'s sixteen. Two copies
    * of a boundary are two boundaries, so there is now one.
    *
    * CONSIDER that the paragraph above has to be prose because the three constants are all plain
    * `Double`s, so nothing stops one being compared against another. #744 proposes separating the
    * IEEE 754 facts from this library's choices and giving absolute and relative quantities types
    * that cannot be confused, which would make this NOTE unnecessary rather than merely correct.
    */
  val MinimumStatableFuzz: Double = 1E-16

  /**
    * This is the type of the nominalValue parameter of a GeneralNumber.
    * CONSIDER redefining this as a class rather than as a type alias. (#285)
    *
    * There is a companion object to this type in module Value.scala.
    */
  type Value = Either[Either[Option[Double], Rational], Int]

  /**
    * Represents an intermediate numerical form, consisting of:
    * - A `Value`, representing the numerical component.
    * - A `Representation`, providing the contextual framework for interpretation (e.g., units, dimensions, basis of representation).
    * - An optional `Fuzziness[Double]`, describing any associated uncertainty or imprecision.
    *
    * This type is used throughout various computations and transformations to encapsulate numeric quantities,
    * their interpretive representations, and any associated tolerance or fuzziness.
    */
  type ProtoNumber = (Value, Representation, Option[Fuzziness[Double]])

  /**
    * Type alias for the dyadic functions, a tuple of three functions, corresponding to the functions for Int, Rational and Double representations.
    */
  type DyadicFunctions = ((Int, Int) => Try[Int], (Rational, Rational) => Try[Rational], (Double, Double) => Try[Double])

  /**
    * Type alias for the monadic functions, a tuple of three functions, corresponding to the functions for Int, Rational and Double representations.
    */
  type MonadicFunctions = (Int => Try[Int], Rational => Try[Rational], Double => Try[Double])

  /**
    * Type alias for the Boolean query functions.
    */
  type BooleanQueryFunctions = QueryFunctions[Boolean]

  /**
    * Type alias for the Int query functions.
    */
  type IntQueryFunctions = QueryFunctions[Int]

}
