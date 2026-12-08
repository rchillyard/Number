/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

/**
  * The quantities that IEEE 754 binary64 fixes, and nothing else.
  *
  * Every value here is a FACT about the format: it follows from the standard and from the 53-bit
  * significand, and no choice of this library's can move it. That is the whole point of the
  * object. This library's own choices -- what relative error to assume for a `Double` of unknown
  * provenance, below what fuzz to stop stating a figure, which rule to apply to a pair of operands
  * -- live in `Fuzziness`, where the policy is, and are named there as choices (#744).
  *
  * Reading the two groups off one list is how `Fuzziness.doublePrecisionFloor` came to be written
  * as `DoublePrecisionTolerance * 2` under a comment saying `≈ 4.4E-16`: the comment described a
  * fact (two ULPs, `UnitRoundoff * 4`) and the expression reached for a choice (1.6E-16), and the
  * two differed by 39% for nine months without anything failing (#743).
  *
  * NOTE every quantity here that is a ratio says so in its scaladoc AND in its type: the two
  * tolerances are `RelativeTolerance`, declared in `Precision`, so neither can be compared with
  * an absolute magnitude without an explicit conversion through a value. Until #744's step 3 they
  * were all `Double` and the distinction was prose; #361 was what that cost.
  *
  * References:
  * (1) IEEE 754-2019, clause 3.3 (binary64: 53-bit significand, emin -1022, emax 1023)
  * (2) https://en.wikipedia.org/wiki/Double-precision_floating-point_format
  * (3) Higham, *Accuracy and Stability of Numerical Algorithms*, 2nd ed., section 2.2
  */
object IEEE754 {

  /**
    * The unit roundoff, u = 2^-53 = 1.1102230246251565E-16.
    *
    * This is the standard model of floating-point arithmetic: for round-to-nearest and any of
    * `+`, `-`, `*`, `/` and `sqrt`, the computed result satisfies `fl(x op y) = (x op y)(1 + δ)`
    * with `|δ| ≤ u`. It is the bound on ONE correctly rounded operation, and it is the unit in
    * which a `DyadicOperation` states its own contribution to a result's fuzz (#702).
    *
    * RELATIVE: a dimensionless ratio, not a magnitude in the units of any value.
    */
  val UnitRoundoff: RelativeTolerance = RelativeTolerance(math.pow(2, -53))

  /**
    * The machine epsilon, ε = 2^-52 = 2.220446049250313E-16, which is `Math.ulp(1.0)`.
    *
    * This is the gap between 1.0 and the next representable `Double`, and so exactly twice the
    * unit roundoff. The two are routinely conflated, which is why both are named here: ε is a
    * SPACING and u is the ROUNDING BOUND. The relative ULP of a `Double` runs from u at the top
    * of a binade to ε at the bottom, which is the band `Fuzziness.AssumedRelativeUlp` picks a
    * single value out of.
    *
    * RELATIVE.
    */
  val MachineEpsilon: RelativeTolerance = RelativeTolerance(math.pow(2, -52))

  /**
    * The decimal digits needed to round-trip a binary64 through decimal and back: 17.
    *
    * Printing a `Double` to this many significant digits and reading it back recovers the same
    * `Double`, for every finite `Double`. It is the test `algebra.eager.Real.render` applies to
    * decide that a `Rational` holds more than a `Double` could carry, and so that the value is
    * worth stating from the `Rational` rather than through a `Double` (#689).
    *
    * A COUNT of digits, neither absolute nor relative.
    */
  val SignificantDecimalDigits: Int = 17

  /**
    * The decimal digits that survive the round trip the other way: 15.
    *
    * A decimal written to this many significant digits, converted to a `Double` and printed back,
    * comes out unchanged. Between 15 and 17 lies the band in which two distinct decimals can share
    * one `Double`, which is why the two counts are both worth naming and are not interchangeable.
    *
    * A COUNT of digits.
    */
  val GuaranteedDecimalDigits: Int = 15
}
