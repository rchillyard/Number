/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core

import com.phasmidsoftware.number.core.inner.Fuzziness
import scala.util.Try

package object inner {

  // NOTE the double-precision quantities that used to live here are split in two by #744.
  // The FACTS about IEEE 754 binary64 -- the unit roundoff, the machine epsilon and the two
  // decimal digit counts -- are in `IEEE754`, which holds nothing this library chose. The CHOICES
  // -- what relative error to assume for a `Double` of unknown provenance, below what fuzz to stop
  // stating a figure, and the rule thresholds -- are in `Fuzziness`, where the policy they belong
  // to is. `DoublePrecisionTolerance` is `Fuzziness.AssumedRelativeUlp`, renamed to say that it is a
  // ratio. `MinimumStatableFuzz` became the absolute `Fuzziness.MinimumStatableAbsoluteFuzz`, which
  // #591 replaced by `Fuzziness.minimumStatableFuzzAt(value)` and #866 removed.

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
