/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

/**
  * Two kinds of quantity that were both `Double` until #744, and could therefore be compared with
  * each other although the comparison means nothing.
  *
  * A `RelativeTolerance` is a dimensionless RATIO: `IEEE754.UnitRoundoff`, `IEEE754.MachineEpsilon`,
  * `Fuzziness.AssumedRelativeUlp`, and the `tolerance` of a `RelativeFuzz`. An `AbsoluteMagnitude`
  * is a half-width in the UNITS OF THE VALUE it describes: the `magnitude` of an `AbsoluteFuzz`,
  * and whatever `Fuzziness.precisionFloorAt(value)` or `Fuzziness.minimumStatableFuzzAt(value)`
  * returns -- which are functions and not constants precisely because the units are the value's.
  *
  * Neither is convertible to the other on its own. The conversion needs the value, because that is
  * what carries the units: an absolute half-width of 5E-16 is a relative 2.5E-16 at 2.0 and a
  * relative 5E-18 at 100. `at` and `relativeTo` are the two directions, and both name the value
  * they go through, so that a conversion cannot be written without saying what it is relative TO.
  *
  * **This is not a style preference.** `NumberLike.asJavaNumber` compared a wiggle of unknown
  * dimension against a relative tolerance for years under a TODO (#361), and
  * `Fuzziness.doublePrecisionFloor` was written as `DoublePrecisionTolerance * 2` -- a relative
  * quantity used as an absolute gate -- for nine months, 39% away from the value its own comment
  * claimed, with nothing failing (#743). Both are comparisons that a type can refuse and a reader
  * evidently does not.
  *
  * NOTE deliberately NOT given arithmetic beyond scaling by a plain number. Adding two relative
  * tolerances is meaningful only for independent perturbations in quadrature, which is
  * `Fuzziness`'s business and not an operator's; and adding an absolute to a relative is the
  * error this file exists to prevent.
  */
opaque type RelativeTolerance = Double

object RelativeTolerance {

  /**
    * Wrap a `Double` as a relative tolerance. The caller is asserting that it is a ratio.
    */
  def apply(x: Double): RelativeTolerance = x

  /**
    * Zero relative tolerance: an exactly known value.
    */
  val zero: RelativeTolerance = 0.0

  given Ordering[RelativeTolerance] = Ordering.Double.TotalOrdering

  extension (r: RelativeTolerance) {
    /**
      * The underlying ratio. Needed wherever a `Double` must be handed on, and deliberately
      * explicit, so that the point at which the type stops guarding is visible.
      */
    def toDouble: Double = r

    /**
      * This tolerance expressed as a half-width at the given value, which is what carries the units.
      *
      * @param value the value the tolerance is relative to.
      * @return the equivalent absolute magnitude.
      */
    def at(value: Double): AbsoluteMagnitude = AbsoluteMagnitude(r * math.abs(value))

    def *(n: Double): RelativeTolerance = r * n

    def <(that: RelativeTolerance): Boolean = r < that
    def <=(that: RelativeTolerance): Boolean = r <= that
    def >(that: RelativeTolerance): Boolean = r > that
    def >=(that: RelativeTolerance): Boolean = r >= that
  }
}

/**
  * The one thing `RelativeTolerance` and `AbsoluteMagnitude` have in common: each is a
  * non-negative `Double` on which the fuzz rules can be stated.
  *
  * It exists so that `Fuzziness.applyRules` can be written ONCE and still be dimension-safe. That
  * method used to take two bare `Double`s, which is how two of its four call sites came to pass
  * relative tolerances into a gate measured in absolute units without anything noticing; now each
  * caller supplies its own floor, in its own dimension, and the two cannot be mixed up.
  *
  * NOTE `fromDouble` is the escape hatch and is deliberately on the typeclass rather than in
  * ordinary use: the rules compute in `Double` because quadrature and ratios are arithmetic on
  * plain numbers, and the dimension is a property of the ENDS of that computation, not its middle.
  */
trait Dimensioned[A] {
  def toDouble(a: A): Double

  def fromDouble(x: Double): A
}

object Dimensioned {
  given Dimensioned[RelativeTolerance] with {
    def toDouble(a: RelativeTolerance): Double = a.toDouble

    def fromDouble(x: Double): RelativeTolerance = RelativeTolerance(x)
  }

  given Dimensioned[AbsoluteMagnitude] with {
    def toDouble(a: AbsoluteMagnitude): Double = a.toDouble

    def fromDouble(x: Double): AbsoluteMagnitude = AbsoluteMagnitude(x)
  }
}

/**
  * A half-width in the units of the value it describes. See `RelativeTolerance` for the whole story.
  */
opaque type AbsoluteMagnitude = Double

object AbsoluteMagnitude {

  /**
    * Wrap a `Double` as an absolute magnitude. The caller is asserting that it is in the units of
    * some value.
    */
  def apply(x: Double): AbsoluteMagnitude = x

  /**
    * Zero absolute magnitude: an exactly known value.
    */
  val zero: AbsoluteMagnitude = 0.0

  given Ordering[AbsoluteMagnitude] = Ordering.Double.TotalOrdering

  extension (m: AbsoluteMagnitude) {
    /**
      * The underlying half-width. Deliberately explicit, as for `RelativeTolerance.toDouble`.
      */
    def toDouble: Double = m

    /**
      * This magnitude expressed as a ratio at the given value.
      *
      * `None` at zero, and that is not a technicality: no half-width is a meaningful proportion of
      * nothing, so a relative fuzz on an exact zero does not exist. `RelativeFuzz.absolute` has
      * always been total in the other direction and this one has always been partial;
      * the types say so now.
      *
      * @param value the value the magnitude belongs to.
      * @return the equivalent relative tolerance, or `None` if the value is zero.
      */
    def relativeTo(value: Double): Option[RelativeTolerance] =
      if (value != 0) Some(RelativeTolerance(m / math.abs(value))) else None

    def *(n: Double): AbsoluteMagnitude = m * n

    def <(that: AbsoluteMagnitude): Boolean = m < that
    def <=(that: AbsoluteMagnitude): Boolean = m <= that
    def >(that: AbsoluteMagnitude): Boolean = m > that
    def >=(that: AbsoluteMagnitude): Boolean = m >= that
  }
}
