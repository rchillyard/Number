/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.DoublePrecisionTolerance
import com.phasmidsoftware.number.core.inner.{PureNumber, Representation, Value}

/**
  * Trait to define the behavior of things that are number-like.
  *
  * CONSIDER extending Ordered[NumberLike] (#359)
  */
trait NumberLike {

  /**
    * Method to determine what `Representation`, if there is such, this `NumberLike` object is based on.
    * Unlike context, a `None` result is not permissive.
    *
    * @return an optional `Representation`.
    */
  def maybeRep: Option[Representation]

  /**
    * Deprecated: use `maybeRep` instead (renamed in version 1.11.0).
    */
  @deprecated("Use maybeRep", since = "1.11.0")
  def maybeFactor: Option[Representation] = maybeRep

  /**
    * Method to determine if this NumberLike object is exact.
    * For instance, Number.pi is exact, although if you converted it into a PureNumber, it would no longer be exact.
    *
    * @return true if this NumberLike object is exact in the context of No representation, else false.
    */
  def isExact: Boolean

  /**
    * Method to represent this `NumberLike` object as an optional Number.
    * The result will be defined if:
    * (1) we do not lose precision and
    * (2) this object is not complex.
    *
    * NOTE: to force this as a Number, use convertToNumber in the companion Object.
    *
    * CONSIDER redefining this as Option[Field] or Option[Real]. (#360)
    *
    * NOTE: this one declaration is what ties `core.inner` to `core.numerical`. `Rational`
    * extends `NumberLike`, so it must see `Number`, and that is the whole of the permanent
    * `{core.inner, core.numerical}` cycle (#631). Whatever #360 decides, it should be decided
    * on what `asNumber` ought to return; the layering is a consequence, not an argument.
    *
    * @return a Some(x) if this is a Number; otherwise return None.
    */
  def asNumber: Option[Number]

  /**
    * Converts this `NumberLike` object into an optional `java.lang.Number` provided that the conversion can be
    * performed without loss of precision.
    *
    * The method determines whether the current `NumberLike` object can be represented as a `java.lang.Number`
    * by leveraging the `asNumber` method and further evaluating certain conditions:
    * - If the `NumberLike` object is an `ExactNumber` and its representation is `PureNumber`, the result
    * is converted using `Value.asJavaNumber`.
    * - If the `NumberLike` object is a `FuzzyNumber` with a `wiggle` value below a specified tolerance,
    * the result is also converted using `Value.asJavaNumber`.
    * - In all other cases, `None` is returned.
    *
    * @return an optional `java.lang.Number` representation of this object. The result is `Some(java.lang.Number)`
    *         if the conversion is successful under the stated conditions; otherwise, `None`.
    */
  def asJavaNumber: Option[java.lang.Number] =
    asNumber match {
      case Some(ExactNumber(x, PureNumber)) =>
        Value.asJavaNumber(x)
      // TODO This is not a good test: it needs to ensure that z is relative (#361)
      case Some(FuzzyNumber(x, PureNumber, Some(z))) if z.wiggle() < DoublePrecisionTolerance =>
        Value.asJavaNumber(x)
      case _ => None
    }

  /**
    * Method to render this NumberLike in a presentable manner.
    *
    * @return a String
    */
  def render: String

  /**
    * Method to show this NumberLike in a human-friendly manner.
    * Subclasses may override for prettier output (vulgar fractions, dropped trailing zeros, etc.).
    * The default falls back to render.
    *
    * @return a String
    */
  def show: String = render

  /**
    * Method to determine the NumberSet, if any, to which this NumberLike object belongs.
    * NOTE that we don't yet support H, the quaternions.
    *
    * @return Some(numberSet) or None if it doesn't belong to any (for example, it is fuzzy).
    */
  def memberOf: Option[NumberSet] =
    Seq(C, R, Q, Z, N).find(set => set.isMember(this))

  /**
    * Method to determine if this NumberLike object is a member of the given set.
    *
    * @param set the candidate NumberSet.
    * @return true if this is exact and belongs to set.
    */
  def memberOf(set: NumberSet): Boolean = set.isMember(this)
}

/**
  * Companion object for the `NumberLike` class.
  *
  * This object provides typeclass instances and utility methods for working with `NumberLike`.
  * It includes an implicit instance of the `cats.Show` typeclass, allowing `NumberLike` objects
  * to be easily converted to their string representation in a human-readable format.
  */
object NumberLike {

  import cats.Show

  given showNumberLike: Show[NumberLike] = Show.show(_.show)
}