/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Operations.doComposeValueDyadic
import com.phasmidsoftware.number.core.inner.Render.renderValue
import com.phasmidsoftware.number.core.misc.FP.*

import java.lang
import scala.util.*

/**
  * This object provides methods related to the type Value.
  */
object Value {

  /**
    * Represents a predefined `Value` wrapping the integer `1` as a `Right`.
    */
  val one: Value = Right(1)

  /**
    * Represents a predefined constant `Value` instance associated with the numeric value zero.
    * The `Value` is constructed as a `Right` type containing the integer `0`.
    */
  val zero: Value = Right(0)

  /**
    * Represents the value `2` as a `Value` type,
    * where `Right(2)` signifies a valid integer representation
    * wrapped in a `Right`, indicating successful creation as a `Value`.
    */
  val two: Value = Right(2)

  /**
    * A pre-defined constant `Value` representing one-half.
    * This `Value` is derived from the `Rational` representation of half (1/2).
    *
    * It is created using the `fromRational` method to ensure an appropriate `Value`
    * representation of the rational number one-half.
    */
  val half: Value = fromRational(Rational.half)

  /**
    * Convert an Int to a Value.
    *
    * @param x an Int.
    * @return a Value.
    */
  def fromInt(x: Int): Value = Right(x)

  /**
    * Converts a Rational number into a Value.
    *
    * @param x the Rational number to be converted.
    * @return a Value, which is either a Right containing an Int if the Rational can be precisely represented as an Int,
    *         or a Left containing the original Rational if not.
    */
  def fromRational(x: Rational): Value = x match {
    case Rational(n, Rational.bigOne) if n <= Int.MaxValue && n >= Int.MinValue => Right(n.toInt)
    case _ => Left(Right(x))
  }

  /**
    * Convert an Option[Double] to a Value.
    *
    * @param xo a Double.
    * @return a Value.
    */
  def fromDouble(xo: Option[Double]): Value = Left(Left(xo))

  /**
    * Convert nothing to an invalid Value.
    *
    * NOTE in practice this is never called.
    *
    * @return a Value.
    */
  private lazy val fromNothing: Value = Left(Left(None))

  /**
    * Method to (optionally) convert a Value into a Double.
    *
    * @param value the Value to be represented as a Double.
    * @return Some(x) where x is a Double if the conversion was possible, otherwise None.
    */
  def maybeDouble(value: Value): Option[Double] =
    optionMap(value)(_.toDouble, x => optionMap(x)(_.toDouble, identity))

  /**
    * Converts a `Value` into an optional `java.lang.Number`. This method attempts to map the given `Value`
    * to a corresponding `Number` type in the following order:
    * - If the `Value` can be represented as an `Int`, the result is a `java.lang.Integer`.
    * - Otherwise, if `maybeDouble` gives a `Double` (from a `Rational` or a `Double`), the result is a `java.lang.Double`.
    * - Otherwise, `None`.
    *
    * NOTE this is built from `maybeInt` and `maybeDouble` (#284). It used to try `maybeRational` for an exactly
    * representable `Rational` between the two, but that branch was redundant: `maybeDouble` converts every
    * `Rational`, exact or not, so a `Rational` that the branch declined fell through to the same `Double`.
    *
    * @param x the `Value` to be converted.
    * @return an `Option` containing the `java.lang.Number` representation of the given `Value`, or `None`
    *         if conversion is not possible.
    */
  def asJavaNumber(x: Value): Option[lang.Number] =
    maybeInt(x).map(Int.box) orElse maybeDouble(x).map(Double.box)

  /**
    * Determines whether the given `Value` represents the numeric value zero.
    * It doesn't matter whether the `Value` is a `Double`, `Int` or a `Rational`.
    *
    * NOTE until 1.12.0 this was `maybeDouble(value).contains(0.0)`, which asked a `Double` an
    * exact question (#665). A `Rational` of 1E-400 is perfectly representable and is not zero,
    * but converting it to a `Double` underflows to 0.0, so this said it was. `Number.isZero`
    * never went that way -- it dispatches on the branch of the `Value` and asks
    * `Rational.signum` -- so the two disagreed, and `n == Number.zero` was true while
    * `n.isZero` was false for the same `n`. `Number.multiply` consults the first of those, via
    * the stable-identifier pattern `case (Number.zero, _)`, so an exactly representable product
    * came back as an exact zero.
    *
    * It now dispatches on the branch, as `signum` does, and no longer passes through a `Double`
    * at all. NOTE the `Rational` case cannot simply be `r.signum == 0`: `Rational.NaN` is 0/0,
    * whose numerator is zero, so it would be reported as zero. The old code got that right by
    * accident, `Double.NaN == 0.0` being false, and it stays right here on purpose.
    *
    * @param value the Value to be checked.
    * @return true if the Value represents zero, otherwise false.
    */
  /**
    * True if this `Value` is held in double precision, i.e. if it is on the `Double` branch.
    *
    * NOTE this is not the same question as `maybeDouble(value).isDefined`, which is true of every
    * branch: an `Int` or a `Rational` can always be converted to a `Double`, but it was not
    * computed as one and carries no rounding of its own (#702).
    *
    * @param value the Value to inspect.
    * @return true if the value is a Double.
    */
  def isDouble(value: Value): Boolean = value match {
    case Left(Left(Some(_))) =>
      true
    case _ =>
      false
  }

  def isZero(value: Value): Boolean = value match {
    case Right(x) =>
      x == 0
    case Left(Right(r)) =>
      !r.isNaN && r.signum == 0
    case Left(Left(Some(x))) =>
      x == 0.0
    case _ =>
      false // ASIDE this is `fromNothing`, which is not a number at all, so it is not zero.
  }

  /**
    * Compares two `Value` instances to check if they are equal based
    * on specific transformations and operations.
    *
    * @param v1 the nominal `Value` against which `v` is compared.
    * @param v2 the `Value` to be compared with the `nominalValue`.
    * @return `true` if the transformed and composed values result in equality
    *         after performing operations, otherwise `false`.
    */
  def isEqual(v1: Value, v2: Value): Boolean = {
    // First, check to see if v1.equals(v2) returns true
    v1 == v2 ||
        // Next, check to see if v1 + v2 = 0
        ((for {
          x <- Operations.doTransformValueMonadic(v1)(MonadicOperationNegate.functions)
          y <- Operations.doComposeValueDyadic(x, v2)(DyadicOperationPlus.functions) if isZero(y)
        } yield true) getOrElse false)
  }

  /**
    * An optional Rational that corresponds to the value of this Number (but ignoring the representation).
    * A Double value is not converted to a Rational since, if it could be done exactly, it already would have been.
    */
  def maybeRational(value: Value): Option[Rational] = {
    import com.phasmidsoftware.number.core.inner.Converters.*
    val ry = tryMap[Either[Option[Double], Rational], Int, Rational](value)(tryF(Rational.apply(_: Int)), x => tryMap(x)(identityTry, failF("no Double=>Rational conversion")))
    ry.toOption
  }

  /**
    * Scales a `Value` by the given `Rational` factor.
    *
    * The method attempts to scale a `Value` based on its internal type (e.g., Rational or Double).
    * If the `Value` can be represented as a `Rational`, it is multiplied by the given scaling factor.
    * Otherwise, if it can be represented as a `Double`, the scaling is applied in the `Double` domain.
    *
    * @param x     the `Rational` factor by which the `Value` is scaled.
    * @param value the `Value` to be scaled.
    * @return a new scaled `Value`. The result is based on either the Rational or Double representation of the input value.
    */
  def scaleRational(x: Rational)(value: Value): Value =
    maybeRational(value) map (r => fromRational(r * x)) getOrElse fromDouble(maybeDouble(value) map (d => x.toDouble * d))

  /**
    * An optional Int that corresponds to the value of this Number (but ignoring the representation).
    *
    * NOTE until 1.12.0 this was written with `tryMap`, whose documented behaviour is to fall back
    * to the LEFT branch when the right-hand function fails (#665). For a `Rational` that means:
    * try `Rational.toInt`, and if that fails -- which it does, correctly, for anything not whole
    * -- convert the `Rational` to a `Double` and try again. An exact 1E-400 is not whole, so it
    * took the fallback, underflowed to 0.0, passed the `Math.round(n) == n` guard and came back
    * as `Some(0)`. That is how an exact non-zero value became an exact zero: `Number.zero == n`
    * went by way of `Value.isEqual`, which adds the two and asks `isZero` of the sum, and
    * `doComposeValueDyadic` dispatches on the FIRST operand, so `Int(0) + Rational(1E-400)`
    * was computed as `Int(0) + Int(0)`.
    *
    * The guard is why this is not more visible: a `Rational` only slips through when its `Double`
    * is exactly integral, which in practice means it underflowed. `Rational(1, 3)` was always
    * refused, because 0.333... does not round to itself.
    *
    * It now dispatches on the branch and answers each exactly, with no fallback between them.
    */
  def maybeInt(value: Value): Option[Int] = value match {
    case Right(x) =>
      Some(x)
    case Left(Right(r)) =>
      Rational.toIntOption(r) // NOTE exact: requires `isWhole`, and never consults a `Double`.
    case Left(Left(Some(d))) if Math.round(d) == d && d <= Int.MaxValue && d >= Int.MinValue =>
      Some(d.toInt)
    case _ =>
      None
  }

  /**
    * Method to get the sign of a Value.
    *
    * @param value the value whose sign we need.
    * @return an Int.
    */
  def signum(value: Value): Int = value match {
    case Right(x) => x.sign
    case Left(Right(x)) => x.signum
    case Left(Left(Some(x))) => x.sign.toInt
    case _ => 0
  }

  /**
    * Method to get the sign of a Value.
    *
    * @param value the value whose sign we need.
    * @return an Int.
    */
  def abs(value: Value): Value = value match {
    case Right(x) =>
      Right(math.abs(x))
    case Left(Right(x)) =>
      Left(Right(x.abs))
    case Left(Left(Some(x))) =>
      Left(Left(Some(math.abs(x))))
    case _ =>
      fromNothing
  }

  /**
    * Adds two `Value` instances and returns the result.
    *
    * The method attempts to perform addition by considering various combinations
    * of `Value` types. If the addition cannot be performed, an invalid `Value`
    * is returned.
    *
    * @param v1 the first `Value` to be added
    * @param v2 the second `Value` to be added
    * @return a `Value` representing the sum of `v1` and `v2`
    */
  def add(v1: Value, v2: Value): Value =
    doComposeValueDyadic(v1, v2)(DyadicOperationPlus.functions) getOrElse fromNothing

  /**
    * Multiplies two `Value` instances and returns the result.
    *
    * This method attempts to perform multiplication by considering various combinations
    * of `Value` types. If the multiplication cannot be performed, an invalid `Value`
    * is returned.
    *
    * @param v1 the first `Value` to be multiplied
    * @param v2 the second `Value` to be multiplied
    * @return a `Value` representing the product of `v1` and `v2`
    */
  def multiply(v1: Value, v2: Value): Value =
    doComposeValueDyadic(v1, v2)(DyadicOperationTimes.functions) getOrElse fromNothing

  /**
    * Negates the given Value.
    *
    * @param value the Value to be negated.
    * @return a Value representing the negation of the given Value.
    */
  def negate(value: Value): Value = value match {
    case Right(Integer.MIN_VALUE) => Left(Right(Rational(BigInt(Integer.MIN_VALUE))))
    case Right(0) => value
    case Right(x) => Right(-x)
    case Left(Right(x)) => Left(Right(-x))
    case Left(Left(Some(x))) => Left(Left(Some(-x)))
    case _ => fromNothing
  }

  /**
    * Conditionally negates the provided `Value` based on the boolean parameter `neg`.
    * If `neg` is true, the `Value` is negated using the `negate` method.
    * Otherwise, the original `Value` is returned unchanged.
    *
    * @param neg   a Boolean indicating whether the `Value` should be negated.
    * @param value the `Value` to be conditionally negated.
    * @return the negated `Value` if `neg` is true, otherwise the original `Value`.
    */
  def negateConditional(neg: Boolean)(value: Value): Value = if (neg) negate(value) else value

  /**
    * Computes the inverse of the given Value, if possible.
    *
    * For numeric values, this method attempts to determine their inverse.
    * If the input Value is a Double, None is returned.
    *
    * @param value the Value to invert.
    * @return an Option containing the inverted Value, or None if the inversion
    *         cannot be performed.
    */
  def inverse(value: Value): Option[Value] = value match {
    case Right(1) => Some(value)
    case Right(x) => Some(Left(Right(Rational(1, x))))
    case Left(Right(x)) =>
      val inverted = x.invert
      inverted.maybeInt match {
        case Some(i) => Some(Right(i))
        case None => Some(Left(Right(inverted)))
      }
    case Left(Left(Some(_))) => None
    case _ => None
  }

  /**
    * Method to scale the given Double according to the provided scaling factors.
    *
    * @param x       the Double to be scaled.
    * @param fThis   the value of the representation that x is associated with.
    * @param fResult the value of the representation that the result will be associated with.
    * @return a Double which will be paired with fResult.
    */
  def scaleDouble(x: Double, fThis: Double, fResult: Double): Double =
    x * fThis / fResult

  /**
    * Converts a given `Value` into its string representation, with options to skip certain outputs or use exact formatting.
    *
    * @param v       the `Value` to be converted into a string.
    * @param skipOne a Boolean indicating whether to skip returning the string representation if the value equals "1"
    *                (only when `exact` is true).
    * @param exact   a Boolean (default is true) specifying whether the string representation should be exact
    *                or adjusted with additional formatting (e.g., appending a "*").
    * @return a `String` representing the `Value`, formatted according to the given parameters.
    */
  def valueToString(v: Value, skipOne: Boolean, exact: Boolean = true): String =
    valueToString(v, skipOne, exact, Notation.strictGum)

  /**
    * As `valueToString` above, with the strict-GUM setting given rather than read (#856).
    *
    * A value that is meant to be exact but can only be rendered inexactly -- a `Double` -- is
    * marked as known to half a unit in its last place: with an asterisk, or, strict, with that
    * fuzz stated, as `Notation.markHalfLastPlace` does.
    *
    * NOTE an overload rather than a fourth parameter with a default, which would change the
    * published signature of the method above.
    *
    * @param v       the `Value` to be converted into a string.
    * @param skipOne whether to render the value 1 as the empty string (only when `exact` is true).
    * @param exact   whether the rendering is meant to be exact.
    * @param strict  whether to state a fuzz rather than mark it (see `Notation.strictGum`).
    * @return a `String` representing the `Value`.
    */
  def valueToString(v: Value, skipOne: Boolean, exact: Boolean, strict: Boolean): String = (renderValue(v, exact), exact) match {
    case (("1", true), _) if skipOne =>
      ""
    case ((x, true), _) =>
      x
    case ((x, _), false) =>
      x
    case ((x, _), _) =>
      Notation.markHalfLastPlace(x, strict)
  }

  /**
    * A variable-element `unapply` method which will yield an optional array.
    * If there is only one item returned, it is an Int;
    * if there are two items returned, they are null followed by a Rational;
    * if there are three items returned, they are two nulls followed by a Double;
    * otherwise, if the given value is not defined, then `None` is returned.
    *
    * @param v the value.
    * @return `Some(List[Int](x))` or `Some(List[Rational](null,x))` or `Some(List[Double](null,null,x))` or `None`.
    */
  def unapplySeq(v: Value): Option[List[Any]] = {
    val result = v match {
      case Right(x) => Some(List(x))
      case Left(Right(x)) => Some(List(null, x))
      case Left(Left(Some(x))) => Some(List(null, null, x))
      case _ => None
    }
    result
  }
}
