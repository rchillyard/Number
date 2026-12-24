/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import algebra.ring.{AdditiveCommutativeGroup, Ring}
import cats.implicits.catsSyntaxEq
import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager.Real.realIsRing
import com.phasmidsoftware.number.core.misc.FP.recover
import com.phasmidsoftware.number.algebra.util.AlgebraException
import com.phasmidsoftware.number.core.misc.{CoreExceptionWithCause, FP}
import com.phasmidsoftware.number.core.inner.Notation.{sInfinity, sPlusMinus}
import com.phasmidsoftware.number.core.inner.Notation
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, AbsoluteMagnitude, Gaussian, IEEE754, PureNumber, Rational, RelativeFuzz, Representation, Value}
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.numerical.Constants.gammaDigits
import com.phasmidsoftware.number.core.numerical.FuzzyNumber
import com.phasmidsoftware.number.core.inner.Fuzziness
import com.phasmidsoftware.number.core.numerical.NumberParser
import org.slf4j.LoggerFactory

import scala.reflect.ClassTag
import scala.util.control.NonFatal
import scala.util.{Failure, Success, Try}

/**
  * Represents a (usually) fuzzy real number, which combines a numerical value with an associated fuzziness attribute.
  * A fuzzy number expresses imprecision or uncertainty around a central numeric value, enabling computations
  * that consider tolerances or relative inaccuracies in mathematical operations.
  *
  * This class extends additive and multiplicative algebraic structures (`Additive` and `Multiplicative`
  * traits) while implementing `Number` as a base trait to encapsulate numeric-like behavior.
  *
  * NOTE that a Real with empty fuzz is considered to be exact.
  *
  * @param value the central numeric value of the fuzzy number
  * @param fuzz  the optional fuzziness associated with the numeric value
  */
case class Real(value: Rational, fuzz: Option[Fuzziness[Double]])(val maybeName: Option[String] = None) extends Number with R with CanAddAndSubtract[Real] with Scalable[Real] with CanMultiplyAndDivide[Real] with CanPower[Number] with MaybeFuzzy {
  /**
    * Computes the result of raising an instance of type `T` to the power 
    * specified by the given `ExactNumber`.
    *
    * This method performs the power operation and returns the result wrapped 
    * in an `Option[T]`. If the operation is invalid or cannot be performed, 
    * `None` is returned.
    *
    * @param that the `ExactNumber` exponent to which the instance is raised
    * @return an `Option[T]` containing the result of the power operation if valid, 
    *         or `None` if the operation could not be performed
    */
  infix def pow(that: ExactNumber): Option[Real] =
    raise(that.toRational)

  /**
    * Raise this `Real` to the power `r`: the one implementation behind `pow` and the deprecated
    * `power` (#842).
    *
    * NOTE the two used to compute this separately and both propagated an absolute fuzz wrongly.
    * `power` multiplied it by `r`, which is right only for a relative fuzz and went negative for a
    * negative `r`; `pow` multiplied it by `r` and then read that as relative to the result. By the
    * power rule the RELATIVE fuzz of x^r is |r| times the relative fuzz of x, so the fuzz is put
    * in relative form first. So 4.00(4) to the power ½ is 2 ± 0.5%, where `power` gave 2 ± 0.02
    * and `pow` gave 2 ± 1%.
    *
    * NOTE an exact base gives an exact result only where `Rational.power` can compute one. Both
    * methods used to call √2 exact, because the `Double` result was given no fuzz; it now carries
    * the rounding fuzz that core's `DyadicOperationPower` gives a `Double` power.
    *
    * @param r the exponent.
    * @return `None` for a negative base with a non-integral exponent, whose real power is
    *         undefined; otherwise `Some` of the power.
    */
  private def raise(r: Rational): Option[Real] =
    Option.when(value.signum >= 0 || Rational.toIntOption(r).isDefined) {
      val k = r.toDouble
      fuzz match {
        case _ if r.isZero =>
          Real.one
        case None =>
          value.power(r).toOption match {
            case Some(q) =>
              new Real(q, None)()
            case None =>
              Real(math.pow(value.toDouble, k), Fuzziness.createRoundingFuzz(Some(1)))
          }
        case Some(f) =>
          val relative = f.normalize(value.toDouble, relative = true)
          Real(math.pow(value.toDouble, k), relative.map(Fuzziness.scaleTransform(math.abs(k))))
      }
    }

  /**
    * Returns the normalized representation of the current object (#563).
    *
    * An exact `Real` is the exact `Number` it equals: a `WholeNumber` if its value is integral,
    * otherwise a `RationalNumber`, which keeps the name. Since #689 a `Real` holds a `Rational`, so
    * both cases are exact conversions. A fuzzy `Real` normalizes to itself.
    *
    * @return the simplest `Number` equal to this one.
    */
  lazy val normalize: Number =
    if isExact then new RationalNumber(value)(maybeName).normalize else this

  /**
    * Converts the current instance to a Double representation.
    *
    * NOTE: the identity on `value`, which is already a `Double`. See `R.asDouble` for why this
    * is total rather than an `Option` (#499).
    *
    * @return the Double value corresponding to the current instance
    */
  def asDouble: Double = value.toDouble

  /**
    * Retrieves the nominal (non-fuzzy) value associated with the entity.
    *
    * This value represents the precise or primary measurement or parameter of the entity,
    * without considering any associated fuzziness or uncertainty.
    *
    * @return The nominal value as a `Double`.
    */
  lazy val nominalValue: Double = value.toDouble

  /**
    * Converts the specified value into an exact rational representation if possible,
    * and wraps it in an Option. If the conversion fails, it returns None.
    *
    * @return Some instance of Q if the conversion is successful, or None if it fails.
    */
  // NOTE no longer a conversion: `value` IS a Rational. The guard is `Rational.isExact`, which
  // means FINITE -- not to be confused with `Real.isExact`, which means `fuzz.isEmpty`. It stands
  // in for the Failure that `Rational.createExact` used to return for a non-finite Double.
  lazy val maybeQ: Option[Q] = Option.when(value.isExact)(RationalNumber(value))

  /**
    * Determines whether this object represents unity.
    *
    * @return true if the object represents unity, false otherwise
    */
  lazy val isUnity: Boolean = isExact && value == Rational.one

  /**
    * Determines whether this `Valuable` is exact, i.e., has no fuzz.
    *
    * The method returns `true` if there is no approximate representation
    * available (i.e., `approximation` is `None`), indicating that the
    * entity is exact. Otherwise, it returns `false`.
    *
    * @return a `Boolean` indicating whether the entity is exact (`true`)
    *         or has an approximation (`false`).
    */
  lazy val isExact: Boolean = fuzz.isEmpty

  /**
    * Represents an optional fuzziness value associated with the implementing entity.
    *
    * This method provides a way to retrieve the fuzziness information if it exists.
    * The fuzziness is represented as an `Option[Fuzziness[Double]]`:
    * - `Some(Fuzziness[Double])`: Indicates the presence of fuzziness.
    * - `None`: Indicates the absence of fuzziness.
    *
    * @return An `Option` containing a `Fuzziness[Double]` if fuzziness is present,
    *         or `None` if it is not.
    */
  lazy val maybeFuzz: Option[Fuzziness[Double]] = fuzz

  /**
    * Converts the given numeric value to an optional representation.
    *
    * This method accepts a number of type `T`, where `T` is a subtype of Number,
    * and returns an Option containing the input number if certain conditions
    * (not detailed in this method's implementation) are met, otherwise None.
    *
    * @param t a prototype of the required output.
    * @return an Option wrapping the input number if the conversion is successful, otherwise None
    */
  def convert[T <: Structure : ClassTag](t: T): Option[T] = t match {
    case x if x.getClass == this.getClass =>
      Some(this.asInstanceOf[T])
    case _: RationalNumber =>
      toMaybeRationalNumber.asInstanceOf[Option[T]]
    case _ =>
      None
  }

  /**
    * If this `Valuable` is exact, it returns the exact value as a `Double`.
    * Otherwise, it returns `None`.
    * NOTE: do NOT implement this method to return a Double for a Real--only for exact numbers.
    *
    * @return Some(x) where x is a Double if this is exact, else None.
    */
  override lazy val maybeDouble: Option[Double] =
    Option.when(isExact)(value.toDouble)

  /**
    * Converts the approximate representation of this number into a `Double`.
    *
    * This method attempts to approximate the value of this number by invoking
    * the `approximation` method with `force = true`. If the approximation exists,
    * it is converted to a `Double`. If no approximation can be obtained, a
    * `AlgebraException` is thrown to indicate a logic error.
    *
    * @return the approximate value as a `Double`.
    */
  override lazy val toDouble: Double = value.toDouble

  /**
    * Determines if the current number is equal to zero.
    *
    * @return true if the number is zero, false otherwise
    */
  lazy val isZero: Boolean =
    this === Real.zero

  /**
    * Represents the additive identity element for the type `T`.
    *
    * The additive identity, commonly referred to as "zero," is the element in an
    * additive algebraic structure that, when added to any element of the structure,
    * results in the same element. For any element `x`, `x + zero` and `zero + x` should
    * equal `x`.
    */
  lazy val zero: Real = realIsRing.zero

  /**
    * Represents the multiplicative identity element of the structure.
    *
    * The `one` value serves as the neutral element for the multiplication operation, meaning
    * that for any instance `t` of type `T`, the equation `one * t = t * one = t` holds true.
    */
  lazy val one: Real = realIsRing.one

  /**
    * Attempts to convert the current value to an exact rational number, if applicable.
    *
    * @return An `Option` containing a `RationalNumber` instance if the conversion is successful,
    *         or `None` if the value cannot be exactly represented as a rational number.
    */
  lazy val toMaybeRationalNumber: Option[RationalNumber] =
    FP.whenever(isExact)(
      Option.when(value.isExact)(RationalNumber(value))
    )

  /**
    * The nearest decimal to this `Real` with at most `digits` significant digits, carrying the
    * rounding as its fuzz (#925).
    *
    * This is the rendering kind of approximation, which `approximate(digits)` is built on: a
    * rational with no short decimal form, ⅓ say, can be written in a fixed space only as a decimal
    * that is not quite it, and the fuzz says by how much. It is not for computation, which wants a
    * `Real` that stays exact wherever it can (see `Approximate.approximation`).
    *
    * - If the decimal expansion terminates within `digits`, nothing is lost and this is returned as it is.
    * - Otherwise the value is rounded half-even, and the fuzz is half a unit in the last place
    *   kept, as `Fuzziness.halfLastPlace` gives it: `Box`, because a rounding is uniform over
    *   that half place, not a measurement. Any fuzz this already carries is combined with it as
    *   an independent error, the way `Real` adds.
    * - A value that is not finite has no decimal, and is returned as it is.
    *
    * {{{
    *   Real(Rational(1, 2)).toDecimal(17) // Real(½): it terminates
    *   Real(Rational(1, 3)).toDecimal(6)  // 0.333333 ± AbsoluteFuzz(5.0E-7, Box)
    * }}}
    *
    * @param digits the most significant digits the decimal may have; at least one.
    * @return the nearest such decimal, with the rounding added to its fuzz.
    */
  def toDecimal(digits: Int): Real =
    require(digits > 0, s"Real.toDecimal: digits must be positive: $digits")
    if !value.isExact then this
    else
      val context = new java.math.MathContext(digits, java.math.RoundingMode.HALF_EVEN)
      val decimal = new java.math.BigDecimal(value.n.bigInteger).divide(new java.math.BigDecimal(value.d.bigInteger), context)
      val rounded = Rational(BigDecimal(decimal))
      if rounded == value then this
      else
        val rounding = Fuzziness.halfLastPlace(decimal.scale)
        val v = rounded.toDouble
        Real(rounded, Fuzziness.combine(v, v, relative = false, independent = true)(fuzz -> Some(rounding)))()

  /**
    * Determines the sign of the scalar value represented by this instance.
    * Returns an integer indicating whether the value is positive, negative, or zero.
    *
    * @return 1 if the value is positive, -1 if the value is negative, and 0 if the value is zero
    */
  lazy val signum: Int = compare(zero)

  /**
    * Computes the negation of this `Real` instance.
    *
    * NOTE the fuzz is CARRIED, not recomputed: negation moves a value but cannot change how well it
    * is known. This used to read `Real(-value)`, which discarded `fuzz` and let `Real.apply(Double)`
    * invent a replacement from the width of the negated Double -- near enough in magnitude to pass
    * unnoticed, but an invention. With a `Rational` there is no decimal width to invent from, so the
    * replacement was nothing at all and -π² claimed to be exact. This agrees with `realIsRing.negate`.
    *
    * @return A new `Real` instance representing the negated value of this instance.
    */
  override lazy val negate: Real = copy(value = -value)(None)

  /**
    * Compares the current `Number` instance with another `Number` instance exactly.
    *
    * This method should only be used when both `Number` instances are exact. An exact
    * comparison ensures a precise evaluation without considering any approximations
    * or fuzziness. If either `Number` is not exact, this method is expected to
    * throw an exception, as the operation is undefined for non-exact numbers.
    *
    * @param that the `Number` to compare against
    * @return an integer value:
    *         - negative if the current `Number` is lower than `that`
    *         - zero if the current `Number` is equal to `that`
    *         - positive if the current `Number` is greater than `that`
    */
  def compareExact(that: Structure): Option[Int] =
    if isExact && that.isExact then
      that match {
        case Real(x, _) =>
          Some(value.compare(x))
        case WholeNumber(x) =>
          Some(value.compare(Rational(x)))
        case n =>
          n.convert(this) map (x => value.compare(x.value))
      }
    else
      None

  /**
    * Compares the current `Number` instance with another `Number` instance.
    *
    * This method performs a comparison of two `Number` instances. If both numbers are exact, it uses exact comparison.
    * If one or both numbers are not exact, it attempts to approximate and compare. Note that in some cases, this method
    * may throw an exception if an invalid approximation logic is encountered.
    *
    * @param that the `Number` instance to compare the current instance against
    * @return an integer value:
    *         - a negative value if this `Number` is less than `that`
    *         - zero if this `Number` is equal to `that`
    *         - a positive value if this `Number` is greater than `that`
    *
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the comparison logic is invalid.
    */
  override def compare(that: Number): Int = that match {
    case r: Real =>
      realIsRing.compare(this, r)
    case n =>
      recover(n.approximation(true).map(a => compare(a)))(AlgebraException(s"Real.compare: logic error: $this, $that"))
  }

  /**
    * Renders this `Real` for presentation.
    *
    * This method converts the current `Real` instance into its string representation,
    * including its value and fuzziness as defined by the internal rendering logic.
    *
    * @return a string representation of the `Real`
    */
  /**
    * NOTE an EXACT `Real` is rendered exactly, by the same `value.renderLossless` that `toString`
    * uses below (#738). It used to go through `toFuzzyNumber`, which does two things wrong to a
    * value that has no fuzz: it converts through a `Double`, discarding an exact `Rational`, and it
    * then renders with the `*` that means "approximate". So `Real(2)` rendered `2.0*`, `Real(1/3)`
    * rendered sixteen digits, and -- the part that makes it a defect rather than a blemish --
    * exact `Real(2.5)` rendered IDENTICALLY to fuzzy `Real("2.5*")`, so the mark distinguished
    * nothing. Only a `Real` that really carries fuzz is rendered as fuzzy now.
    */
  lazy val render: String = renderWith(Notation.strictGum)

  /**
    * Converts this `Number` into its corresponding `Rational` representation, if possible.
    *
    * @return an `Option[Rational]` containing the `Rational` representation of this `Number`
    *         if it can be converted, or `None` if the conversion is not possible.
    */
  lazy val toRational: Option[Rational] = fuzz match {
    case Some(value)  => None
    case None         => Some(value)
  }

  /**
    * NOTE gated on exactness exactly as `render` is (#738). `show` keeps its own copy of that line
    * because it differs from `render` for a FUZZY value -- `100.0(5)`, `100±1%` -- but for an exact
    * one there is nothing to differ about, and leaving this ungated would have made `show` and
    * `render` disagree about the same exact value, which is the very shape #738 is about.
    */
  override lazy val show: String =
    maybeName getOrElse (
        if fuzz.isEmpty then value.renderLossless
        else renderToStatedPrecision(Notation.strictGum) getOrElse toFuzzyNumber(PureNumber).show)

  /**
    * NOTE `value.renderLossless`, not `value`. A `Real` is a real number that happens to be HELD as a
    * `Rational`; `Rational.toString` gives "338257288674257/5000000000000" where what is meant is
    * 67.6514577348514. `renderLossless` is lossless either way: it gives the terminating decimal where
    * there is one -- including all fifty of gamma's places -- a repeating form where there is one,
    * and only otherwise the fraction. So the value and its stated uncertainty finally agree, which
    * they did not when the value was a Double carrying a fuzz of 5.0E-51 (#689).
    */
  override lazy val toString: String = {
    val tolerance = fuzz.map(f => s"$sPlusMinus$f")
    s"""Real(${value.renderLossless}${tolerance.getOrElse("")})"""
  }

  /**
    * Subtracts the specified `Real` value from this `Real` value.
    *
    * @param that  the `Real` value to subtract from this `Real` value
    * @param using evidence parameter providing an `AdditiveCommutativeGroup` instance for `Real`
    * @return the result of subtracting `that` from this `Real` value
    */
  def -(that: Real)(using AdditiveCommutativeGroup[Real]): Real =
    realIsRing.minus(this, that)

  /**
    * Scales the current instance of type `T` by the specified `Double` value.
    *
    * This method applies a scaling factor to the instance, returning an `Option`
    * that contains the scaled instance if the operation is valid. If the scaling
    * operation is not valid or feasible, `None` is returned.
    *
    * @param that the `Double` value to scale the instance by
    * @return an `Option` containing the scaled instance of type `T`, or `None`
    *         if scaling is not possible
    */
  def doScaleDouble(that: Double): Option[Structure] =
    Some(copy(value = value * Real.rationalOf(that))(None))

  /**
    * Computes the additive inverse of this instance.
    *
    * This method returns a new instance representing the negation of this value,
    * as defined in the additive structure of the type `T`.
    *
    * @return a new instance of type `T` that is the additive inverse of this instance
    */
  lazy val unary_- : Real = realIsRing.negate(this)

  /**
    * Adds the specified `Real` to this `Real` instance.
    *
    * @param t an instance of `Real` to be added to this `Real`
    * @return a new `Real` representing the sum of this `Real` and the given `Real`
    */
  def +(t: Real): Real = realIsRing.plus(this, t)

  /**
    * Multiplies the specified `T` by this `T` instance.
    *
    * @param t an instance of `T` to be multiplied by this `T`
    * @return a new `Multiplicative[T]` representing the product of this `T` and the given `T`
    */
  def *(t: Real): Real = realIsRing.times(this, t)

  /**
    * Divides this `T` instance by the specified `T`.
    *
    * @param t an instance of `T` to be the divisor
    * @return a new `Multiplicative[T]` representing the quotient of this `T` and `t`
    */
  def /(t: Real): Real =
    realIsRing.inverse(t) map (z => realIsRing.times(this, z)) getOrElse Real.Infinity

  /**
    * Scales this `Real` by the given rational multiplier.
    *
    * NOTE scaling by a pure number IS a multiplication, and `realIsRing.times` already states a
    * product's fuzz correctly -- in relative space, which is #680's rule. This was its own
    * special case until #710, `copy(value = value * factor)`, which carried the fuzz across a
    * scaled value UNCHANGED. That is right for a relative fuzz, which is scale-invariant, and
    * wrong for an absolute one, by the scale factor in either direction:
    * `Real(100 +- AbsoluteFuzz(1.0)) * 1/1000` gave `Real(1/10 +- AbsoluteFuzz(1.0))`, an
    * uncertainty ten times the value. The fix is to delete the special case rather than to
    * repair it, so that there is one route for multiplication and not two.
    *
    * NOTE the same shape appears in `realIsRing.negate`, `x.copy(value = -x.value)`, and is
    * correct there: negation does not change the magnitude, so the fuzz really is unchanged.
    * `copy` is safe exactly when |value| is preserved.
    *
    * NOTE the `.toDouble` that used to be on `factor` is gone: scaling by a Rational is exact in
    * the value, which is the point of #689's representation change.
    *
    * @param factor the rational multiplier used to scale this `Real`
    * @return this `Real` scaled by `factor`, with its uncertainty scaled with it
    */
  def *(factor: Rational): Real =
    realIsRing.times(this, Real(factor))

  /**
    * Adds the current `Real` instance to the specified `other` `Real` instance and returns the result.
    * The addition process is wrapped in a `Try` to safely handle potential failures.
    *
    * @param other the `Real` instance to be added to the current instance
    * @return a `Try[Real]` containing the result of the addition, or a failure in case of an error
    */
  def add(other: Real): Try[Real] = Try(this + other)

  /**
    * Multiplies this Real number with another Real number and returns the result wrapped in a Try.
    *
    * @param other the Real number to be multiplied with this Real number
    * @return a Try containing the result of the multiplication, or a failure if an error occurs
    */
  def multiply(other: Real): Try[Real] = Try(this * other)

  /**
    * Subtracts the specified `other` value from the current value.
    *
    * @param other the value to be subtracted from the current instance
    * @return a `Try` containing the result of the subtraction if successful,
    *         or a failure if an error occurs during the operation
    */
  def subtract(other: Real): Try[Real] = Try(this - other)

  /**
    * Divides the current `Real` value by another `Real` value.
    *
    * @param other the `Real` value to divide the current value by
    * @return a `Try` containing the result of the division as a `Real`, or a failure if the division is invalid (e.g., division by zero)
    */
  def divide(other: Real): Try[Real] = Try(this / other)

  /**
    * Converts the current `Real` instance into an instance of `FuzzyNumber`.
    *
    * This method creates a `FuzzyNumber` using the value of the current
    * `Real`, its numeric type as `PureNumber`, and its associated fuzziness.
    *
    * @return a `FuzzyNumber` representation of this `Real` instance
    */
  // NOTE `.toDouble` is correct and not a loss to be fixed: the destination is a FuzzyNumber,
  // and since #682 a fuzzy `numerical.Number` always carries a Double. A Real holding more
  // precision than that cannot hand it across this boundary, which is the asymmetry #689 records.
  lazy val toOldFuzzyNumber: FuzzyNumber =
    FuzzyNumber(Value.fromDouble(Some(value.toDouble)), PureNumber, fuzz)

  /**
    * Determines whether this instance is equivalent to another instance of type `Eager`.
    * NOTE: no normalization is performed or required.
    *
    *
    * @param that The instance of `Eager` to compare with this instance.
    * @return A `Try[Boolean]` indicating success with `true` if the instances are equivalent, 
    *         success with `false` if they are not, or a failure in case of an error.
    */
  override def eqv(that: Eager): Try[Boolean] = (this, that) match {
    case (a: Real, b: Real) =>
      Success(a.value == b.value && sameFuzziness(a, b))
    case _ =>
      super.eqv(that)
  }

  /**
    * Determines if the given `that` object is approximately equal to this object within a specified precision `p`.
    *
    * This method performs fuzzy equivalence checks between two objects, incorporating uncertainty
    * when the objects have associated fuzziness. The comparison logic adjusts based on whether both,
    * one, or neither of the objects are fuzzy. For two fuzzy objects, their combined uncertainty is
    * considered. For one fuzzy and one exact object, a more lenient comparison is applied. For two
    * exact objects, strict equality is used.
    *
    * @param confidence A precision threshold used for fuzzy comparison. Represents the allowable margin of error within which
    *             the two objects are considered equivalent.
    * @param that The object with which equivalence is being checked.
    * @return A `Try[Boolean]` indicating whether this object and the given object are approximately equal
    *         within the specified precision threshold.
    */
  override def fuzzyEqv(confidence: Double)(that: Eager): Try[Boolean] = (this, that) match {
    case (a: Real, b: Real) =>
      // Compute difference and check if probably zero
      val diff = realIsRing.minus(a, b)
      diff.toField match {
        case numerical.RealField(x) =>
          Success(x.isProbablyZero(confidence))
        case _ =>
          Success(false)
      }
    case _ =>
      super.fuzzyEqv(confidence)(that)
  }

  /**
    * Converts the current value into a FuzzyNumber instance.
    *
    * This lazy value constructs a FuzzyNumber using the given `value`,
    * with `Value.fromDouble` to handle conversion, and applies a level
    * of fuzziness determined by `fuzz`. It sets the type of the number
    * to `PureNumber`.
    *
    * @return A FuzzyNumber representation of the current value.
    */
  // NOTE as for `toOldFuzzyNumber` above: a FuzzyNumber takes a Double, by #682's invariant.
  //
  // NOTE this called `new FuzzyNumber` until #666 and so bypassed the companion's `apply`, which
  // is where the half-ULP floor lives. A `Real` holds a `Rational` and has no ULP to be floored
  // at -- gamma really is known to fifty places -- but the thing being built here is a `Double`,
  // and it was arriving with gamma's `AbsoluteFuzz(5.0E-51)` still attached to a value whose own
  // half-ULP is 5.55E-17. That is #689's thirty-five orders of magnitude, crossing the boundary
  // by the one door that did not check. Measured before the change.
  def toFuzzyNumber(rep: Representation): FuzzyNumber =
    FuzzyNumber(Value.fromDouble(Some(value.toDouble)), rep, fuzz)

  /**
    * Render this `Real`, with the strict-GUM setting given rather than read (#856). See `render`,
    * and `Notation.strictGum` for the setting.
    *
    * @param strict whether to state every fuzz rather than mark a fine one.
    * @return a string representation of this `Real`.
    */
  private[number] def renderWith(strict: Boolean): String =
    maybeName getOrElse (
      if fuzz.isEmpty then value.renderLossless
      else renderToStatedPrecision(strict) getOrElse toFuzzyNumber(PureNumber).renderWith(strict))

  /**
    * The digits a fuzzy `Real` is entitled to show, where a `Double` cannot show them (#689).
    *
    * `FuzzyNumber.render` has a branch for a fuzz too fine to state -- at or below
    * `Fuzziness.minimumStatableFuzzAt(value)` -- which appends `Asterisk` to the value and leaves it there, and that
    * boundary is now one named function rather than a literal in each place. The mark means "known
    * more precisely
    * than this shows", and it was telling the truth: `Real.render` reached `FuzzyNumber` through
    * `toFuzzyNumber`, which converts to a `Double` by #682's invariant, so gamma's fifty known
    * places were rendered as the sixteen a `Double` holds. The value was never lost -- a `Real`
    * holds a `Rational` -- only the rendering of it.
    *
    * So this takes over exactly that branch, and only where there is something to show for it:
    * the `Rational` must have a terminating expansion longer than a `Double` could carry. A value
    * with a coarse fuzz, or one a `Double` represents perfectly well, still goes the old way,
    * where `FuzzyNumber` renders the uncertainty properly as `100.0(5)` or `100±1%`.
    *
    * The place to stop is the one the fuzz states: `Fuzziness.decimalPlaces` inverts
    * `halfLastPlace`, so `AbsoluteFuzz(5.0E-51)` asks for fifty places, capped at however many
    * the expansion actually has. For gamma those are both fifty, so `Real(gammaDigits).render` is
    * `gammaDigits` again -- the constant round-trips, which it could not before.
    *
    * Not strict, a Box or Trapezoid is marked at the places `Fuzziness.markedPlaces` gives, which
    * never understate it, and this takes it at any size (#874).
    *
    * Strict (#856), or for a Gaussian (#874), the fuzz is stated rather than marked: the value goes to one place beyond the
    * last the fuzz allows, and that place holds the fuzz's own one or two digits, rounded as the GUM
    * asks. `decimalPlaces` rounds to the nearest decade, so they lie between 2 and 16:
    * `AbsoluteFuzz(5.0E-51)` states "[5]" in the fifty-first place.
    *
    * @param strict whether to state the fuzz rather than mark it.
    * @return `Some(s)` where this is a fuzzy `Real` holding more precision than a `Double`, else
    *         `None`, meaning "nothing was lost; render it the usual way".
    */
  private def renderToStatedPrecision(strict: Boolean): Option[String] =
    for {
      f <- fuzz
      absolute <- f.normalize(value.toDouble, relative = false)
      // NOTE the magnitude is taken out BEFORE the threshold test rather than after, and that
      // ordering is the point rather than tidiness: it is what proves `absolute` really is an
      // `AbsoluteFuzz`, and so what makes the next line a comparison of two half-widths rather
      // than of a half-width against a ratio. `normalize` promises the absolute form and does
      // deliver it; the promise is just not something the type says, and `wiggle` erases the
      // dimension (#744).
      magnitude <- absolute match {
        case AbsoluteFuzz(m: Double, _) =>
          Some(m)
        case _ =>
          None
      }
      // NOTE a percentage is left to FuzzyNumber, which writes it as one (#874).
      if !(f match {
        case r: RelativeFuzz[?] => r.rendersAsPercentage
        case _ => false
      })
      // NOTE a Gaussian is stated even when not strict, and a Box marked at every size (#874). Only
      // a stated fuzz still needs to be fine for this to take it.
      stated = strict || absolute.shape == Gaussian
      if !stated || AbsoluteMagnitude(absolute.wiggle()) <= Fuzziness.minimumStatableFuzzAt(value.toDouble)
      exact <- value.toBigDecimal
      if exact.precision > IEEE754.SignificantDecimalDigits
      places <- if stated then Fuzziness.decimalPlaces(magnitude) else Fuzziness.markedPlaces(magnitude)
      if places > 0
      // NOTE Notation.renderMarked and renderToPlaces, not Rational.renderToPlaces, which is always
      // positional: this wrote 1.11E-17 with sixteen zeros before its digits (#857).
    } yield
      if !stated then Notation.renderMarked(exact.bigDecimal, math.min(places, exact.scale))
      else
        val statedPlace = places + Notation.statedDigits - 1 // NOTE as many digits as Fuzziness.embed states (#927)
        val digits = math.round(magnitude * math.pow(10, statedPlace))
        val (open, close) = if absolute.shape == Gaussian then ("(", ")") else ("[", "]")
        Notation.withStatedFuzz(Notation.renderToPlaces(exact.bigDecimal, statedPlace), s"$open$digits$close")

  /**
    * Scales the current `Real` instance by the mathematical constant π (pi).
    *
    * NOTE: package private (#566). It is an implementation detail of this package, not part of the
    * published surface, and nothing outside `eager` uses it.
    *
    * This method creates a new `Real` by multiplying the internal value of
    * the current instance with the constant π.
    * The fuzziness remains unaffected in the resulting instance.
    *
    * @return a new `Real` instance with its value scaled by π
    */
  private[eager] lazy val scaleByPi: Real =
    multiply(Real.pi).getOrElse(throw AlgebraException(s"scaleByPi: logic error: cannot multiply $this by π"))

  /**
    * Determine whether two `Real`s of equal value are equally well known (#704).
    *
    * This used to be the second half of a case-class `==`, which compares the fuzz by
    * CONSTRUCTOR: so `x * one` and `x` were unequal whenever the generator had made `x`
    * absolute, since #680 states a product in relative space. The two sides said the same
    * thing about the same value and `==` said they differed, which is what kept `Real` out of
    * `NumberLawSpec`'s generator. `Fuzziness.sameQuantity` asks the question that was meant.
    *
    * NOTE an exact `Real` is NOT equal to a fuzzy one, however narrow its fuzz. That is a
    * claim about exactness rather than a difference of notation, and `isExact` is `fuzz.isEmpty`.
    *
    * NOTE `equals` is deliberately left alone, so `==` still compares the representation while
    * `eqv` compares the quantity -- the same division #670 drew for `Angle`, where `==`
    * compares representatives and `eqv` compares points.
    */
  private def sameFuzziness(a: Real, b: Real): Boolean = (a.fuzz, b.fuzz) match {
    case (None, None) =>
      true
    case (Some(f), Some(g)) =>
      Fuzziness.sameQuantity(a.value.toDouble, f, g)
    case _ =>
      false
  }
}

/**
  * Represents a fuzzy number, combining a numeric value with a level of fuzziness.
  *
  * A fuzzy number encapsulates imprecision or uncertainty alongside its value,
  * and supports arithmetic operations and algebraic structure integration.
  * Fuzzy numbers are useful in computational scenarios involving uncertainty,
  * approximate calculations, or tolerances. This object provides factory methods,
  * constants, and implicit type class instances for working with fuzzy numbers.
  */
object Real {

  // NOTE this was a local `17` until #744. It is not this class's number to choose: it is what
  // IEEE 754 fixes as the digits needed to round-trip a binary64, so it is cited from `IEEE754`
  // rather than restated here, where it would have been a second copy free to drift.

  def apply(value: Rational): Real = new Real(value, None)()

  /**
    * The total conversion from `Double` to the `Rational` that a `Real` now holds.
    *
    * `Rational.createExact` returns a `Failure` for the three non-finite Doubles, and `Real` has
    * always been able to hold them -- `Real.infinity` is one. `Rational` has its own `infinity`,
    * `negInfinity` and `NaN` (1/0, -1/0 and 0/0), so they map across rather than throwing.
    *
    * For a finite Double, `createExact` goes via `BigDecimal.valueOf`, which is the SHORTEST
    * decimal that round-trips. So `rationalOf(0.1)` is 1/10, not the binary expansion
    * 3602879701896397/36028797018963968, and `Real(0.1) == Real("0.1")` still holds. Where even
    * that fails, `convertDouble` is the documented fallback.
    *
    * @param x a Double.
    * @return the Rational that `x` denotes.
    */
  def rationalOf(x: Double): Rational =
    if (x.isNaN)
      Rational.NaN
    else if (x == Double.PositiveInfinity)
      Rational.infinity
    else if (x == Double.NegativeInfinity)
      Rational.negInfinity
    else
      Rational.createExact(x) getOrElse Rational.convertDouble(x)

  
  /**
    * Constructs a `Real` instance using the given long value and no fuzziness.
    *
    * This method converts the specified long value to a double and delegates to the
    * corresponding method `apply(value: Double, fuzziness: Option[Fuzziness[Double]])`
    * to construct the `Real` instance.
    *
    * @param value the long value to be associated with the `Real`
    * @return a `Real` instance initialized with the given value (converted to double) and default fuzziness
    */
  def apply(value: Long): Real = new Real(Rational(value), None)()

  /**
    * Constructs a `Real` with the given numeric value and a default fuzziness level.
    *
    * The policy lives in `Fuzziness.fuzzForDouble`, which `GeneralNumber` uses too: a value whose
    * exact `Rational` has a `BigDecimal` scale of 0, 1 or 2 is exact, and otherwise it is given
    * half of its last place. So `Real(4.0)` is exact, while `Real(1.125)` is 1.125 ± 5.0E-4. The
    * fuzziness is NOT based on the precision of the `Double`, which is usually far finer.
    *
    * NOTE this used to count the characters after the '.' in `value.toString` and decide for
    * itself. That miscounted every value printing in E-notation, which `Double.toString` uses
    * below 1e-3 and at or above 1e7, because the exponent's own digits were counted as decimal
    * places and its magnitude ignored: `Real(1.0E-20)` was given a fuzz 10^14 times the value
    * itself (#617). It also disagreed with core about which values are exact at all (#618).
    *
    * @param value the numeric value to be associated with the `Real`
    * @return a `Real` instance initialized with the specified value and default fuzziness
    */
  def apply(value: Double): Real =
    new Real(rationalOf(value), Fuzziness.fuzzForDouble(value))()

  /**
    * Constructs a `Real` instance using the provided value and absolute fuzziness.
    *
    * This method creates a `Real` object with the specified numeric value and an absolute fuzziness level
    * that adjusts the precision of computations involving this instance.
    *
    * @param value the numeric value to be associated with the `Real`
    * @param fuzz  the absolute fuzziness level to be applied to the `Real`
    * @return a `Real` instance initialized with the specified value and fuzziness
    */
  def apply(value: Double, fuzz: Double): Real = new Real(rationalOf(value), Fuzziness.createAbsFuzz(fuzz))()

  /**
    * Constructs a `Real` instance using the numerical value and optional fuzziness of a given `numericalReal` instance.
    *
    * This method extracts a double-precision value and an optional fuzziness level from the input `numericalReal`,
    * and creates a new `Real` instance initialized with those parameters.
    *
    * @param x the input `numericalReal` instance, providing the value and optional fuzziness for the new `Real`
    * @return a `Real` instance initialized with the value and fuzziness derived from the input `numericalReal`
    */
  def apply(x: numerical.RealField): Real = convertFromRealField(x)

  /**
    * Constructs a `Real` instance with a specified numeric value and optional fuzziness.
    *
    * This method creates a `Real` object using the */
  def apply(x: Double, fuzz: Option[Fuzziness[Double]]): Real =
    new Real(rationalOf(x), fuzz)()

  /**
    * Parses a string representation of a number and constructs a `Real` instance.
    * If the input string cannot be parsed into a valid number, a `AlgebraException` is thrown.
    *
    * NOTE this deprecation is OK--there is no alternative NumberParser
    *
    * @param w the input string to be parsed and converted into a `Real` instance
    * @return a `Real` instance constructed from the parsed numeric value of the input string
    */
  def apply(w: String): Real =
    rationalWithFuzz(w) getOrElse applyViaNumber(w)

  /**
    * Parse `w` as a Rational and its fuzziness, WITHOUT folding the two into a `numerical.Number`.
    *
    * This is the one route by which a value of more than Double precision reaches a `Real` (#689).
    * `NumberParser.parseValueWithFuzziness` yields exactly the pair wanted -- a `Rational` for the
    * value and an `Option[Fuzziness[Double]]` for the fuzz -- where `parseNumber` would collapse
    * them into a `Number`, in which since #682 a fuzzy value is always a Double. Taking the pair
    * straight keeps all 50 of gamma's places.
    *
    * NOTE what makes this sound HERE and not in `core`: `Real.isExact` is `fuzz.isEmpty`, so the
    * shape of the value makes no claim about exactness and a Rational-valued fuzzy `Real` is not a
    * contradiction. In `core.numerical` the shape of a `Value` IS the claim, which is what #679 and
    * #682 were about. The same representation is right in one place and wrong in the other.
    *
    * NOTE the value and the fuzz want DIFFERENT precision, and that asymmetry is the point. A value
    * may need 50 significant figures; an uncertainty never needs more than two. So `fuzz` stays
    * `Fuzziness[Double]` and only `value` becomes a `Rational`.
    *
    * This parser has no representation component, so anything carrying one (a Radian suffix, say)
    * fails here and goes the old way. That is deliberate: falling back costs precision but never
    * correctness.
    *
    * @param w the string to parse.
    * @return Some(real) if `w` is a plain numeric literal, with or without a fuzz marker, else None.
    */
  private def rationalWithFuzz(w: String): Option[Real] =
    NumberParser.parseValueWithFuzziness(w).toOption map {
      case (r, f) => new Real(r, f)()
    }

  private def applyViaNumber(w: String): Real = {
    NumberParser.parseNumber(w).map(x => numerical.RealField(x)) match {
      case Success(f: numerical.Field) =>
        Eager(f) match {
          case r@Real(_, Some(_)) =>
            r
          case Real(_, None) =>
            fromDecimalString(w)
          case r: Structure =>
            r.convert(Real.zero) match {
              case Some(value) => value
              case None =>
                throw AlgebraException(s"temporary problem: cannot convert Structure $r")
            }
          case _ =>
            throw AlgebraException(s"field $f is of unsupported type")
        }
      // NOTE a string that is not a number at all used to escape as a raw NumberFormatException from
      // BigDecimal (#945); it now fails as FuzzyNumber("abc") does, naming the string.
      case Failure(e) =>
        Try(fromDecimalString(w)) match {
          case scala.util.Success(r) => r
          case scala.util.Failure(_) => throw CoreExceptionWithCause(s"Real.apply(String): cannot parse $w", e)
        }
    }
    //    FP.getOrThrow[Real](z.map(x => Real(x)).toOption, AlgebraException(s"Real.apply(String): cannot parse $w"))
  }

  /**
    * The last-resort reading of `w` as a decimal, used where the Number parser gave nothing usable.
    *
    * NOTE the value is taken as a `Rational` straight from the `BigDecimal`, so this path keeps its
    * digits too; it is only the fuzz that is derived from the Double's ULP. Previously both came
    * from `bd.toDouble`. The two copies of this that stood inline have become one.
    *
    * @param w the string to parse as a decimal.
    * @return a Real.
    */
  private def fromDecimalString(w: String): Real = {
    val bd = BigDecimal(w)
    val fuzz = if (isExactlyRepresentable(bd)) None else Some(math.ulp(bd.toDouble))
    new Real(Rational(bd), fuzz flatMap (x => Fuzziness.createAbsFuzz(x)))()
  }

  // Check if a BigDecimal can be exactly represented as a Double
  private def isExactlyRepresentable(bd: BigDecimal): Boolean = {
    if (!bd.isExactDouble) return false

    // Get numerator and denominator
    val (numerator, denominator) = if (bd.scale <= 0) {
      (bd.toBigInt, BigInt(1))
    } else {
      val unscaled = bd.underlying.unscaledValue
      (BigInt(unscaled), BigInt(10).pow(bd.scale))
    }

    // Reduce to lowest terms
    val gcd = numerator.gcd(denominator)
    val reducedDenom = denominator / gcd

    // Check if denominator only has factors of 2 and 5
    var d = reducedDenom
    while (d % 2 == 0) d /= 2
    while (d % 5 == 0) d /= 5

    d == 1
  }

  private val logger = LoggerFactory.getLogger(getClass)

  /**
    * Given instance of `Convertible` for converting a value of type `Real` into another value of type `Real`.
    *
    * This implementation of `Convertible` performs an identity operation, where the given input value
    * is returned as-is without any modifications.
    *
    * @tparam Real the target and source type for conversion
    */
  given Convertible[Real, Real] with
    def convert(witness: Real, u: Real): Real = u

  /**
    * Provides a given instance of the `Convertible` typeclass to enable conversion
    * from an instance of `RationalNumber` to an instance of `Real`.
    *
    * The conversion is exact and carries no fuzz, because both types hold a `Rational`:
    * `RationalNumber` by definition, and `Real` since #689. It used to go through
    * `u.toDouble`, which truncated any value of more than about 16 significant digits while
    * still presenting the result as exact (#707).
    *
    * @define witness the `Real` witness object used as a prototype for the conversion
    * @define u       the source `RationalNumber` instance to be converted to a `Real`
    * @return a new `Real` instance representing the converted `RationalNumber`
    */
  given Convertible[Real, RationalNumber] with
    def convert(witness: Real, u: RationalNumber): Real = Real(u.toRational)

  /**
    * A given instance of the `Convertible` typeclass that provides a conversion
    * from `WholeNumber` to `Real`.
    *
    * The conversion is exact and carries no fuzz: a `WholeNumber` holds a `BigInt`, which is
    * always a `Rational`, and a `Real` holds a `Rational` (#689). It used to go through
    * `u.toDouble`, which above 2^53 could not represent the value at all (#707).
    *
    */
  given Convertible[Real, WholeNumber] with
    def convert(witness: Real, u: WholeNumber): Real = Real(u.toRational)

  /**
    * A given instance of the `Convertible` typeclass for transforming an instance of type `Angle`
    * into a `Real` using a conversion operation.
    *
    * This implementation creates a new `Real` by extracting the numerical value from the `Angle`
    * instance and wrapping it within the `Real` type.
    *
    * NOTE this one goes through a `Double` on purpose, and is not an instance of #707. The
    * conversions from `RationalNumber` and `WholeNumber` above were wrong to do so because those
    * types can state an exact `Rational`; an `Angle` in general cannot, since its value is a
    * multiple of pi. The `Double` here is the honest representation, and `Real.apply(Double)`
    * gives it the fuzz that says so.
    *
    * @param witness an instance of type `Real`, representing additional context for the conversion
    * @param u       the source `Angle` instance to be converted into a `Real`
    * @return a new `Real` instance containing the numerical value derived from the input `Angle`
    */
  given Convertible[Real, Angle] with
    def convert(witness: Real, u: Angle): Real = Real(u.asDouble)


  /**
    * Implicit implementation of the `DyadicOperator` trait for the `Real` type.
    * This operator allows performing dyadic operations on instances of `Real`
    * and its subtypes using a provided function `f` that specifies the operation.
    *
    * @return A `DyadicOperator[Real]` that applies the given operation `f` to two
    *         operands of `Real` and its subtypes, encapsulating the result in a `Try`.
    */
  given DyadicOperator[Real] = new DyadicOperator[Real] {
    def op[B <: Real, Z](f: (Real, B) => Try[Z])(x: Real, y: B): Try[Z] =
      f(x, y)
  }

  /**
    * Provides an instance of `Eq` for the `Real` type, enabling equality comparison between `Real` instances.
    *
    * This instance defines the equality operation for `Real` values by using their `eqv` method,
    * which checks for equivalence. If the equivalence check returns `None`, it defaults to `false`.
    *
    * @return an instance of `Eq[Real]` for comparing `Real` instances
    */
  given Eq[Real] = Eq.instance {
    (x, y) => x.eqv(y).getOrElse(false)
  }

  /**
    * Defines a given instance of the `FuzzyEq` type class for the `Real` type.
    *
    * This instance provides a fuzzy equality implementation for `Real` numbers.
    * Two `Real` instances are considered fuzzily equal if they are strictly equal
    * or if their fuzzy equality (with respect to a specified probability `p`) evaluates to true.
    *
    * @return A `FuzzyEq[Real]` instance enabling fuzzy equality comparisons for `Real`.
    */
  given FuzzyEq[Real] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || x.fuzzyEqv(p)(y).getOrElse(false)
  }

  /**
    
    * Constructs an eager `Real` from a `core.numerical.RealField`, which is the `Field`
    * whose value is a `Number` -- what this class was reached for through before #746 gave the
    * two types different names.
    *
    * @param realField the `core.numerical.RealField` to convert
    * @return an eager `Real` carrying its value and its fuzziness
    */
  // NOTE prefer the Rational that the RealField carries, where it has one, rather than going
  // via its Double. An EXACT `numerical.Number` may still hold a Rational -- only the fuzzy ones
  // were made Double-only by #682 -- and there is no reason to throw that away on the way in.
  def convertFromRealField(realField: numerical.RealField): Real = {
    val fo = realField.asNumber.flatMap(_.fuzz)
    realField.asNumber.flatMap(n => Value.maybeRational(n.nominalValue)) match {
      case Some(r) =>
        new Real(r, fo)()
      case None =>
        new Real(rationalOf(realField.toDouble), fo)()
    }
  }

  /**
    * Creates a `Real` instance with a value of 0 and a default fuzziness level.
    *
    * @return a `Real` representing the value zero with default fuzziness
    */
  val zero: Real = new Real(0, None)(Some("0"))

  /**
    * Returns a `Real` representing the value one with double precision fuzziness.
    *
    * @return a `Real` instance initialized with the numeric value 1 and a default level of fuzziness.
    */
  val one: Real = new Real(1, None)(Some("1"))

  /**
    * Returns a `Real` representing the mathematical constant π (pi)
    * with a default level of fuzziness.
    *
    * @return a `Real` initialized with the value of π and the default fuzziness level
    */
  val pi: Real = apply(Math.PI)

  /**
    * Represents a mathematical concept of positive infinity as a `Real` value.
    *
    * The symbol `∞` is predefined as a `Real` instance, initialized to `Double.PositiveInfinity`
    * with no associated fuzziness. It serves to denote a value that is unbounded in the positive
    * direction within the context of real numbers.
    */
  val infinity: Real = new Real(Rational.infinity, None)(Some(sInfinity))

  /**
    * Represents the mathematical concept of infinity within the `Real` class.
    *
    * This value is an alias for the predefined `infinity` constant in the `Real` class,
    * which signifies a positive infinite quantity. It is typically used in calculations
    * or scenarios where an infinitely large value is required or represented.
    */
  val ∞ : Real = infinity

  /**
    * Represents the Euler-Mascheroni constant, denoted as 𝛾.
    *
    * This value is instantiated as a `Real` and corresponds to the mathematical
    * constant that characterizes the difference between the harmonic series and
    * the natural logarithm. It is widely used in various branches of mathematics
    * including number theory, analysis, and special functions.
    *
    * NOTE **this is the gamma to reach for**: it holds all fifty places of `gammaDigits`, as a
    * `Rational`, and `render` now states all fifty. `core.numerical.Constants.gamma` is the same
    * constant held as a `Double` -- correct there, because `core` carries fuzz on a `Double` by
    * #682's invariant, but sixteen places rather than fifty. The two differ by about 1E-17, which
    * is outside the fuzz either states, so they are not interchangeable; that nothing said which
    * to use was #689's item 2.
    *
    * NOTE gamma is NOT a rational number. A fifty-place decimal is a truncation of an irrational
    * -- whether gamma is even irrational is open -- and holding it as a `Rational` says nothing to
    * the contrary, because a `Real`'s exactness is `fuzz.isEmpty` and not the shape of its value.
    * That is the asymmetry that makes this representation right here and wrong in `core`, where
    * the shape IS the claim. #689's item 3 asked whether the shape wants an "approximation" tag,
    * and falls away by that issue's own terms now that item 1 was answered by a renderer.
    */
  val 𝛾: Real = Real(gammaDigits)

  // NOTE `showFuzzyNumber` was here until #755 -- named for a type this class stopped being --
  // and nothing in any module named it. The rule is declared once, in `Renderable`'s companion.

  /**
    * Provides an implicit implementation of the `Ring` typeclass for the `Real` type.
    *
    * This object supports arithmetic operations (addition, multiplication, and negation)
    * and the retrieval of constants (`zero` and `one`) for the `Real` type, thus
    * conforming to the requirements of the `Ring` algebraic structure.
    *
    * CONSIDER extending Semiring instead (Claude feels that it would be appropriate for fuzzy numbers), (#568)
    * but I don't have a problem with the additive (or multiplicative) inverse.
    */
  implicit object realIsRing extends Ring[Real] with Ordering[Real] {

    /**
      * Adds two Real instances and returns their sum as a new Real.
      *
      * @param x the first Real operand
      * @param y the second Real operand
      * @return the sum of the two Real instances
      */
    def plus(x: Real, y: Real): Real =
      Real(
        value = x.value + y.value,
        fuzz = Fuzziness.combine(x.value.toDouble, y.value.toDouble, relative = false, independent = true)(x.fuzz -> y.fuzz)
      )()

    /**
      * Multiplies two Real instances and returns the result.
      *
      * @param x the first Real instance
      * @param y the second Real instance
      * @return the product of the two Real instances
      */
    def times(x: Real, y: Real): Real =
      Real(
        value = x.value * y.value,
        fuzz = Fuzziness.combine(x.value.toDouble, y.value.toDouble, relative = true, independent = true)(x.fuzz -> y.fuzz)
      )()

    /**
      * Computes the negation of the given fuzzy number.
      *
      * @param x the input fuzzy number to negate
      * @return the negated fuzzy number
      */
    def negate(x: Real): Real =
      x.copy(value = -x.value)(None)

    /**
      * Computes the multiplicative inverse of a given `Real` number.
      * If the input value is zero, the operation returns `None` since zero
      * does not have a multiplicative inverse. Otherwise, the method returns
      * an `Option` containing a new `Real` instance representing the inverse.
      *
      * @param x the input `Real` number for which the inverse is to be calculated
      * @return an `Option` containing the inverse of the input as a `Real`,
      *         or `None` if the input value is zero
      */
    def inverse(x: Real): Option[Real] = x.value match {
      case v if v.isZero =>
        None
      case v =>
        val maybeFuzz: Option[Fuzziness[Double]] = x.fuzz.flatMap(f => f.normalize(v.toDouble, relative = true))
        Some(Real(1 / v, maybeFuzz)())
    }

    /**
      * Divides one `Real` by another `Real`.
      *
      * NOTE that this method is not defined for `Ring[Real]` because, strictly speaking,
      * fuzzy numbers do not all have a multiplicative inverse.
      *
      * This method performs a division operation between two `Real` instances,
      * producing a new `Real` that represents the result of the division.
      * The operation takes into account the fuzziness of the input numbers.
      *
      * @param x the numerator `Real` (dividend)
      * @param y the denominator `Real` (divisor)
      * @return a `Real` representing the result of dividing `x` by `y`
      */
    def div(x: Real, y: Real): Real =
      (realIsRing.inverse(y) map (z => realIsRing.times(x, z))
        ).getOrElse(new Real(Rational.infinity, Fuzziness.createFuzz(Some(0)))())

    /**
      * Converts an integer value into a `Real` representation.
      *
      * @param n the integer value to be converted
      * @return a `Real` instance representing the given integer
      */
    override def fromInt(n: Int): Real = new Real(Rational(n), None)()

    /**
      * Returns the additive identity element for the `Real` type.
      * The additive identity is the element that, when added to any other element,
      * results in that other element unchanged.
      *
      * @return the additive identity (zero) as a `Real`
      */
    lazy val zero: Real = fromInt(0)

    /**
      * Returns the multiplicative identity element of the `Real` type.
      *
      * @return a `Real` instance representing the value "1"
      */
    lazy val one: Real = fromInt(1)

    /**
      * Parses a given string representation and attempts to convert it into an Option of Real.
      * The method handles parsing errors and exceptional conditions appropriately.
      *
      * @param str the input string to be parsed, representing a potential Real number
      * @return an Option containing the parsed Real if successful, or None if parsing fails
      */
    def parseString(str: String): Option[Real] =
      numerical.FuzzyNumber.parse(str) match {
        // NOTE until #876 this case dropped the fuzz, so a fuzzy string such as 2.5(1) gave an exact Real.
        case Success(numerical.FuzzyNumber(v, PureNumber, fo)) =>
          fromFuzzyPureValue(v, fo)
        case Failure(NonFatal(ex)) =>
          logger.warn(ex.getLocalizedMessage); None
        case Failure(ex) =>
          throw ex
        case _ =>
          logger.warn(s"Real: cannot parse String as Real: $str"); None
      }

    /**
      * Compares two `Real` instances and returns an integer indicating their relative order.
      *
      * @param x the first `Real` instance to compare
      * @param y the second `Real` instance to compare
      * @return an integer value:
      *         - negative if `x` is less than `y`
      *         - zero if `x` is equal to `y`
      *         - positive if `x` is greater than `y`
      */
    def compare(x: Real, y: Real): Int =
      x.compareExact(y) getOrElse
        x.toOldFuzzyNumber.fuzzyCompare(y.toOldFuzzyNumber)
  }

  /**
    * Attempts to construct an `Option[Real]` instance using a provided `Value` and optional fuzziness level.
    * This method converts the given `Value` into a `Double` if possible, and combines it with the specified
    * fuzziness to create a `Real` instance.
    *
    * @param v  the input `Value` to potentially convert into a `Real`
    * @param fo an optional fuzziness level to associate with the created `Real` if the conversion is successful
    * @return an `Option[Real]`, which will contain a `Real` instance if the conversion from `Value` to `Double`
    *         succeeds, or `None` otherwise
    */
  // NOTE as for `convertFromRealField`: take the Rational where the Value has one.
  private def fromFuzzyPureValue(v: Value, fo: Option[Fuzziness[Double]]): Option[Real] =
    Value.maybeRational(v).map(r => new Real(r, fo)()) orElse
        Value.maybeDouble(v).map(x => new Real(rationalOf(x), fo)())

  /**
    * Represents an immutable instance of positive infinity as a `Real`.
    *
    * `Infinity` is a predefined object within the `Real` class hierarchy that
    * symbolizes the mathematical concept of positive infinity. It is constructed
    * using `Double.PositiveInfinity` as the underlying representation and
    * does not associate any fuzziness with its value.
    *
    * This object can be used in computations requiring an explicit representation
    * of positive infinity.
    *
    * @see [[Real]]
    */
  object Infinity extends Real(Rational.infinity, None)()
}

