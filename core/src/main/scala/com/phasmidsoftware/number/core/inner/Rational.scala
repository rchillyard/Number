/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Rational.{NaN, bigNegOne, bigOne, bigZero, half, minus, one, rootOfBigInt, times, toInts, toTryWithRationalException}
import com.phasmidsoftware.number.core.misc.FP.*
import com.phasmidsoftware.number.core.inner.Notation.{RepeatClose, RepeatOpen, sHalf, sInfinity, sMinusInfinity, sNaN, vulgarFractions}
import com.phasmidsoftware.number.core.inner.RationalParser

import java.lang.Math.*
import scala.annotation.tailrec
import scala.language.implicitConversions
import scala.util.matching.Regex
import scala.util.{Failure, Success, Try}

/**
  * `Rational`: a case class that represents rational numbers by a `BigInt` numerator and a `BigInt` denominator.
  * The numerator (`n`) and the denominator (`d`) may not share a common factor:
  * if you try to construct a `Rational` with `new` where there is a common factor,
  * then an exception will be thrown.
  * However, all the `apply` methods ensure valid `Rational` instances by factoring out any common factors.
  * Similarly, the denominator may not be negative: again, the apply methods will take care of this situation.
  * This is the reason that the constructor of `Rational` is marked package-private.
  *
  * The domain of `Rational` includes values with a zero value in the denominator and any numerator (either -ve or +ve infinity)
  * as well as the value with 0 as both the numerator and denominator (`NaN`).
  *
  * NOTE: `Rational` used to extend `NumberLike`, and used to declare `asNumber: Option[Number]`
  * with it. Both were removed in 1.12.0 (#653). `NumberLike` had exactly two implementors,
  * `Rational` and `trait Numerical`, so `Rational` was the only one of them outside the numeric
  * tower; nothing anywhere used a `Rational` *through* the trait, and the four `case r: Rational`
  * branches in matches on a `NumberLike` were dead the moment it stopped being one. `asNumber`
  * was `Some(this)`, which typechecked only via the implicit conversion the companion offered,
  * so it was a second spelling of that conversion.
  *
  * NOTE: #653 did not on its own make `core` acyclic, and #652 finished the job. What was left
  * tying this package to the numeric tower was that one implicit conversion, `convertToNumber`,
  * which has moved up into `object Number` as `rationalToNumber`. `Rational` names nothing in
  * `core.numerical` any more: this file imports nothing from it, and `core.inner` as a whole now
  * depends only on `core.misc` and `core.parse`. `packageGraphKnownCycles` in `build.sbt` no
  * longer lists `{core.inner, core.numerical}`, and `packageGraphCheck` will fail if it comes
  * back. See `docs/architecture/package-dependencies.md`, #631 and #652.
  *
  * @author scalaprof
  */
case class Rational private[inner](n: BigInt, d: BigInt) {

  // Pre-conditions

  // NOTE: ensure that the denominator is non-zero, or the numerator is zero.
  require(d.signum >= 0 || (n.signum == 0 && d == bigNegOne), s"Rational denominator is negative: $d")

  // NOTE: ensure that the numerator and denominator are relatively prime.
  require(n == bigZero && d == bigZero || n.gcd(d) == 1, s"Rational($n,$d): arguments have common factor: ${n.gcd(d)}")

  /**
    * The absolute value of `this Rational`.
    * If the sign of `this` is negative, the result will be the negation of `this`.
    * Otherwise, it will return the `Rational` itself.
    */
  lazy val abs: Rational =
    if (signum < 0) negate else this
  /**
    * The square root of `this` `Rational`.
    *
    * This is achieved by raising `this` to the power of 1/2.
    *
    * @return `Success` containing the square root if it can be calculated,
    *         otherwise `Failure` containing an explanation of why the calculation failed.
    */
  lazy val sqrt: Try[Rational] =
    power(half)
  /**
    * The value of `n.signum`.
    * NOTE that `d` is non-negative for all values in the domain of `Rational` except for negative zero.
    */
  lazy val signum: Int =
    n.signum

  /**
    * Returns this rational value divided by two.
    */
  lazy val halve: Rational = this * Rational.half

  /**
    * Adds a BigInt value to this Rational number.
    *
    * @param that The BigInt value to be added to this Rational.
    * @return A new Rational representing the sum of this Rational and the given BigInt.
    */
  def +(that: BigInt): Rational =
    this + Rational(that)

  /**
    * Adds this Rational number to another Rational number.
    *
    * @param that The Rational number to add to this Rational number.
    * @return A new Rational number representing the sum of the two Rational numbers.
    */
  def +(that: Rational): Rational =
    Rational.plus(this, that)

  /**
    * Negates the current Rational number.
    * NOTE this IS used, whatever the compiler thinks.
    *
    * @return A new Rational instance representing the negation of this Rational number.
    */
  def unary_- : Rational = negate

  /**
    * Adds a Long value to this Rational number and returns the resulting Rational.
    *
    * @param that the Long value to be added to this Rational number
    * @return a new Rational representing the sum of this Rational and the given Long value
    */
  def +(that: Long): Rational =
    this + Rational(that)

  /**
    * Subtracts a `BigInt` value from this `Rational` number and returns the resulting `Rational`.
    *
    * @param that the `BigInt` value to subtract from this `Rational`
    * @return the result of the subtraction as a `Rational`
    */
  def -(that: BigInt): Rational =
    this - Rational(that)

  /**
    * Subtracts the given Rational number from this Rational number and returns the result.
    *
    * @param that the Rational number to be subtracted from this Rational number
    * @return a new Rational representing the result of the subtraction
    */
  def -(that: Rational): Rational =
    minus(this, that)

  /**
    * Multiplies this Rational number by the given BigInt and returns the result as a new Rational.
    *
    * @param that the BigInt to multiply this Rational by
    * @return a new Rational resulting from the multiplication
    */
  def *(that: BigInt): Rational =
    this * Rational(that)

  /**
    * Multiplies this `Rational` instance by the provided `Short` value, producing a new `Rational` instance.
    *
    * @param that the `Short` value to multiply with this `Rational`
    * @return a new `Rational` instance representing the product of this `Rational` and the provided `Short`
    */
  def *(that: Short): Rational =
    this * Rational(that)

  /**
    * Divides the current `Rational` instance by the given `Long` value and
    * returns a new `Rational` instance representing the result.
    *
    * @param that the `Long` value to divide the current `Rational` instance by
    * @return a new `Rational` instance resulting from the division
    */
  def /(that: Long): Rational =
    this / Rational(that)

  /**
    * Divides this Rational number by another Rational number.
    *
    * @param that the Rational number to divide by
    * @return a new Rational number representing the result of the division
    */
  def /(that: Rational): Rational =
    this * that.invert

  /**
    * Multiplies this Rational number by another Rational number.
    *
    * @param that the Rational number to multiply with this Rational number
    * @return a new Rational number representing the product of this Rational number and the given Rational number
    */
  def *(that: Rational): Rational =
    times(this, that)

  /**
    * Inverts the numerator and the denominator of a Rational number.
    *
    * @return A new Rational instance with the numerator and denominator swapped.
    */
  lazy val invert: Rational =
    Rational(d, n)

  /**
    * Raises this Rational number to the power of the given exponent.
    * NOTE: this is not the caret symbol (that operator is deprecated).
    *
    * @param that the exponent to which this Rational number will be raised
    * @return a new Rational representing the result of raising this Rational to the given exponent
    */
  def ∧(that: Int): Rational =
    power(that)

  /**
    * Method to calculate the value of this Rational raised to the power of `p`.
    *
    * @param p an Int which may be negative, zero, or positive.
    * @return this raised to the power of `p`.
    */
  def power(p: Int): Rational = {
    @tailrec def inner(r: Rational, x: Int): Rational =
      if (x == 0) r else inner(r * this, x - 1)

    if (p == 0) one
    else if (p == 1 || isUnity) this
    else {
      val rational = inner(one, math.abs(p))
      if (p > 0) rational
      else rational.invert
    }
  }

  /**
    * Checks if the number is equal to one and is a whole number.
    *
    * @return true if the number is exactly one and is a whole number, false otherwise
    */
  lazy val isUnity: Boolean = n == bigOne && isWhole

  // Other methods appropriate to Rational

  /**
    * Raises this Rational number to the power of the given Rational number.
    *
    * @param that the Rational number representing the exponent
    * @return a Try containing the resulting Rational number if the operation is successful,
    *         or a Failure if an error occurs during the calculation
    */
  def ∧(that: Rational): Try[Rational] = power(that)

  /**
    * Method to determine what `Representation`, if there is such, this `NumberLike` object is based on.
    *
    * @return an optional `Representation`.
    */
  lazy val maybeRep: Option[Representation] = Some(PureNumber)

  /**
    * Determines if the value is negative.
    *
    * @return true if the value is negative, false otherwise.
    */
  lazy val isNegative: Boolean = signum < 0

  /**
    * Determines if the number is zero and is a whole number.
    *
    * @return true if the number is zero and is a whole number, otherwise false
    */
  lazy val isZero: Boolean = n == bigZero && isWhole

  /**
    * Method to determine if this NumberLike object is exact.
    * For instance, Number.pi is exact, although if you converted it into a PureNumber, it would no longer be exact.
    *
    * @return true if this NumberLike object is exact in the context of No representation, else false.
    */
  lazy val isExact: Boolean = !(isInfinite || isNaN)

  /**
    * Determines if the Rational object represents "not a number" (NaN).
    *
    * @return true if the Rational is both zero and infinite, indicating an undefined result; false otherwise.
    */
  lazy val isNaN: Boolean = n == bigZero && d == bigZero

  /**
    * Returns an optional integer representation of this `Rational`.
    * If the `Rational` is not a whole number or is too large for `Int`, `None` is returned.
    *
    * @return an `Option[Int]`.
    */
  lazy val maybeInt: Option[Int] =
    if (isWhole) Rational.toInt(this).toOption else None

  /**
    * Determines if the number is a whole number.
    *
    * @return true if the number is equal to the mathematical representation of one; false otherwise.
    */
  lazy val isWhole: Boolean = d == bigOne

  /**
    * Method to convert `this` `Rational` into an `Int`.
    * It is better to use `maybeInt`.
    *
    * NOTE this will throw an exception if `this` `Rational` is not whole or its numerator is too large for an `Int`.
    *
    * @return an `Int`.
    */
  lazy val toInt: Int = recover(Rational.toInt(this))

  /**
    * Method to determine if this Rational can be represented exactly as a decimal string.
    *
    * NOTE: re: (fixed) Issue #85
    * It's inappropriate to look for prime factors of very large numbers just to determine
    * if we can represent this Rational as a decimal.
    *
    * Originally, the code here was as follows:
    * denominatorPrimeFactors.map(_.toBigInt).sorted.distinct.filterNot(x => x == bigTwo).forall(x => x == bigFive)
    *
    * NOTE the replacement for that asked whether 2 OR 5 divides the denominator, which is cheap
    * but answers a different question: it said `true` for 1/6, 1/12 and 1/15, and for infinity,
    * since 2 divides 0 (#742). This divides out every factor of 2 (one shift) and of 5 (at most
    * log5(d) divisions) and asks whether 1 remains. That is the true answer, and there is no
    * factorisation in it, so it is not what #85 objected to.
    *
    * @return true if the denominator is non-zero and its prime factors include only 2 and/or 5.
    */
  lazy val isDecimal: Boolean =
    d.signum != 0 && {
      @tailrec def withoutFives(x: BigInt): BigInt = if (x % 5 == 0) withoutFives(x / 5) else x

      val m = d.abs
      withoutFives(m >> m.lowestSetBit) == bigOne
    }

  /**
    * Method to optionally convert `this` `Rational` into an `Option[Long]`.
    *
    * @return an `Option[Long]`.
    */
  lazy val maybeLong: Option[Long] = Rational.toLong(this).toOption

  /**
    * Converts the current instance of `Rational` to its `Long` representation.
    * If the conversion is not possible, it attempts to recover from the failure.
    * NOTE this will throw an exception if `this` `Rational` is not whole or its numerator is too large for a `Long`.
    *
    * @return the long representation of the `Rational` value.
    */
  lazy val toLong: Long = recover(Rational.toLong(this))

  /**
    * Method to convert `this` `Rational` into a `BigInt`.
    * It is better to use `Rational.toBigInt`.
    *
    * NOTE this will throw an exception if `this` `Rational` is not whole.
    *
    * @return a `BigInt`.
    */
  lazy val toBigInt: BigInt = recover(Rational.toBigInt(this))

  /**
    * Converts this `Rational` instance to its `Float` representation.
    *
    * @return a `Float` value representing this `Rational`.
    */
  lazy val toFloat: Float = Rational.toFloat(this)

  /**
    * Returns an optional `Double` representation of this `Rational`.
    * The method checks if the `Rational` can be exactly represented as a `Double`. If so, it converts the value to `Double` and returns it wrapped in `Some`.
    * Otherwise, it returns `None`.
    *
    * @return an `Option[Double]`, `Some(Double)` if the `Rational` can be exactly represented as a `Double`, otherwise `None`.
    */
  lazy val maybeDouble: Option[Double] = Option.when(isExactDouble)(toDouble)

  /**
    * Converts this `Rational` instance into a `Double` representation.
    *
    * @return the `Double` value of this `Rational`.
    */
  lazy val toDouble: Double = Rational.toDouble(this)

  /**
    * Determines if this `Rational` can be exactly represented as a `Double`.
    *
    * @return `true` if the `Rational` can be precisely converted to a `Double`, otherwise `false`.
    */
  lazy val isExactDouble: Boolean = toBigDecimal.exists(_.isExactDouble)

  /**
    * Converts this `Rational` to an `Option[BigDecimal]` if it can be exactly represented as a decimal.
    * If the `Rational` can be precisely represented as a `BigDecimal`, it is returned wrapped in `Some`.
    * Otherwise, `None` is returned.
    *
    * NOTE the division is Java's, with NO `MathContext`, which is what makes this exact: it yields
    * the full expansion where one terminates and throws where one does not. Scala's `/`, which
    * `forceToBigDecimal` still uses, takes its `MathContext` from the LEFT operand, so the quotient
    * was rounded to the number of digits in the NUMERATOR. That is a silent and arbitrary limit:
    * gamma's numerator has 49 digits where its expansion needs 50, so `renderLossless` lost gamma's
    * last place, while phi's 104 places survived only because its numerator happens to be longer.
    * Worse than losing a digit, it ROUNDED, so a value ending `...08` was rendered `...1` -- a
    * digit that appears nowhere in the number, from a method whose contract is exactness (#689).
    *
    * NOTE `isDecimal` used to ask only whether 2 or 5 divides the denominator, so it said `true`
    * for 1/6, and this division was what refused it: 1/6 had come back as a rounded 34-digit
    * decimal before #689. `isDecimal` is now the true test (#742), so the division can no longer
    * throw, and the `Try` is a guard rather than the deciding test. Infinity is tested FIRST
    * because `isDecimal` is now false for it, and it must still throw here, as it always has.
    *
    * @return an `Option[BigDecimal]`, where `Some(BigDecimal)` represents the exact conversion,
    *         or `None` if the `Rational` cannot be exactly represented.
    */
  lazy val toBigDecimal: Option[BigDecimal] =
    if (isInfinite || !isDecimal) // #921: infinity used to throw, though the result is an Option
      None
    else
      Try(BigDecimal(new java.math.BigDecimal(n.bigInteger).divide(new java.math.BigDecimal(d.bigInteger)))).toOption

  /**
    * Renders this `Rational` as a plain decimal String with exactly `places` digits after the
    * point, rounding HALF_EVEN where the expansion is longer or does not terminate at all.
    *
    * Unlike `renderApproximate`, this does NOT go through a `Double`, so it can state more places
    * than a `Double` holds -- which is the whole point of its one caller, `algebra.eager.Real.render` for a value
    * whose fuzz is finer than double precision (#689).
    *
    * @param places the number of digits required after the decimal point; negative is rejected.
    * @return `Some(s)`, or `None` for a non-finite `Rational` or a negative `places`.
    */
  def renderToPlaces(places: Int): Option[String] =
    if (places >= 0 && !isInfinite && !isNaN)
      Try(new java.math.BigDecimal(n.bigInteger)
          .divide(new java.math.BigDecimal(d.bigInteger), places, java.math.RoundingMode.HALF_EVEN)
          .toPlainString).toOption
    else
      None

  /**
    * Method to get the xth power of this `Rational`, exactly.
    *
    * @param x the power (any `Rational`) whose numerator and denominator can each be represented by an `Int`.
    * @return `Success(...)` if the result can be calculated exactly, else `Failure`.
    */
  def power(x: Rational): Try[Rational] = for {
    p <- toTryWithRationalException(Rational.toInt(x.n), s"power($x): numerator is not an Int")
    r <- toTryWithRationalException(Rational.toInt(x.d), s"power($x): denominator is not an Int")
    z <- toTryWithRationalException(power(p).root(r), s"power($x): cannot calculate result exactly")
  } yield z

  /**
    * Converts the Rational number to a BigDecimal representation.
    * If the Rational number represents infinity, an exception is thrown.
    *
    * @return A BigDecimal representing the Rational number.
    * @note Throws RationalException if the Rational number is infinity.
    */
  lazy val forceToBigDecimal: BigDecimal =
    if (!isInfinite)
      BigDecimal(n) / BigDecimal(d)
    else
      throw RationalException(s"cannot convert infinity to BigDecimal: $this")

  /**
    * Method to determine if the given Rational represents an infinity (positive or negative).
    *
    * @return true if the denominator is zero; false otherwise.
    */
  lazy val isInfinite: Boolean =
    d == bigZero && n != bigZero

  /**
    * Method to get the xth root of this Rational.
    * Note that it is not guaranteed to result in an exact value.
    *
    * @param x       the root to be taken, for example, for the cube root, we set x = 3.
    * @param epsilon if defined, this represents an acceptable error in the calculation (defaults to None).
    * @return an (optional) Rational result which is the exact root.
    *         In the event that it's not possible to get the exact root, then None is returned.
    */
  def root(x: Int, epsilon: Option[Double] = None): Option[Rational] =
    if (x == 1 || isUnity)
      Some(this)
    else if (x <= 0)
      None
    else
      (n, d, x, epsilon) match {
        case (_, `bigOne`, 2, Some(e)) =>
          Rational.doSpecialSquareRoot(n, e)
        case _ =>
          for (a <- rootOfBigInt(n, x); b <- rootOfBigInt(d, x)) yield Rational(a, b)
      }

  /**
    * Compares this `Rational` instance with another `Rational` instance and determines their relative order.
    *
    * @param other the `Rational` instance to compare with this instance
    * @return an `Int` value:
    *         - Negative if this instance is less than the other instance,
    *         - Zero if they are equal,
    *         - Positive if this instance is greater than the other instance
    */
  def compare(other: Rational): Int = Rational.compare(this, other)

  /**
    * Renders this `Rational` for the user: the same as `renderLossless`, which picks the most
    * readable notation that loses nothing. With the default settings, in order of preference:
    *  - a vulgar fraction such as ½ or -¾;
    *  - a whole number;
    *  - a terminating decimal, in Java's E notation when it is very small or large;
    *  - `n/d` when it is at most `Notation.fractionWidth` characters, such as 22/7 (#1024);
    *  - a repeating decimal such as 0.00000000<3>, whose `n/d`, 1/300000000, would be wider;
    *  - `n/d` when none of those will do.
    *
    * So a terminating decimal is always written as one, and a short fraction as `n/d`. To
    * insist on a decimal, use `renderToPlaces`, which rounds HALF_EVEN to the given number of
    * places, or `toBigDecimal`, which is exact but `None` where the expansion does not terminate.
    * To insist on a ratio, use `toRationalString` (#272).
    *
    * NOTE until 1.13.0 this went through `renderConditional(true)` and fell back to `toString` when
    * the flag it returned was false. The flag was never false, so the fallback could not run (#273).
    *
    * @return a lossless String representation of this Rational.
    */
  lazy val render: String = renderLossless

  /**
    * Represents the fractional string format of the object as "numerator/denominator".
    * Converts the values of `n` (numerator) and `d` (denominator) to a string.
    * The result is a lazily evaluated string construction.
    */
  lazy val toRationalString = s"$n/$d"

  /**
    * Applies a sign to this `Rational` based on the given boolean value.
    * If the value is `true`, it negates the current `Rational`, otherwise, it returns the original instance.
    *
    * @param negative a boolean indicating whether the `Rational` should be negated (`true`) or left as is (`false`)
    * @return a `Rational` instance with the applied sign
    */
  def applySign(negative: Boolean): Rational =
    if (negative)
      negate
    else
      this

  /**
    * Computes the negation of this Rational number.
    *
    * @return A new Rational instance representing the additive inverse of this Rational.
    */
  lazy val negate: Rational = Rational.negate(this)

  /**
    * Applies an integer exponent to this `Rational` instance.
    *
    * @param exponent the exponent to which this `Rational` will be raised. It can be positive, negative, or zero.
    * @return a new `Rational` that is the result of raising this `Rational` to the given `exponent`.
    */
  def applyExponent(exponent: Int): Rational =
    this * Rational.exponent(exponent)

  /**
    * Method to determine the Mediant of two rational numbers.
    * See Wikipedia: Mediant (Mathematics).
    * The result will always be intermediate in value to this and other.
    * The Mediant plays a role in the Farey Sequence (see Wikipedia) and thus can be used to approximate
    * an irrational number as a rational number.
    *
    * @param other the other number.
    * @return the mediant of this and other.
    */
  def mediant(other: Rational): Rational =
    if (signum >= 0 && other.signum >= 0 && !isInfinite && !other.isInfinite)
      Rational(n + other.n, d + other.d)
    else
      NaN

  /**
    * Converts the Rational object to its string representation.
    * Rational numbers are represented as "numerator/denominator" or "numerator" if the denominator is 1.
    *
    * @return A string representation of the Rational object.
    */
  override lazy val toString: String = this match {
    case r: Rational if r == half =>
      sHalf
    case _ if isNaN =>
      sNaN
    case Rational(n, `bigZero`) =>
      if (n > 0) sInfinity else sMinusInfinity
    case Rational(top, Rational.bigOne) =>
      s"$top"
    case Rational(top, bottom) =>
      s"$top/$bottom"
  }

  /**
    * Renders a string representation of the object either exactly or approximately,
    * depending on the constraints of the provided parameters.
    *
    * @param maxLength   The maximum length of the resulting string representation.
    * @param maybePlaces An optional parameter specifying the number of decimal places to use for rendering.
    *                    If not provided, a default value is inferred based on the constraints.
    * @return A string representation of the object padded to the specified maximum length.
    *         Throws an exception if the representation cannot fit within the constraints.
    */
  def renderApproximate(maxLength: Int, maybePlaces: Option[Int] = None): String = {
    val w = renderLossless
    if (w.length <= maxLength && maybePlaces.isEmpty) w.padTo(maxLength, ' ') else {
      val x = toDouble
      val places = maybePlaces getOrElse maxLength - x.toInt.toString.length - 1
      if (places < 0) throw RationalException(s"renderApproximate: $this cannot be rendered in $maxLength characters")
      val result = String.format(s"%$maxLength.${places}f", roundDouble(x, places))
      if (result.length > maxLength) throw RationalException(s"renderApproximate: $this cannot be rendered in $maxLength characters with $places places")
      if (result.length < maxLength) " " * (maxLength - result.length) + result else result
    }
  }

  /**
    * Rounds a given double value to the specified number of decimal places.
    *
    * @param x      The double value to be rounded.
    * @param places The number of decimal places to round to.
    * @return The rounded double value.
    */
  private def roundDouble(x: Double, places: Int) = {
    val factor: Double = math.pow(10, places)
    math.round(x * factor) / factor
  }

  /**
    * Renders this `Rational` in whichever notation represents it WITHOUT LOSS, preferring the most
    * readable: a vulgar fraction, a whole number, a terminating decimal, a repeating-decimal form,
    * and `n/d` only when none of those will do -- with the default settings, which can force `n/d`,
    * avoid the glyphs, or shorten the longest period (#927). For a `Rational` other than the
    * non-finite ones, `Rational(result)` recovers `this`; that is the guarantee, and the reason
    * for the name. To render as a rational number specifically, use `toString`.
    *
    * NOTE until #764 the last resort was a private `asString`, which gave `n/d` only for a
    * denominator up to an "arbitrary limit of one hundred thousand" and otherwise
    * `forceToBigDecimal.toString` with an ellipsis: 1/100003 and 1/999983 came out as 41 digits and
    * `...`, which `Rational.parse` cannot read. The limit had nothing to do with whether the result
    * was lossless, and the truncated form is the one thing this method must never return.
    *
    * NOTE this was `renderExact` until #745, and the rename is not cosmetic. Throughout this
    * library *exact* means "carries no fuzz" -- `isExact`, `ExactNumber`, `Valuable.isExact` --
    * and a `Rational` is ALWAYS exact in that sense, so the word could not have been describing
    * the value; it was describing the rendering, which is a different property. The two senses met
    * on one line in `Real.render`, which reads `if fuzz.isEmpty then value.renderLossless`, where
    * `fuzz.isEmpty` IS the exactness test.
    *
    * NOTE and the old name asserted a guarantee this method did not keep. Until #689 it rounded:
    * `toBigDecimal` inherited its `MathContext` from the numerator, so an expansion needing more
    * significant digits than the numerator had was rounded to fit, and gamma's fiftieth place
    * disappeared. The test beside it in `RationalSpec` carried the comment "why doesn't this end
    * in a 2?" directly above an assertion of the value that had lost the 2. A name is not a test,
    * and this one had been read as one for years.
    *
    * NOTE `renderConditional(exact: Boolean): (String, Boolean)` stood beside this until 1.13.0.
    * Its flag was a third sense of the word and was always `true`, so it always returned
    * `(renderLossless, true)`, and it was deleted rather than retyped (#273).
    *
    * @return a lossless String representation of this Rational.
    */
  lazy val renderLossless: String =
    renderLossless(Notation.rationalStyle, Notation.useVulgarFractions, Notation.longestPeriod, Notation.fractionWidth)

  /**
    * Renders this `Rational` without loss in a given style (#927), with the setting
    * `number.render.fraction-width` for the width of a fraction in the `Auto` style (#1024).
    *
    * @param style         the style for a value that is not whole.
    * @param vulgar        whether to use a vulgar-fraction glyph where there is one.
    * @param longestPeriod the longest period written as a repeating decimal.
    * @return a lossless String representation of this Rational.
    */
  def renderLossless(style: RationalStyle, vulgar: Boolean, longestPeriod: Int): String =
    renderLossless(style, vulgar, longestPeriod, Notation.fractionWidth)

  /**
    * Renders this `Rational` without loss in a given style (#927, #1024): `renderLossless` is this
    * with the settings `number.render.rational-style`, `vulgar-fractions`, `longest-period` and
    * `fraction-width`.
    *
    * Whatever the style, a whole number is written as one, and NaN and the infinities as their
    * symbols. Then, in order:
    *  - with `vulgar`, a vulgar-fraction glyph where there is one, ⅓, or a minus sign and one, -¾;
    *  - in the `Fraction` style, `n/d`;
    *  - in the `Decimal` style, a terminating decimal, 0.125, or a repeating one, 0.<142857>, whose
    *    period is at most `longestPeriod`; and `n/d` where there is neither;
    *  - in the `Auto` style, as `Decimal`, except that a repeating decimal is written `n/d`, 22/7,
    *    where that is at most `fractionWidth` characters.
    *
    * @param style         the style for a value that is not whole.
    * @param vulgar        whether to use a vulgar-fraction glyph where there is one.
    * @param longestPeriod the longest period written as a repeating decimal.
    * @param fractionWidth the widest `n/d`, sign included, that the `Auto` style writes in place of a
    *                      repeating decimal.
    * @return a lossless String representation of this Rational.
    */
  def renderLossless(style: RationalStyle, vulgar: Boolean, longestPeriod: Int, fractionWidth: Int): String = this match {
    case _ if isNaN =>
      sNaN
    case _ if isZero && d < 0 =>
      "-0"
    case _ if isInfinite =>
      if (n > 0) sInfinity else sMinusInfinity
    case _ if isWhole =>
      toBigInt.toString
    case `half` if vulgar =>
      sHalf
    case VulgarFraction(w) if vulgar =>
      w
    // NOTE a negative fraction with a glyph renders as a minus sign and the glyph, -¾, rather than
    // as the decimal -0.75 or the repeating -0.<3>; the sign is the ASCII hyphen-minus that every
    // other negative value is rendered with (#835).
    case _ if vulgar && signum < 0 && VulgarFraction.unapply(negate).isDefined =>
      "-" + negate.renderLossless(style, vulgar, longestPeriod, fractionWidth)
    case _ if style == RationalStyle.Fraction =>
      toRationalString
    case _ if isExactDouble =>
      toDouble.toString
    case _ =>
      findRepeatingSequence match {
        // NOTE in the Auto style a short fraction is written n/d, 22/7 rather than 3.<142857> (#1024).
        case Success(Rational.repeatingDecimals(_, _)) if style == RationalStyle.Auto && toRationalString.length <= fractionWidth =>
          toRationalString
        // NOTE a period longer than longestPeriod is written n/d, not as that many digits (#926, #927).
        case Success(w@Rational.repeatingDecimals(_, period)) =>
          if period.length <= longestPeriod then w else toRationalString
        case Success(w) =>
          w
        case _ =>
          toBigDecimal match {
            case Some(x) =>
              x.toString
            case None =>
              toRationalString
          }
      }
  }

  // NOTE: `asNumber: Option[Number]` was declared here, as `Some(this)`, until 1.12.0 (#653).
  // It came from `NumberLike`, which `Rational` no longer extends, and it typechecked only by
  // applying the implicit conversion to `this`. To get a `Number` from a `Rational`, use
  // `Number(r)`, or `Number.rationalToNumber`, which is implicit (#652).

  /**
    * Converts a number to a percentage representation with a specified number of decimal places.
    *
    * The result is at least `4 + places` characters before the percent sign, padded on the left, and
    * wider where the percentage needs it: 1000 renders as 100000.00% at two places, where it used
    * to throw (#945).
    *
    * @param places The number of decimal places to include in the percentage representation.
    * @return A string representation of the number as a percentage with the specified number of decimal places.
    */
  def renderAsPercent(places: Int): String = {
    val percent = this * 100
    val needed = String.format(s"%.${places}f", roundDouble(percent.toDouble, places)).length
    percent.renderApproximate(math.max(4 + places, needed), Some(places)) + Percent
  }

  /**
    * Multiplies this Rational number by a given Long value and returns the result as a new Rational number.
    *
    * @param that the Long value to multiply with this Rational number
    * @return a new Rational number representing the product of this Rational number and the given Long value
    */
  def *(that: Long): Rational = this * Rational(that)

  /**
    * The decimal expansion of this `Rational`, with any repeating part between
    * `Notation.RepeatOpen` and `Notation.RepeatClose`: for example, `0.08<3>` for a twelfth.
    * See `Rational.findRepeatingSequence` for the construction and its one limit.
    *
    * @return a `Success` of the expansion, or of `∞` or `-∞` for an infinite `Rational`; or a
    *         `Failure` if this is NaN, if the expansion terminates, or if the period is longer than
    *         `Rational.MAX_REPEATING_DIGITS`.
    */
  lazy val findRepeatingSequence: Try[String] = Rational.findRepeatingSequence(n, d)
}

/**
  * Companion object to `Rational`.
  * Represents a Rational number, with various methods for conversion, approximation, and utility.
  * Provides a rich set of operations and utilities to handle rational numbers, convert data types,
  * and manage normalization. Rational numbers are represented as fractions with BigInt numerator
  * and denominator.
  *
  * Fields:
  * - bigZero: Commonly used representation for Rational zero.
  * - bigOne: Commonly used representation for Rational one.
  * - bigTwo: Commonly used representation for Rational two.
  * - bigThree: Commonly used representation for Rational three.
  * - bigFour: Commonly used representation for Rational four.
  * - bigFive: Commonly used representation for Rational five.
  * - bigSeven: Commonly used representation for Rational seven.
  * - bigNegOne: Commonly used representation for Rational negative one.
  * - bigTen: Commonly used representation for Rational ten.
  * - zero: Rational representation for zero.
  * - infinity: Positive infinity in Rational form.
  * - negInfinity: Negative infinity in Rational form.
  * - one: Rational representation for one.
  * - ten: Rational representation for ten.
  * - two: Rational representation for two.
  * - half: Rational representation for one-half.
  * - NaN: Represents "Not a Number" in Rational form.
  * - negZero: Represents negative zero in Rational form.
  * - negZeroDouble: Represents negative zero as a Double in Rational form.
  * - pi_5000: Predefined Rational representation of π/5000.
  * - squareRoots: A collection of predefined square root values in Rational form.
  */
object Rational {

  /**
    * Implicit class RationalOps to allow an Int to be treated as a Rational for the purpose
    * of allowing operations with right-hand Rational arguments or for division by an Int.
    * A particular case is rational division where we must convert the numerator to Rational so that
    * we don't end up with 0 as the result of an Int division.
    *
    * @param x an Int
    */
  implicit class RationalOps(x: Int) {

    /**
      * Method to increment x by r.
      *
      * @param r the addend.
      * @return the result of x + r.
      */
    def +(r: Rational): Rational = Rational(x) + r

    /**
      * Method to multiply x by r.
      *
      * @param r the multiplicand.
      * @return the result of x * r.
      */
    def *(r: Rational): Rational = Rational(x) * r

    /**
      * Computes the multiplicative inverse of the Rational representation of the given integer.
      * The result is equivalent to 1 divided by the Rational value of the integer.
      *
      * @return the inverted Rational representation of the integer.
      */
    lazy val invert: Rational = Rational(x).invert

    /**
      * Method to divide by Rational.
      * We cannot just use "/" as that will bind to Int and result in 0.
      * Therefore, we use the special ":/" operator which will work as long as RationalOps is imported.
      *
      * @param denominator the denominator of the resulting Rational. Any Int will be implicitly converted to a Long.
      * @return the Rational whose value is x/y
      */
    def :/(denominator: Long): Rational = Rational(x, denominator)
  }

  /**
    * Extension methods for creating [[Rational]] values based on interpolated strings.
    */
  extension (sc: StringContext)
    /**
      * Creates a {@code Rational} from the raw interpolated string produced with the supplied arguments.
      *
      * @param args values to substitute into the raw string context
      * @return the resulting {@code Rational}
      */
    def r(args: Any*): Rational = Rational(sc.raw(args *))

  /**
    * Method to approximate an irrational number as a Rational.
    * Application code should always call this method or, preferably, Rational.apply(Double).
    *
    * NOTE: this method is designed for true Doubles, not floating-point representations of decimal numbers.
    * Such decimal numbers should be converted to BigDecimal first using BigDecimal.valueOf(x).
    *
    * CONSIDER what we need here is to pass in a function and a desired Rational result, (#274)
    * and perhaps even the first derivative of the function, so that we can approximate the solution (root) of the function.
    *
    * @param x       the value to approximate.
    * @param epsilon (implicit) the tolerance.
    * @return a Rational such that the difference between the result and x is less than epsilon.
    */
  def approximateAny(x: Double)(implicit epsilon: Tolerance): Rational =
    if (Double.box(x).isNaN)
      NaN
    else if (x.isPosInfinity)
      infinity
    else if (x.isNegInfinity)
      infinity.negate
    else if (x > 0)
      approximatePositive(x)
    else
      approximatePositive(-x).negate

  /**
    * Method to take a Double in the range 0 thru 1 and approximate it by a Rational number
    * to within the given tolerance (epsilon).
    *
    * NOTE: this Farey sequence converges very slowly. In order to put an absolute limit on the recursion
    * (which otherwise might never terminate), we limit the size of the denominator of r1 to be 10E12.
    * It shouldn't matter much whether we test r1 or r2 in this context.
    *
    * @param x       the value to approximate (should be between 0 and 1).
    * @param epsilon (implicit) the tolerance.
    * @return a Rational such that the difference between the result and x is less than epsilon.
    * @note Throws java.lang.IllegalArgumentException if x is not between 0 and 1.
    */
  def approximate(x: Double)(implicit epsilon: Tolerance): Rational = {
    require(x >= 0 && x <= 1, "Call convertDouble instead of approximate")

    @scala.annotation.tailrec
    def inner(r1: Rational, r2: Rational): Rational =
      if (r1.d > epsilon.maxDenom || math.abs(r1.toDouble - x) < epsilon.x)
        r1
      else {
        val mediant: Rational = r1 `mediant` r2
        if (mediant.toDouble > x) inner(r1, mediant)
        else inner(mediant, r2)
      }

    inner(zero, one)
  }

  /**
    * A predefined instance of the `Rational` class representing the value zero.
    * This constant can be used as a default or as a comparison operand
    * in operations involving rational numbers.
    */
  val zero: Rational = Rational(0)
  
  /**
    * A constant value representing the rational number equivalent to 1.
    * It is defined as an instance of the `Rational` class initialized with
    * the value of `bigOne`.
    */
  val one: Rational = Rational(bigOne)
  
  /**
    * Represents the negation of the `Rational` value `one`.
    * The result is a `Rational` object equivalent to -1.
    */
  val negOne: Rational = one.negate
  
  /**
    * Represents a rational number with an infinite value, defined as the
    * inversion of the `zero` rational number.
    */
  val infinity: Rational = zero.invert
  
  /**
    * A Rational number representing the reciprocal of `two`.
    * The `invert` method on the `two` object is used to calculate this value.
    */
  val half: Rational = two.invert
  
  /**
    * Represents the rational number 10 as an instance of the `Rational` type.
    * Utilizes the predefined value `bigTen` to create the `Rational` instance.
    */
  val ten: Rational = Rational(bigTen)
  
  /**
    * Represents the rational number two as a constant of type Rational.
    * It is constructed using `Rational(bigTwo)`, where `bigTwo` presumably
    * signifies the numerical value 2 in a predefined or imported context.
    */
  lazy val two: Rational = Rational(bigTwo)
  
  /**
    * Represents a Not-a-Number (NaN) value as a rational number.
    * It is created by initializing a `Rational` object with both numerator
    * and denominator as zero. This is a special case and does not represent
    * a valid rational number or a real number.
    */
  val NaN = new Rational(0, 0)

  /**
    * converter from Double to Rational.
    *
    * @param x the value.
    * @return a Rational equal to or approximately equal to x.
    * @note Throws java.util.NoSuchElementException because we invoke get on an Option[Rational].
    */
  def convertDouble(x: Double): Rational = recover(createExact(x))

  /**
    * Implicit converter from Long to Rational.
    *
    * @param x the value.
    * @return a Rational equal to x.
    */
  implicit def convertLong(x: Long): Rational = Rational(x)

  /**
    * A constant value representing zero as a BigInt.
    */
  private[inner] lazy val bigZero: BigInt = BigInt(0)
  /**
    * A constant value representing the big integer 1.
    */
  lazy val bigOne: BigInt = BigInt(1)
  /**
    * A constant value representing the number 2 as a BigInt instance.
    */
  private[inner] lazy val bigTwo: BigInt = BigInt(2)

  /**
    * Implicit converter from BigInt to Rational.
    *
    * @param x the value.
    * @return a Rational equal to x.
    */
  implicit def convertBigInt(x: BigInt): Rational = Rational(x)

  /**
    * Represents the number four as a `BigInt` type.
    *
    * This value is immutable and can be used where a `BigInt` representation
    * of the integer 4 is required.
    */
  private[core] val bigFour: BigInt = BigInt(4)
  /**
    * A constant value representing the number five as a `BigInt`.
    */
  private[core] val bigFive: BigInt = BigInt(5)
  /**
    * Represents the integer value 6 as a `BigInt` constant.
    */
  private[core] val bigSix: BigInt = BigInt(6)
  /**
    * A constant value representing the number seven as a BigInt.
    */
  private[core] val bigSeven: BigInt = BigInt(7)
  /**
    * A constant value representing the integer -1 as a BigInt.
    * BigInt is used to hold arbitrarily large or small integer values.
    */
  private[core] lazy val bigNegOne: BigInt = BigInt(-1)
  /**
    * Represents the BigInt value of 10.
    * This can be used in calculations or as a constant reference for
    * operations requiring the integer value 10 in the BigInt context.
    */
  private[inner] lazy val bigTen: BigInt = BigInt(10)

  /**
    * Represents a Rational number with a numerator of `0` and a denominator of `-1`.
    * Although mathematically this simplifies to zero, the negative denominator is retained in this instance.
    * This is the only instance in the domain of Rational with a negative denominator.
    */
  lazy val negZero = new Rational(0, -1)
  lazy val negInfinity: Rational = new Rational(-1, 0)
  lazy val negZeroDouble: Double = "-0.0".toDouble // negative zero as a Double
  private[inner] lazy val pi_5000: Rational = Rational(sPi_5000)
  private[inner] lazy val sPi_5000: String =
    """3.14159265358979323846264338327950288419716939937510582097494459230781640628
      |6208998628034825342117067982148086513282306647093844609550582231725359408128
      |4811174502841027019385211055596446229489549303819644288109756659334461284756
      |4823378678316527120190914564856692346034861045432664821339360726024914127372
      |4587006606315588174881520920962829254091715364367892590360011330530548820466
      |5213841469519415116094330572703657595919530921861173819326117931051185480744
      |6237996274956735188575272489122793818301194912983367336244065664308602139494
      |6395224737190702179860943702770539217176293176752384674818467669405132000568
      |1271452635608277857713427577896091736371787214684409012249534301465495853710
      |5079227968925892354201995611212902196086403441815981362977477130996051870721
      |1349999998372978049951059731732816096318595024459455346908302642522308253344
      |6850352619311881710100031378387528865875332083814206171776691473035982534904
      |2875546873115956286388235378759375195778185778053217122680661300192787661119
      |5909216420198938095257201065485863278865936153381827968230301952035301852968
      |9957736225994138912497217752834791315155748572424541506959508295331168617278
      |5588907509838175463746493931925506040092770167113900984882401285836160356370
      |7660104710181942955596198946767837449448255379774726847104047534646208046684
      |2590694912933136770289891521047521620569660240580381501935112533824300355876
      |4024749647326391419927260426992279678235478163600934172164121992458631503028
      |6182974555706749838505494588586926995690927210797509302955321165344987202755
      |9602364806654991198818347977535663698074265425278625518184175746728909777727
      |9380008164706001614524919217321721477235014144197356854816136115735255213347
      |5741849468438523323907394143334547762416862518983569485562099219222184272550
      |2542568876717904946016534668049886272327917860857843838279679766814541009538
      |8378636095068006422512520511739298489608412848862694560424196528502221066118
      |6306744278622039194945047123713786960956364371917287467764657573962413890865
      |8326459958133904780275900994657640789512694683983525957098258226205224894077
      |2671947826848260147699090264013639443745530506820349625245174939965143142980
      |9190659250937221696461515709858387410597885959772975498930161753928468138268
      |6838689427741559918559252459539594310499725246808459872736446958486538367362
      |2262609912460805124388439045124413654976278079771569143599770012961608944169
      |4868555848406353422072225828488648158456028506016842739452267467678895252138
      |5225499546667278239864565961163548862305774564980355936345681743241125150760
      |6947945109659609402522887971089314566913686722874894056010150330861792868092
      |0874760917824938589009714909675985261365549781893129784821682998948722658804
      |8575640142704775551323796414515237462343645428584447952658678210511413547357
      |3952311342716610213596953623144295248493718711014576540359027993440374200731
      |0578539062198387447808478489683321445713868751943506430218453191048481005370
      |6146806749192781911979399520614196634287544406437451237181921799983910159195
      |6181467514269123974894090718649423196156794520809514655022523160388193014209
      |3762137855956638937787083039069792077346722182562599661501421503068038447734
      |5492026054146659252014974428507325186660021324340881907104863317346496514539
      |0579626856100550810665879699816357473638405257145910289706414011097120628043
      |9039759515677157700420337869936007230558763176359421873125147120532928191826
      |1861258673215791984148488291644706095752706957220917567116722910981690915280
      |1735067127485832228718352093539657251210835791513698820914442100675103346711
      |0314126711136990865851639831501970165151168517143765761835155650884909989859
      |9823873455283316355076479185358932261854896321329330898570642046752590709154
      |8141654985946163718027098199430992448895757128289059232332609729971208443357
      |3265489382391193259746366730583604142813883032038249037589852437441702913276
      |5618093773444030707469211201913020330380197621101100449293215160842444859637
      |6698389522868478312355265821314495768572624334418930396864262434107732269780
      |2807318915441101044682325271620105265227211166039666557309254711055785376346
      |6820653109896526918620564769312570586356620185581007293606598764861179104533
      |4885034611365768675324944166803962657978771855608455296541266540853061434443
      |1858676975145661406800700237877659134401712749470420562230538994561314071127
      |0004078547332699390814546646458807972708266830634328587856983052358089330657
      |5740679545716377525420211495576158140025012622859413021647155097925923099079
      |6547376125517656751357517829666454779174501129961489030463994713296210734043
      |7518957359614589019389713111790429782856475032031986915140287080859904801094
      |1214722131794764777262241425485454033215718530614228813758504306332175182979
      |8662237172159160771669254748738986654949450114654062843366393790039769265672
      |1463853067360965712091807638327166416274888800786925602902284721040317211860
      |8204190004229661711963779213375751149595015660496318629472654736425230817703
      |6751590673502350728354056704038674351362222477158915049530984448933309634087
      |8076932599397805419341447377441842631298608099888687413260472""".stripMargin.replaceAll("""\n""", "")

  /**
    * Represents the integer value 3 as a `BigInt`.
    */
  private[core] lazy val bigThree: BigInt = BigInt(3)
  
  /**
    * Represents the rational number three as a constant of type Rational.
    * It is constructed using `Rational(bigThree)`.
    */
  val three: Rational = Rational(bigThree)
  
  /**
    * A Rational number representing the reciprocal of `three`.
    * The `invert` method on the `three` object is used to calculate this value.
    */
  val third: Rational = three.invert
  
  /**
    * A constant value representing the rational number 4.
    * This is created using the Rational class.
    */
  val four: Rational = Rational(bigFour)
  
  /**
    * Represents a rational number equivalent to one-fourth by
    * inverting the value of `four`.
    *
    * This val performs the inversion of a predefined rational number `four`,
    * resulting in `1/4` or a quarter of a unit.
    */
  val quarter: Rational = four.invert
  
  /**
    * Represents a Rational number with a value equivalent to five.
    * The value is constructed using an underlying representation of `bigFive`.
    */
  val five: Rational = Rational(bigFive)
  
  /**
    * Represents the reciprocal (inverted form) of the `five` Rational number.
    */
  val fifth: Rational = five.invert
  
  /**
    * Represents a rational number instance initialized with the value 9.
    */
  val nine: Rational = Rational(9)

  /**
    * Method to construct a Rational from two BigInt values.
    * NOTE: the this method ensures that the numerator and denominator are normalized.
    *
    * @param n the numerator.
    * @param d the denominator.
    * @return a Rational with the same ratio as n/d.
    */
  def apply(n: BigInt, d: BigInt): Rational = normalize(n, d)

  /**
    * Method to construct a Rational from a BigInt numerator and a Long denominator.
    * NOTE: the this method ensures that the numerator and denominator are normalized.
    *
    * @param n the numerator.
    * @param d the denominator.
    * @return a Rational with the same ratio as n/d.
    */
  def apply(n: BigInt, d: Long): Rational = apply(n, BigInt(d))

  /**
    * Creates a Rational number from the given numerator and denominator values.
    *
    * @param n the numerator of the rational number
    * @param d the denominator of the rational number
    * @return a Rational number representing the fraction n/d
    */
  def apply(n: Long, d: Long): Rational = apply(BigInt(n), d)

  /**
    * Method to construct a Rational from a BigInt.
    *
    * @param n the value.
    * @return a Rational with the same value as n.
    */
  def apply(n: BigInt): Rational = apply(n, bigOne)

  /**
    * Method to construct a Rational from a BigInt with sign defined by "negative".
    *
    * @param n        the value.
    * @param negative if true then the sign of the result will be flipped.
    * @return a Rational with the same value as n.
    */
  def apply(n: BigInt, negative: Boolean): Rational =
    apply(n).applySign(negative)

  /**
    * Creates an exact `Rational` representation of the given `Double` value if possible.
    *
    * NOTE: a non-finite `x` yields a `Failure`. It must be rejected before `BigDecimal.valueOf`,
    * which is `new BigDecimal(Double.toString(x))` and so parses the string "Infinity" and throws
    * a NumberFormatException — from outside the `Try` below, which made this method break its own
    * signature (#601).
    *
    * @param x the `Double` value to be converted to an exact `Rational`
    * @return a `Try` containing the exact `Rational` if the conversion is possible and exact,
    *         or a `Failure` containing an `ArithmeticException` if `x` is not finite, or if the
    *         conversion is not possible or loses precision
    */
  def createExact(x: Double): Try[Rational] =
    if (!x.isFinite)
      Failure(new ArithmeticException(s"Cannot create exact Rational from non-finite Double: $x"))
    else if (x.compare(negZeroDouble) == 0)
      Success(negZero)
    else {
      val bigDecimal = BigDecimal.valueOf(x)
      if (bigDecimal.isDecimalDouble) Try {
        val r = Rational(bigDecimal)
        if (r.toDouble == x)
          r
        else
          throw new ArithmeticException(s"Rational.createExact: $x is not exact")
      }
      else
        Failure(new ArithmeticException(s"Cannot create exact Rational from Double: $x"))
    }

  /**
    * Method to construct a Rational from a Long.
    *
    * @param n the value.
    * @return a Rational with the same value as n.
    */
  def apply(n: Long): Rational = apply(BigInt(n))

  /**
    * Method to construct a Rational from a Long.
    *
    * @param n the value.
    * @return a Rational with the same value as n.
    */
  def apply(n: Int): Rational = apply(BigInt(n))

  /**
    * Method to construct a Rational based on a BigDecimal.
    *
    * @param x the BigDecimal to convert.
    * @return a Rational which is equal to x.
    * @note Throws RationalException if x cannot be represented as a Rational.
    */
  def apply(x: BigDecimal): Rational =
    if (x.scale >= 0) {
      val e = BigDecimal.apply(10).pow(x.scale)
      (for (n <- (x * e).toBigIntExact; d <- e.toBigIntExact) yield Rational(n, d)) match {
        case Some(r) =>
          r
        case None =>
          throw RationalException(s"Rational.apply(BigDecimal): cannot represent $x as a Rational")
      }
    }
    else
      x.toBigIntExact match {
        case Some(b) =>
          Rational(b)
        case None =>
          throw RationalException(s"cannot get value from BigDecimal $x")
      }

  /**
    * Method to construct a Rational based on a String.
    * NOTE: this method is NOT safe. It is much better to invoke parse(w).
    *
    * @param w the String value.
    * @return a Rational corresponding to the value given by w.
    * @note Throws RationalParserException if w is malformed.
    */
  def apply(w: String): Rational =
    // NOTE a minus sign before a glyph, -¾, is what renderLossless gives for a negative fraction (#835).
    val maybeVulgar = w match {
      case s"-$glyph" => VulgarFraction(glyph).map(_.negate)
      case _ => VulgarFraction(w)
    }
    toTry(maybeVulgar)(Failure(new NoSuchElementException)).orElse(parse(w)) match {
      case Success(value) => value
      case Failure(e) => throw e
    }

  /**
    * Creates a new Rational object by applying the given tuple consisting of numerator and denominator.
    *
    * @param t a tuple where the first element is the numerator and the second element is the denominator
    * @return a new Rational object constructed from the provided numerator and denominator
    */
  def apply(t: (Int, Int)): Rational = Rational(t._1, t._2)

  /**
    * Method to construct a Try[Rational] based on a String.
    *
    * @param w the String value.
    * @return either Success(Rational) with value corresponding to the value given by w
    *         or Failure(RationalParserException) if w is malformed.
    */
  def parse(w: String): Try[Rational] = RationalParser.parse(w)

  /**
    * Implicit object which bestows all the Ordering, Numeric, etc. functionality to a Rational.
    */
  implicit object RationalFractional extends RationalIsFractional

  /**
    * Method to yield a Rational exponent (in the sense of the a literal Double: for example 1.0Ex).
    *
    * @param x the power to which we should raise 10.
    * @return 10 raised to the power x, expressed as a Rational.
    */
  def exponent(x: Int): Rational = ten.power(x)

  /**
    * Attempts to convert a Rational value to a Long within the range of Long values.
    *
    * @param x the Rational value to convert to a Long
    * @return a Try containing the Long value if the conversion is successful,
    *         or a Failure if the value is out of range or cannot be converted
    */
  def toLong(x: Rational): Try[Long] =
    narrow(x, Long.MinValue, Long.MaxValue) map (_.toLong)

  /**
    * Narrows a Rational value to a BigInt within the specified range.
    *
    * @param x   the Rational number to be narrowed
    * @param min the minimum bound of the range
    * @param max the maximum bound of the range
    * @return a Try instance containing the narrowed BigInt within the range,
    *         or a Failure if the narrowing operation fails
    */
  private def narrow(x: Rational, min: BigInt, max: BigInt): Try[BigInt] =
    for (b <- toBigInt(x); z <- narrow(b, min, max)) yield z

  /**
    * Converts a `Rational` into a `BigInt`, if it is whole.
    * This is the method that the scaladoc of the instance method `toBigInt` recommends:
    * it returns a `Failure` where that method throws (#275).
    *
    * @param x a Rational.
    * @return a `Success` of the `BigInt` if `x` is whole, else a `Failure` saying whether `x` is infinite or not whole.
    */
  def toBigInt(x: Rational): Try[BigInt] =
    if (x.isWhole)
      Success(x.n)
    else
      Failure(RationalException(s"toBigInt: $x is " + (if (x.isInfinite)
        "infinite" else "not whole")))

  /**
    * This method gets an optional Int from a Rational.
    *
    * @param x a Rational.
    * @return an Option[Int]
    */
  def toIntOption(x: Rational): Option[Int] =
    Option.when(x.isWhole && x.n.isValidInt)(x.n.toInt)

  /**
    * Method to get the (integral) xth root of b.
    *
    * @param b a BigInt.
    * @param x an Int.
    * @return an optional BigInt which, when raised to the power of x, equals b.
    */
  def rootOfBigInt(b: BigInt, x: Int): Option[BigInt] =
    Try(BigInt(math.round(math.pow(b.toDouble, 1.0 / x)))) match {
      case Success(z) if z.pow(x) == b =>
        Some(z)
      case _ =>
        None
    }

  /**
    * A lazy value representing a map of predefined integers and their corresponding square root values.
    *
    * This map contains key-value pairs where the key represents a non-negative integer and the value is its integer square root.
    * The square root values are exact for perfect squares included in the map.
    *
    * NOTE every square up to 100², where it used to skip from 144 to 256, so that √169 was not
    * recognized as 13 (#927). Computing the root instead of looking it up is #270.
    */
  lazy val squareRoots: Map[Int, Int] =
    (0 to 100).map(i => i * i -> i).toMap

  /**
    * A lazy value representing a map of predefined integers and their corresponding cube root values.
    *
    * This map contains key-value pairs where the key represents a non-negative integer and the value is its integer cube root.
    * The cube root values are exact for perfect cubes included in the map.
    *
    * NOTE every cube up to 100³, where it used to skip from 1000 to 4096 (#927).
    */
  lazy val cubeRoots: Map[Int, Int] =
    (0 to 100).map(i => i * i * i -> i).toMap

  /**
    * A lazily evaluated map that provides the base-2 logarithms of specific powers of 2.
    * The keys represent powers of 2 (e.g., 1, 2, 4, 8, etc.), and the values are their corresponding base-2 logarithms.
    */
  lazy val binaryLogs: Map[Int, Int] =
    Map(1 -> 0, 2 -> 1, 4 -> 2, 8 -> 3, 16 -> 4, 32 -> 5, 64 -> 6, 128 -> 7, 256 -> 8, 512 -> 9, 1024 -> 10, 2048 -> 11, 4096 -> 12, 8192 -> 13)

  /**
    * The largest |n| for which the square root of a negative whole number n is kept as a root,
    * where a larger one is normalized (`FuzzyNumber`'s conversion to a field).
    *
    * NOTE this said it was the largest square in `squareRoots`, which it never was: that is 100² (#927).
    */
  val maxSquare = 100

  /**
    * This method gets an Int from a Rational.
    *
    * NOTE: Needs to be public for testing
    *
    * @param x a Rational.
    * @return an Try[Int]
    */
  def toInt(x: Rational): Try[Int] =
    if (x.isWhole && x.n.isValidInt)
      Success(x.n.toInt)
    else
      Failure(RationalException(s"$x is not whole"))

  /**
    * Method to convert an `Option` into a `Try`, failing with a `RationalException`.
    *
    * NOTE: this used to live in `FP`, the core module's general functional-programming
    * utility. It is `Rational`-specific and every call site is in this file, so keeping
    * it in `FP` only gave a bottom-level utility a dependency on `Rational` (issue #632).
    *
    * @param xo      an `Option[X]`.
    * @param default the message for the `RationalException` raised when `xo` is `None`.
    * @tparam X the underlying type of both input and output.
    * @return if `xo` is `Some(x)` then `Success(x)` else `Failure(RationalException(default))`.
    */
  def toTryWithRationalException[X](xo: Option[X], default: => String): Try[X] =
    toTryWithThrowable(xo)(RationalException(default))

  /**
    * Get Rational x as a pair of Ints (if possible).
    * The result will be at full precision or an exception will be thrown.
    *
    * @param x a Rational.
    * @return an optional tuple of Ints.
    */
  def toInts(x: Rational): Option[(Int, Int)] =
    for (a <- toInt(x.n); b <- toInt(x.d)) yield (a, b)

  /**
    * Get Rational x as a pair of Longs (if possible).
    * The result will be at full precision or an exception will be thrown.
    *
    * @param x a Rational.
    * @return an optional tuple of Longs.
    */
  def toLongs(x: Rational): Option[(Long, Long)] =
    (for {
      n <- narrow(x.n.toLong, Long.MinValue, Long.MaxValue)
      d <- narrow(x.d.toLong, Long.MinValue, Long.MaxValue)
    } yield (n.toLong, d.toLong)).toOption

  // NOTE this corresponds to the renderLossless method's output but allows
  // a LaTeX renderer to recognize the situation.
  val repeatingDecimals: Regex = """^-?(\d+\.\d*)<(\d+)>$""".r

  // NOTE this corresponds the output form where the best that can be done is
  // to render the rational in rational form.
  val rationalForm: Regex = """^(-?\d+)/(\d+)$""".r

  /**
    * Regular expression pattern to match an integer in string form,
    * which can be positive or negative. The pattern ensures that the entire
    * string represents a valid integer.
    *
    * Examples of matching strings:
    * - "123"
    * - "-456"
    * - "0"
    *
    * Examples of non-matching strings:
    * - "12.3" (not an integer)
    * - "abc" (not numeric)
    * - "123abc" (contains invalid characters)
    */
  val integerForm: Regex = """^(-?\d+)$""".r

  /**
    * A regular expression that matches a single Unicode character 
    * belonging to the specified ranges:
    * - Superscript digits (⁰)
    * - Subscript digits (₉)
    * - Vulgar fractions (½ to ⅞)
    */
  val unicodeForm: Regex = """^([⁰-₉½-⅞])$""".r

  /**
    * The longest period, in digits, that `findRepeatingSequence` will construct.
    *
    * A period can be as long as `d - 1` digits (`1/999983` has one of 999982), so some bound is
    * needed. A period longer than this is reported as such; it is not a failure to find one.
    * The value is that of `BigNumber.MAXDECIMALDIGITS` (since removed), the number of digits the old, searching
    * implementation rendered before looking for a repeat, so nothing that rendered before #733
    * is refused now.
    */
  val MAX_REPEATING_DIGITS: Int = 1000

  /**
    * The decimal expansion of `n/d`, with any repeating part between `Notation.RepeatOpen` and
    * `Notation.RepeatClose`: `0.<3>` for a third, `0.08<3>` for a twelfth, `0.<0001>` for
    * `1/9999`.
    *
    * A terminating expansion, such as `0.0125` for `1/80`, has no repeating sequence, and that is
    * a `Failure`. It is not constructed here because `renderLossless`, the caller, renders it by
    * way of `BigDecimal`, which gives `6.62607015E-34` where the plain expansion would give
    * thirty-three zeros first.
    *
    * The expansion is constructed by long division, recording the remainder at each step. A
    * remainder that has occurred before marks the cycle: the digits produced since its first
    * occurrence are the period, and those before it the pre-period. There are only `d` possible
    * remainders, so the division ends for every rational, either at a zero remainder or at a
    * recurrence. No factorisation is needed and nothing is searched for.
    *
    * The pre-period of `n/d` in lowest terms is exactly `max(v₂(d), v₅(d))` digits long, where
    * `vₚ(d)` is the multiplicity of `p` in `d`, so the cycle begins there. It is used only to bound
    * the division: `MAX_REPEATING_DIGITS` digits after it, without a recurrence, prove the period
    * is longer than that.
    *
    * NOTE until #733 this method found the period by searching. It factorised the denominator,
    * derived candidate period lengths from a table of the first hundred primes' reciprocal periods,
    * rendered 1000 digits of the quotient and looked for a pattern of each candidate length. It
    * failed for `1/49` and `1/121` (prime powers were not candidates), for `1/9999` (a period of
    * four digits), for `1/257` (a `not yet implemented`) and for any numerator or denominator
    * outside `Int`. It took a third argument, the denominator's prime factors, which this
    * construction does not need.
    *
    * A zero denominator is not an error, because `Rational`'s domain includes it: `n/0` is
    * infinity and gives `∞` or `-∞`, as `renderLossless` does; `0/0` is NaN, and NaN has no
    * decimal expansion, so it is a `Failure` decided before any division begins. Until #765 all
    * three were a `Failure` reading "zero denominator".
    *
    * @param n the numerator.
    * @param d the denominator. The fraction need not be in lowest terms.
    * @return a `Success` of the expansion, or of `∞` or `-∞` if `d` is zero and `n` is not; or a
    *         `Failure` if `n/d` is NaN, if the expansion terminates, or if the period is longer than
    *         `MAX_REPEATING_DIGITS`.
    */
  def findRepeatingSequence(n: BigInt, d: BigInt): Try[String] =
    if (d.signum == 0)
      if (n.signum == 0)
        Failure(RationalException(s"Rational.findRepeatingSequence: 0/0 is NaN, so it has no decimal expansion"))
      else
        Success(if (n.signum > 0) sInfinity else sMinusInfinity)
    else {
      val g = n.gcd(d)
      val numerator = (n / g).abs
      val denominator = (d / g).abs
      val prefix = (if (n.signum * d.signum < 0) "-" else "") + (numerator / denominator)
      val limit = math.max(multiplicity(denominator, 2), multiplicity(denominator, 5)) + MAX_REPEATING_DIGITS

      // r is the remainder before the digit at index i; seen maps each earlier remainder to its index.
      @tailrec
      def divide(r: BigInt, i: Int, digits: List[Char], seen: Map[BigInt, Int]): Try[String] = {
        lazy val fraction = digits.reverse.mkString
        if (r == 0)
          Failure(RationalException(s"Rational.findRepeatingSequence: $numerator/$denominator terminates, so it has no repeating sequence"))
        else seen.get(r) match {
          case Some(j) =>
            Success(s"$prefix.${fraction.take(j)}$RepeatOpen${fraction.drop(j)}$RepeatClose")
          case None if i >= limit =>
            Failure(RationalException(s"Rational.findRepeatingSequence: the period of $numerator/$denominator is longer than $MAX_REPEATING_DIGITS digits"))
          case None =>
            val (q, s) = (r * 10) /% denominator
            divide(s, i + 1, ('0' + q.toInt).toChar :: digits, seen + (r -> i))
        }
      }

      divide(numerator % denominator, 0, Nil, Map.empty)
    }

  /**
    * The multiplicity of `p` in `x`: the greatest `k` such that `p` to the power `k` divides `x`.
    *
    * @param x a positive number.
    * @param p a prime.
    * @param k the multiplicity found so far.
    * @return the multiplicity of `p` in `x`.
    */
  @tailrec
  private def multiplicity(x: BigInt, p: Int, k: Int = 0): Int =
    if (x % p == 0) multiplicity(x / p, p, k + 1) else k

  /**
    * Converts a given Rational number to its Double representation.
    *
    * @param x the Rational number to be converted.
    * @return the Double representation of the given Rational number.
    */
  private def toDouble(x: Rational): Double =
    if (x eq negZero) -0.0
    else Try((BigDecimal(x.n) / BigDecimal(x.d)).toDouble).getOrElse(toDoubleViaString(x.n) / toDoubleViaString(x.d))

  /**
    * Calculates the square root of a given number as a `Rational` approximation
    * within a specified precision defined by epsilon.
    *
    * @param n       the number for which the square root is to be calculated
    * @param epsilon the precision for the approximation of the square root
    * @return an `Option[Rational]` containing the rational approximation of
    *         the square root if supported, or `None` if the case is not implemented
    */
  private def doSpecialSquareRoot(n: BigInt, epsilon: Double): Option[Rational] = n match {
    case `bigTwo` =>
      ContinuedFraction.root2.toRational(epsilon)
    case `bigThree` =>
      ContinuedFraction.root3.toRational(epsilon)
    case _ =>
      None // TODO implement these cases (#277)
  }

  /**
    * Narrows a given `BigInt` value to ensure it falls within a specified range.
    * If the value is outside the range, a `Failure` is returned with a `RationalException`.
    *
    * @param x   the `BigInt` value to be narrowed
    * @param min the minimum allowed value (inclusive)
    * @param max the maximum allowed value (inclusive)
    * @return a `Success` containing the value if it falls within the range,
    *         or a `Failure` with a `RationalException` in case of precision loss
    */
  def narrow(x: BigInt, min: BigInt, max: BigInt): Try[BigInt] =
    if (min <= x && x <= max)
      Success(x)
    else
      Failure(RationalException("narrow: loss of precision"))

  /**
    * Method to process the numerator and denominator to ensure that the denominator is never zero and never shares a common factor with the numerator.
    *
    * @param n the numerator
    * @param d the denominator
    * @return a Rational formed from n and d.
    */
  @scala.annotation.tailrec
  private def normalize(n: BigInt, d: BigInt): Rational = (n, d) match {
    case (Rational.bigZero, Rational.bigNegOne) =>
      new Rational(n, d) // negative zero: leave as is
    case _ if d < 0 =>
      normalize(-n, -d)
    case _ =>
      val g = n.gcd(d)
      g.signum match {
        case 0 =>
          NaN
        case _ =>
          new Rational(n / g, d / g)
      }
  }

  /**
    * Subtracts one rational number from another.
    *
    * @param x the rational number to be subtracted from
    * @param y the rational number to subtract
    * @return the result of subtracting y from x as a rational number
    */
  private def minus(x: Rational, y: Rational): Rational = plus(x, negate(y))

  /**
    * Negates the given Rational number, producing its additive inverse.
    *
    * @param x the Rational number to be negated
    * @return a new Rational number which is the negation of the input
    */
  private def negate(x: Rational): Rational = Rational(-x.n, x.d)

  /**
    * Adds two Rational numbers and returns the result.
    *
    * @param x the first rational number
    * @param y the second rational number
    * @return the sum of the two rational numbers as a Rational
    */
  private def plus(x: Rational, y: Rational): Rational = (x, y) match {
    case (Rational.negZero, z) =>
      z
    case (z, Rational.negZero) =>
      z
    case _ =>
      Rational((x.n * y.d) + (y.n * x.d), x.d * y.d)
  }

  /**
    * Multiplies two Rational numbers and returns the resulting Rational number.
    *
    * @param x the first Rational number
    * @param y the second Rational number
    * @return the product of the two Rational numbers, or Rational.zero if either operand is Rational.negZero
    */
  private def times(x: Rational, y: Rational): Rational = (x, y) match {
    case (Rational.negZero, _) =>
      zero
    case (_, Rational.negZero) =>
      zero
    case _ =>
      Rational(x.n * y.n, x.d * y.d)
  }

  /**
    * Converts a given BigInt value to a Double by first converting it to a string representation.
    *
    * @param x the BigInt value to be converted to a Double
    */
  private def toDoubleViaString(x: BigInt) = x.toString().toDouble

  /**
    * Converts a Rational number to a Float.
    *
    * @param x the Rational number to be converted
    * @return the Float representation of the given Rational number
    */
  private def toFloat(x: Rational): Float = toDouble(x).toFloat

  /**
    * Converts a given BigInt to an Option[Int], if it falls within the valid range of Int.
    *
    * @param x the input BigInt to be converted
    * @return Some(Int) if the input is within the range of Int, otherwise None
    */
  private def toInt(x: BigInt): Option[Int] =
    Option.when(x.isValidInt)(x.toInt)

  /**
    * Compares two Rational numbers and returns an integer indicating their relative order.
    *
    * @param x the first Rational number to compare
    * @param y the second Rational number to compare
    * @return a negative integer, zero, or a positive integer as the first Rational
    *         is less than, equal to, or greater than the second Rational
    */
  private def compare(x: Rational, y: Rational): Int =
    minus(x, y).signum

  /**
    * Trait defined to support the methods of Ordering[Rational].
    */
  trait RationalIsOrdering extends Ordering[Rational] {
    def compare(x: Rational, y: Rational): Int =
      x.compare(y)
  }

  /**
    * Divides one Rational number by another.
    *
    * @param x the numerator rational number
    * @param y the denominator rational number
    * @return the result of dividing x by y as a Rational number
    */
  private def div(x: Rational, y: Rational): Rational = x / y

  /**
    * Trait defined to support the methods of Numeric[Rational].
    */
  trait RationalIsNumeric extends RationalIsOrdering with Numeric[Rational] {
    /**
      * Adds two Rational numbers together.
      *
      * @param x the first Rational number
      * @param y the second Rational number
      * @return the sum of the two Rational numbers
      */
    def plus(x: Rational, y: Rational): Rational = x + y

    /**
      * Subtracts two Rational numbers.
      *
      * @param x the first Rational number
      * @param y the second Rational number to be subtracted from the first
      * @return the result of subtracting y from x as a Rational number
      */
    def minus(x: Rational, y: Rational): Rational = x - y

    /**
      * Multiplies two Rational numbers and returns the resulting Rational.
      *
      * @param x the first Rational number
      * @param y the second Rational number
      * @return the product of the two Rational numbers
      */
    def times(x: Rational, y: Rational): Rational = x * y

    /**
      * Negates the given Rational number by inverting the sign of its numerator.
      *
      * @param x the Rational number to be negated
      * @return a new Rational number that is the negation of the input
      */
    def negate(x: Rational): Rational =
      Rational(-x.n, x.d)

    /**
      * Creates a Rational instance from an integer.
      *
      * @param x the integer value to be converted to a Rational
      * @return the corresponding Rational representation of the given integer
      */
    def fromInt(x: Int): Rational =
      Rational(x)

    /**
      * Parses the provided string to an optional Rational value.
      *
      * @param str the string representation of the rational number to be parsed
      * @return an Option containing the parsed Rational if successful, or None if parsing fails
      */
    def parseString(str: String): Option[Rational] =
      Rational.parse(str).toOption

    /**
      * Converts a `Rational` number to an `Int` by truncating towards zero.
      *
      * @param x the `Rational` number to be converted to an `Int`
      * @return the integer representation of the `Rational` value
      */
    def toInt(x: Rational): Int = x.toInt

    /**
      * Converts a Rational number to its Long representation.
      *
      * @param x the Rational number to convert
      * @return the Long value corresponding to the given Rational
      */
    def toLong(x: Rational): Long = x.toLong

    /**
      * Converts a given Rational number to its equivalent Float representation.
      *
      * @param x the Rational number to be converted.
      * @return the Float representation of the given Rational number.
      */
    def toFloat(x: Rational): Float = x.toFloat

    /**
      * Converts a Rational number to a Double.
      *
      * @param x the Rational number to be converted to a Double
      * @return the Double representation of the given Rational number
      */
    def toDouble(x: Rational): Double = x.toDouble
  }

  /**
    * Trait defined to support the methods of Fractional[Rational].
    */
  trait RationalIsFractional extends RationalIsNumeric with Fractional[Rational] {
    /**
      * Divides one Rational number by another.
      *
      * @param x the numerator Rational number
      * @param y the denominator Rational number
      * @return the resulting Rational number after division
      */
    def div(x: Rational, y: Rational): Rational = Rational.div(x, y)
  }

  // NOTE the tolerance is absolute, so it suits a value near one: between 0.1 and 10 the value is
  // approximated as it is; outside, it is first scaled by a power of two, which is exact, into [1, 2) (#927).
  private def approximatePositive(x: Double)(implicit epsilon: Tolerance) =
    if (x > 0.1 && x < 10)
      approximateSmall(x)
    else {
      val e: Int = getExponent(x)
      val scale = pow(2, -e)
      approximateSmall(x * scale) * two.power(e)
    }

  private def approximateSmall(x: Double)(implicit epsilon: Tolerance) =
    if (x < 1)
      approximate(x)(using epsilon)
    else {
      val y = floor(x).toInt
      approximate(x - y)(using epsilon) + y
    }
}

/**
  * Provides functionality to determine if a given `Rational` represents the inverse of an integer.
  * This object serves as an extractor for such instances of `Rational`.
  */
object Inverse {
  /**
    * Extractor method for identifying whether the given `Rational` object represents an inverse
    * of an integer, and if so, extracting that integer.
    *
    * @param x The `Rational` instance to be deconstructed and analyzed.
    * @return An `Option` containing the integer if the `Rational` instance represents an inverse of an
    *         integer and the denominator is a valid integer; otherwise, `None`.
    */
  def unapply(x: Rational): Option[Int] = x match {
    case Rational(Rational.bigOne, d) if d.isValidInt =>
      Some(d.toInt)
    case _ =>
      None
  }
}

/**
  * An object providing an extractor method for converting a Rational number into
  * a pair of integers representing its numerator and denominator.
  *
  * The `IntRational` object simplifies working with Rational numbers when you
  * need to decompose them into integers for further processing or pattern matching.
  */
object IntRational {
  /**
    * Extracts the numerator and denominator of a Rational number as a pair of integers.
    *
    * @param x the Rational number to be decomposed
    * @return an Option containing a tuple of two integers (numerator, denominator)
    *         if the decomposition is successful; None otherwise
    */
  def unapply(x: Rational): Option[(Int, Int)] = toInts(x)
}

/**
  * Exception class for Rationals.
  *
  * @param s the cause as a String.
  */
case class RationalException(s: String) extends Exception(s)

/**
  * The `VulgarFraction` object provides a mapping of common fractional values
  * to their corresponding Unicode vulgar fraction characters. It also includes
  * functionality to extract a Unicode representation of a vulgar fraction
  * from a given `Rational` number.
  *
  * This object uses a predefined `Map` of numerator and denominator pairs
  * to their Unicode character equivalents.
  *
  * The primary use case for this object is working with `Rational` numbers
  * and converting them to their Unicode vulgar fraction representation when applicable.
  *
  * Functionality:
  * - Provides the mapping of common fractions to Unicode vulgar fraction characters.
  * - Extracts a Unicode vulgar fraction character from a `Rational` number when possible.
  */
object VulgarFraction {
  // NOTE the table is Notation.vulgarFractions, with the other symbols the library writes (#766).
  val mapping: Map[(Int, Int), String] = vulgarFractions

  val reverseMapping: Map[String, (Int, Int)] = mapping.map(_.swap)

  def apply(w: String): Option[Rational] =
    reverseMapping.get(w) map Rational.apply

  def unapply(x: Rational): Option[String] =
    toInts(x) flatMap { case (n, d) => mapping.get((n, d)) }
}

/**
  * Value class to define Tolerance.
  *
  * @param x        the tolerance (epsilon) value.
  * @param maxDenom used in the approximation of an irrational number --
  *                 whereby the denominator is limited to approximately this value.
  */
case class Tolerance(x: Double, maxDenom: BigInt)

/**
  * Companion object to Tolerance.
  */
object Tolerance {
  /**
    * Standard tolerance for turning a Double into a Rational: within 1E-14, with a denominator of
    * at most 10^9: the settings `number.rational.tolerance` and `number.rational.max-denominator` (#927;
    * this said 10^-15, which it has not been).
    */
  implicit val standardTolerance: Tolerance = {
    val config = com.typesafe.config.ConfigFactory.load()
    Tolerance(config.getDouble("number.rational.tolerance"), BigInt(config.getLong("number.rational.max-denominator")))
  }
}
