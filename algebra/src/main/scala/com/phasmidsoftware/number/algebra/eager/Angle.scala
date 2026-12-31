/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import algebra.ring.AdditiveCommutativeGroup
import cats.implicits.catsSyntaxEq
import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager.Angle.{angleIsCommutativeGroup, r180}
import com.phasmidsoftware.number.algebra.util.AlgebraException
import com.phasmidsoftware.number.core.inner.{BoundaryBehavior, Modulo, Radian, Rational, Representation, Value}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Fuzziness}
import com.phasmidsoftware.number.core.inner.Notation.{sDegree, sHalf, sPi}

import scala.annotation.unused
import scala.reflect.ClassTag
import scala.util.{Failure, Success, Try}

/**
  * A case class representing an angle in radians. This class implements the `Additive` and `Radians` traits,
  * allowing operations such as addition, subtraction, and various type conversions.
  * Angle represents the "circle group," which is a compact Abelian (commutative) group under angle addition,
  * where the addition wraps around the circle.
  * It is compact in that it is bounded by -𝛑 and 𝛑 (-180° and 180°).
  * It is also commutative in that the order of addition is irrelevant.
  * The circle group is a subset of the real numbers.
  *
  * NOTE since 1.12.0 an `Angle` holds a REPRESENTATIVE of a point on the circle, not the point
  * itself (#670). Arithmetic keeps whole turns -- `𝛑 + 𝛑` is `Angle(2)`, not `Angle(0)` -- and
  * the circle appears only where something asks for it, by calling `normalize`, which reduces
  * to (-𝛑, 𝛑]. An angle on its way to a number of some other sort keeps its turns, so that
  * `r × (𝛑 + 𝛑)` is 2𝛑r and not zero. Modulating at the point of addition could not get that
  * right, because the difference lies in what happens next.
  *
  * What each operation sees:
  *   - the REPRESENTATIVE: `==` and `hashCode` (structural: this class overrides neither),
  *     arithmetic (`+`, `*`, `scale`), `render` and `show` (since #1061), and `compare(Functional)`.
  *   - the POINT, normalizing first: `eqv`, `Eq[Angle]` and `===`, `compareExact` and the `signum`
  *     it defines, trigonometry (`SineCos.applyExact` normalizes its argument), and `ComplexPolar`
  *     (in core), which modulates its angle when it is constructed.
  *
  * So these disagree, deliberately:
  *   - `Angle(2) != Angle(0)`, and they render differently, as `2𝛑` and `0𝛑`, but `Angle(2) === Angle(0)`.
  *     Likewise `𝛑` and `-𝛑`, and `½𝛑` and `2.5𝛑`. Until #1061 `render` normalized too, so it agreed
  *     with `eqv` and not with `==`: `pi * 2` rendered as `0𝛑`. Now it agrees with `==`, which is
  *     what someone who wrote `2 * pi` expects to see. Text compared from `render` is not a test of
  *     equality on the circle; use `eqv`.
  *   - `compareExact` and `compare(Functional)` disagree for 2𝛑 against 0 (see `compareExact`).
  *
  * `==` must not be widened to match `eqv`: the expression layer relies on telling `𝛑` from `-𝛑`
  * in order to cancel a sum, and if `==` called them equal then `𝛑 + (-𝛑)` would be gathered into
  * `𝛑 × 2` -- turning a genuine zero into a whole turn, which is a wrong answer rather than a
  * different representative. Measured, not supposed. Ask for `normalize` when the circle is what
  * you mean. A name is the exception to rendering the representative: an angle with a name (the
  * constants, and what `normalize` returns for 𝛑 and ±½𝛑) renders as its name, and the name always
  * matches its own number.
  * The `degrees` attribute of an `Angle` is only of interest in the following situations:
  *   - when the `Angle` is parsed from a `String`, the `degrees` attribute is set according to whether the degree symbol is present.
  *   - when the `Angle` is converted to a `String`, the `degrees` attribute is used to determine whether to use degrees or radians.
  *
  * Angle does not support ordering or (general) comparison.
  *
  * @param number  the value of the angle in radians
  * @param degrees whether the angle is in radians or degrees.
  *                In the latter case, the `number` attribute is unchanged (1 is still half of a full circle).
  */
case class Angle private[algebra](number: Number, degrees: Boolean = false)(val maybeName: Option[String] = None) extends Radians with Circle with Scalable[Angle] with CanAdd[Angle] with MaybeFuzzy {

  /**
    * Normalizes an angle instance to its equivalent value within the standard range of radians.
    *
    * This method processes the `number` value of the current `Angle` and adjusts it
    * to lie within the expected range, typically between 0 and 2π or -π to π, depending
    * on the implementation of the `Radian.modulate` logic.
    * Various specific cases are covered based on the type of the input:
    *   - Rational numbers are converted using their rational representation.
    *   - Reals are adjusted using their double value, with fuzz consideration awaiting implementation.
    *   - Whole numbers are directly handled using their integer representation.
    *
    * The result keeps `degrees`, so an angle entered in degrees renders in degrees once normalized (#529).
    *
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the input type is not recognized.
    * @return a new instance of `Angle` representing the normalized value
    */
  // NOTE until 1.12.0 this matched four special values BEFORE modulating, and two of those
  // hand-written cases disagreed with the modulation they were short-cutting (#668).
  // `WholeNumber(-1)` returned `Angle.negPi` unchanged, where `Radian.modulate` converts -𝛑 to
  // +𝛑 -- that rule is written down in `Modulo.normalize`, whose own comment reads "For angles:
  // convert -π to π", and `Radian` asks for it with `inclusive = false` and circular boundary
  // behaviour. So -𝛑 and +𝛑 were two distinct normal forms for one point, and which one you got
  // depended on the route: `Angle(-3).normalize` gave `Angle(1)` while `Angle(-1).normalize`
  // gave `Angle(-1)`. That made addition non-associative, caught by `AngleLawSpec` in about half
  // of its runs. `RationalNumber(Rational.two)` had the same shape, returning an un-normalized
  // 2𝛑, though it is unreachable: `RationalNumber.normalize` turns an integral rational into a
  // `WholeNumber` before this match sees it.
  //
  // Modulation is now the single authority and the named instances are re-attached afterwards,
  // which is presentation rather than arithmetic. A special case that bypasses the rule it is
  // meant to be a fast path for can only ever disagree with it.
  //
  // NOTE this is about `Angle.normalize` only. WHEN to call it is decided at the point of use
  // (#670): an angle on the way to a number of some other sort must keep its turns, or
  // `r * (𝛑 + 𝛑)` would come out as zero instead of 2𝛑r. Since #1061 rendering does not call it
  // either, so an angle-valued result shows the turns it holds: see the class NOTE.
  lazy val normalize: Angle = number.normalize match {
    // NOTE the modulation is done on the Rational in algebra (#521). Until 1.16.0 it went through core's
    // Radian.modulate, wrapping the Rational in a Value, which reached the same Modulo.normalize.
    // NOTE until 1.16.0 every case built its result in radians, so 450° normalized to ½𝛑 (#529).
    // The named instances are in radians, so only a radian result is re-attached to one.
    case WholeNumber(x) =>
      Angle.named(new Angle(RationalNumber(Angle.modulate(Rational(x))).normalize, degrees)())
    case RationalNumber(r, _) =>
      Angle.named(new Angle(RationalNumber(Angle.modulate(r)).normalize, degrees)())
    case Real(value, fuzz) =>
      // NOTE the fuzz must be carried across explicitly. Going through Angle(Value) would reach
      // Angle's Double case, which builds Real(x) and so replaces the stated fuzz with whatever
      // Fuzziness.fuzzForDouble makes of the modulated value (#530).
      // NOTE modulate the Rational, not its Double. A Real's value is a Rational since #689, and
      // subtracting a whole number of turns from one is exact, so there is no reason to go
      // through a Double and lose the digits.
      // NOTE modulation subtracts a whole number of turns, which leaves the absolute
      // uncertainty alone. So an unchanged value keeps its fuzz as it stands, while a changed
      // one needs a relative fuzz re-expressed as absolute against the value it was relative
      // to, or it would come to mean a different quantity.
      val r = Angle.modulate(value)
      val carried = if (r == value) fuzz else fuzz.flatMap(_.normalize(value.toDouble, relative = false))
      new Angle(new Real(r, carried)(), degrees)()
    case _ =>
      throw AlgebraException(s"normalize: unexpected type $number")
  }

  /**
    * Compares the current `Functional` instance with another `Functional` instance.
    *
    * The comparison is based on the numeric value contained within each `Functional` object
    * and the sign of the derivative function at the numeric value.
    *
    * TODO check this as it won't work with all other Functional types. (#531)
    *
    * @param that the `Functional` instance to compare with the current instance
    * @return an `Int` where:
    *         - A negative value indicates that the current instance is less than `that`
    *         - Zero indicates that both instances are equal
    *         - A positive value indicates that the current instance is greater than `that`
    */
  def compare(that: Functional): Int =
    number.compare(that.number) * derivativeFunction(number.toDouble).sign.toInt

  /**
    * Compares the current `Angle` instance with another `Number` to determine their exact order.
    *
    * If the provided `Number` is an `Angle`, this method compares their normalized radian values.
    * If the provided `Number` is not an `Angle`, the comparison cannot be performed, and `None` is returned.
    *
    * NOTE both sides are normalized first, into (-𝛑, 𝛑], so equality means the same direction:
    * 0 and 2𝛑 compare equal, as do -𝛑 and 𝛑 (#532). A circle has no order compatible with its
    * arithmetic, so the ordering this gives is the order within that principal range: 3𝛑/2 is
    * -𝛑/2 and comes below 𝛑, and its `signum`, which is defined by this method, is -1.
    * `compare(Functional)` still goes by the representative (#670), so for 2𝛑 against 0 the two
    * methods now disagree.
    *
    * @param that the `Number` instance to compare with the current `Angle` instance
    * @return an `Option[Int]`, where `Some(-1)` indicates that the current `Angle` is less than the provided `Angle`,
    *         `Some(0)` indicates that both angles are equal, `Some(1)` indicates that the current `Angle` is greater,
    *         and `None` is returned if the comparison cannot be made
    */
  def compareExact(that: Structure): Option[Int] = that match
    case a: Angle => Some(normalize.number.compare(a.normalize.number))
    case _ => None

  /**
    * Determines whether this object represents unity.
    *
    * @return true if the object represents unity, false otherwise
    */
  lazy val isUnity: Boolean = false

  /**
    * Converts this Angle to a representation of the specified type `T`, if possible.
    *
    * This method attempts to convert the number to a type `T` that has implicit evidence
    * of `Ordering`. If the conversion is successful, it returns an `Option` containing the
    * resulting typed value. If the conversion is not valid or not possible for the given
    * type `T`, it returns `None`.
    *
    * @return an `Option` containing the converted value of type `T` if successful, or `None` if the conversion is not possible.
    */
  def convert[T <: Structure : ClassTag](t: T): Option[T] = t match
    case x if x.getClass == this.getClass => Some(this.asInstanceOf[T])
    case _: Real => Some(toReal).asInstanceOf[Option[T]]
    case _ => None

  /**
    * Determines if the current number is equal to zero.
    *
    * @return true if the number is zero, false otherwise
    */
  lazy val isZero: Boolean = number.isZero

  /**
    * Represents the zero value of the `Angle` class.
    *
    * This is a predefined constant that corresponds to an `Angle` of zero radians.
    * It is used as the additive identity in operations involving angles.
    */
  val zero: Angle = Angle.zero

  /**
    * Determines the sign of the scalar value represented by this instance.
    * Returns an integer indicating whether the value is positive, negative, or zero.
    *
    * @return 1 if the value is positive, -1 if the value is negative, and 0 if the value is zero
    */
  lazy val signum: Int = compareExact(Angle.zero).get

  /**
    * Method to determine if this Structure object is exact.
    * For instance, `Number.pi` is exact, although if you converted it into a PureNumber, it would no longer be exact.
    *
    * @return true if this Structure object is exact in the context of No representation, else false.
    */
  lazy val isExact: Boolean = number.isExact

  /**
    * Retrieves an optional fuzziness value associated with this instance.
    *
    * The fuzziness value, if present, provides information about the level of uncertainty
    * or imprecision, modeled as a `Fuzziness[Double]`.
    *
    * @return an `Option` containing the `Fuzziness[Double]` value if defined, or `None` if no fuzziness is specified.
    */
  lazy val fuzz: Option[Fuzziness[Double]] = number.fuzz match
    case Some(fuzz: AbsoluteFuzz[Double]) => fuzz.relative(asDouble)
    case x => x

  /**
    * Converts the current instance to a Double representation.
    * NOTE it cannot be eliminated, since R declares it, but it is the nominal value (#533).
    *
    * @return the Double value corresponding to the current instance
    */
  lazy val asDouble: Double = nominalValue

  /**
    * Represents the derivative function associated with this `Functional` instance.
    * That's to say `d(f(number))` by `d(number)` where `f` is this `Functional`.
    * For a Structure, the derivative should be positive, however, it is possible
    * that it is not positive for certain types of `Functional`.
    *
    * The `derivativeFunction` provides a mathematical operation that computes the derivative
    * with respect to a given input value. It is typically used to evaluate rates of change
    * or sensitivity in the context of numerical transformations.
    *
    * @return A function that accepts a `Double` value and returns the computed derivative as a `Double`.
    */
  val derivativeFunction: Double => Double = _ => scaleFactor

  /**
    * Determines if the `number` value can be interpreted as an instance of `Q`.
    * If `number` matches the type `Q`, it returns an `Option` containing the value of `Q`.
    * Otherwise, it returns `None`.
    *
    * @return an `Option[Q]` where `Some(Q)` is returned if `number` is of type `Q`,
    *         otherwise `None`.
    */
  lazy val maybeQ: Option[Q] = number match
    case q: Q => Some(q)
    case _ => None

  /**
    * Renders this `Angle` instance as a string representation of radians in terms of π.
    *
    * The method formats the radius equivalent to π, omitting the numeric coefficient if it is 1, and writing -1 as -.
    *
    * NOTE the representative is rendered, not the point: `𝛑 + 𝛑` and `2 * pi` render as 2𝛑, not 0𝛑, and
    * `pi * 7/2` as 3.5𝛑, not -½𝛑 (#1061). Its coefficient renders as a pure number would, and in degrees
    * the representative is rendered too: `Angle(2)` in degrees is 360°. Until #1061 the angle was normalized
    * first, so two angles that `==` tells apart could render alike; now rendering agrees with `==`, and two
    * angles that `eqv` calls equal can render differently. Where the angle is used as a point (trig,
    * `eqv`, `ComplexPolar`), it is still normalized there. An angle with a name renders as its name. See
    * the class NOTE for what each operation sees.
    *
    * @return a string representation of the `Angle` in terms of π
    */
  lazy val render: String = maybeName getOrElse {
    val value = number
    if (degrees)
      s"${(value * r180).render}$sDegree"
    else
      Angle.withPi(value.render)
  }

  // NOTE the representative, as for render (#1061), and in units of 𝛑 whether the angle is exact or fuzzy,
  // as render is: until #683 a fuzzy angle showed in decimal radians, 0.785±4%, where render gave 0.25(1)𝛑.
  // The coefficient shows as a pure number would, so a fuzzy one shows as its own show does: 0.25±4%𝛑.
  override lazy val show: String = maybeName getOrElse {
    val value = number
    if degrees
    then
      (value * r180).show + sDegree
    else
      Angle.withPi(value.show)
  }

  /**
    * Scales the current instance by the given factor.
    *
    * This method applies a scaling operation on the instance using the provided
    * rational factor and returns the resulting scaled instance.
    *
    * @param factor the rational number representing the scale factor
    * @return the scaled instance of type `T`
    */
  def *(factor: Rational): Angle = number match
    case r: RationalNumber  => Angle(r * factor)
    case r: Real            => Angle(r * factor)
    case w: WholeNumber     => Angle(w * factor)

  /**
    * Compares two instances of `Eager` for equality.
    *
    * This method is intended to check if the provided instances, `x` and `y`,
    * are equivalent. Currently, this functionality is not implemented
    * and will return a failure with an appropriate exception message.
    *
    * @param that the first `Eager` instance to compare
    * @return a `Try[Boolean]` where:
    *         - `Success(true)` indicates the objects are equivalent
    *         - `Success(false)` indicates the objects are not equivalent
    *         - `Failure` indicates this functionality is not implemented
    */
  override def eqv(that: Eager): Try[Boolean] = (this, that) match {
    case (Angle.zero, x: Number) if x.isZero =>
      Success(true) // ASIDE special case for zero angle
    case (a1: Angle, a2: Angle) =>
      Success(a1.normalize.number === a2.normalize.number)
    case _ =>
      super.eqv(that)
  }

  /**
    * Computes the additive inverse of the current `Angle` instance.
    *
    * This method negates the current angle, returning a new `Angle` instance
    * with the opposite value, relative to `Angle.zero`.
    *
    * @return a new `Angle` instance representing the additive inverse of the current angle.
    */
  lazy val unary_- : Angle = angleIsCommutativeGroup.negate(this)

  /**
    * Adds the specified `Angle` to the current `Angle` instance.
    *
    * This method combines the current angle with the provided angle
    * by adding their respective number, returning a new `Angle` instance
    * representing the sum.
    *
    * CONSIDER Extract this method to an Additive trait (not to be confused with CanAdd). (#534)
    *
    * NOTE the result is NOT modulated (#670). It was until 1.12.0, and so was
    * `angleIsCommutativeGroup.plus` underneath it, so this modulated twice.
    *
    * @param a the `Angle` to be added to the current `Angle`
    * @return a new `Angle` representing the sum of the current `Angle` and the specified `Angle`
    */
  def +(a: Angle): Angle = angleIsCommutativeGroup.plus(this, a)

  /**
    * Adds the given Angle to this Angle and returns the result wrapped in a Try.
    *
    * @param other The Angle to be added to this Angle.
    * @return A Try containing the resulting Angle if the operation is successful, or an exception if an error occurs.
    */
  def add(other: Angle): Try[Angle] = Try(this + other)

  /**
    * Multiplies the current `Angle` instance by a given `Number`.
    *
    * This operation is currently not supported and will always return a failure.
    *
    * @param n the `Number` to multiply with the current `Angle`
    * @return a `Try[Angle]` containing a failure with an `AlgebraException` indicating
    *         that the multiply operation is not supported
    */
  def multiply(@unused n: Number): Try[Angle] = Failure(AlgebraException("Angle.multiply: not supported"))

  /**
    * Subtracts the specified `Angle` from the current `Angle` instance.
    *
    * This method is not implemented and always returns a failure with a corresponding exception message.
    *
    * @param other the `Angle` to be subtracted from the current instance
    * @return a `Try[Angle]` containing a failure with an exception indicating that the operation is not supported
    */
  def subtract(@unused other: Angle): Try[Angle] = Failure(AlgebraException("Angle.subtract: not supported"))

  /**
    * Divides the current `Angle` by the specified `Angle`.
    *
    * This operation is not supported for `Angle` instances and will always
    * result in a failure containing an `AlgebraException`.
    *
    * @param other the `Angle` by which the current `Angle` is to be divided
    * @return a `Try[Number]` containing a failure with an `AlgebraException`
    *         indicating that the division operation is not supported
    */
  def divide(@unused other: Angle): Try[Number] = Failure(AlgebraException("Angle.divide: not supported"))

  /**
    * Attempts to divide the current `Angle` by the specified `Number`.
    *
    * This operation is not supported and will always return a failure.
    *
    * @param n the `Number` by which the current `Angle` is to be divided
    * @return a `Try[Angle]`, which will always be a `Failure` containing an `AlgebraException`
    */
  def divide(@unused n: Number): Try[Angle] = Failure(AlgebraException("Angle.divide: not supported"))

  /**
    * Provides an approximation of this number, if applicable.
    *
    * This method attempts to compute an approximate representation of the number
    * in the form of a `Real`, which encapsulates uncertainty or imprecision
    * in its value. If no meaningful approximation is possible for the number, it
    * returns `None`.
    *
    * @return an `Option[Real]` containing the approximate representation
    *         of this `Number`, or `None` if no approximation is available.
    */
  lazy val approximation: Option[Real] = convert(Real.zero)

  override def toString: String = s"Angle(${number.show})"
}

/**
  * The `Angle` companion object contains utility methods, predefined constants, and
  * typeclass instances for working with angles. Angles are represented using
  * rational numbers and comply with the algebraic structure of a commutative group.
  */
object Angle {

  /**
    * A multiple of 𝛑 reduced to (-1, 1], by whole turns: 3 is 1 and -1 is 1 (#521).
    *
    * NOTE an undefined or infinite multiple has no point on the circle, and is given back as it is, as core's
    * `Radian.modulate` did with the undefined `Value` it became (#539).
    *
    * @param r the multiple of 𝛑.
    * @return the multiple in (-1, 1] at the same point of the circle.
    */
  private[eager] def modulate(r: Rational): Rational =
    if r.isNaN || r.isInfinite then r
    else Modulo.normalize(r, Rational.negOne, Rational.one, inclusive = false, BoundaryBehavior.angle[Rational])

  /**
    * A rendered coefficient followed by 𝛑: 1 is left out, and -1 is written as - (#1061).
    */
  private def withPi(coefficient: String): String = coefficient match {
    case "1" => sPi
    case "-1" => s"-$sPi"
    case c => s"$c$sPi"
  }

  /**
    * Converts a `Value` into an `Angle` instance based on its structure.
    *
    * @param value the input `Value` which may represent different numeric types;
    *              `Right(x)` is treated as a whole number,
    *              `Left(Right(x))` is treated as a rational number,
    *              `Left(Left(Some(x)))` is treated as a real number,
    *              and `Left(Left(None))` represents an invalid or undefined angle.
    *
    * @return an `Angle` instance corresponding to the structure of the input `Value`;
    *         returns `Angle.nan` if the input represents an undefined value.
    */
  def apply(value: Value): Angle =
    valueToNumber(value).fold(Angle.nan)(new Angle(_)())

  /**
    * The `Number` that a `Value` holds, normalized, or `None` for an undefined value.
    *
    * @param value a `Value`.
    * @return a `WholeNumber`, a normalized `RationalNumber`, a `Real`, or `None`.
    */
  private def valueToNumber(value: Value): Option[Number] = value match
    case Right(x)             => Some(WholeNumber(x))
    case Left(Right(x))       => Some(RationalNumber(x).normalize)
    case Left(Left(Some(x)))  => Some(Real(x))
    case Left(Left(None))     => None

  /**
    * Converts the given integer value to an `Angle` instance.
    *
    * @param x the input integer value to be converted into an angle
    * @return an `Angle` instance corresponding to the given integer value
    */
  def apply(x: Int): Angle = apply(Value.fromInt(x))

  /**
    * Converts the given long value to an `Angle` instance.
    *
    * @param x the input long value to be converted into an angle
    * @return an `Angle` instance corresponding to the given long value
    */
  def apply(x: Long): Angle = apply(Rational(x))

  /**
    * Converts the given rational value into an `Angle`.
    *
    * @param rational the `Rational` value representing the input to be converted into an `Angle`
    * @return an `Angle` instance corresponding to the given `Rational` value
    */
  def apply(rational: Rational): Angle = apply(Value.fromRational(rational))

  /**
    * Converts the given rational number to an `Angle` instance by performing modulation and necessary computations.
    * CONSIDER whether we really need this method. (#536)
    * The `Angle` class already has a `normalize` method that performs modulation and other necessary computations.
    *
    * @param r the input `RationalNumber` representing the rational value to be converted into an angle
    * @return an `Angle` instance corresponding to the given rational value
    */
  def apply(r: Number): Angle = new Angle(r.normalize)(None)

  /**
    * Converts the given numeric value to an `Angle` instance represented in degrees.
    *
    * @param x the numeric input value to be converted into an angle in degrees
    * @return an `Angle` instance corresponding to the given numeric value in degrees
    */
  def degrees(x: Number): Angle =
    // NOTE multiplying by a RationalNumber uses Number.*, which returns a Number; *(Rational) is
    // declared on Scalar and returns a Scalar, which is why this used to need a cast (#537).
    Angle(x * RationalNumber(r180.invert), true)()

  /**
    * Converts a `Value` into an `Angle` represented as degrees.
    *
    * NOTE this delegates to `degrees(Number)` (#538), so the two cannot disagree.
    *
    * @param x the input `Value` to be converted to an angle in degrees; the type of value can represent
    *          various numeric structures such as whole numbers, rational numbers, or real numbers.
    *
    * @return an `Angle` instance representing the given `Value` in degrees.
    */
  def degrees(x: Value): Angle =
    valueToNumber(x).fold(Angle.nan.copy(degrees = true)(None))(degrees)

  /**
    * Converts the given integer to an `Angle` instance represented in degrees.
    *
    * @param x the integer value to be converted into an angle in degrees
    * @return an `Angle` instance corresponding to the given integer value in degrees
    */
  def degrees(x: Int): Angle = degrees(Value.fromInt(x))

  /**
    * Creates an `Angle` instance based on the input `Structure` value.
    *
    * Converts the input `Structure` into an `Angle`, handling various types of numerical structures.
    * If the input is already an `Angle`, or if the type is unsupported, an exception is thrown.
    *
    * @param s the input `Structure` to be converted into an `Angle`; can represent a whole number,
    *          rational number, or real number. Passing an existing `Angle` or unsupported type
    *          results in an exception.
    *
    * @return an `Angle` instance corresponding to the input `Structure` value
    * @note Throws [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the input is already an `Angle` or is of an unsupported type
    */
  def create(s: Structure): Angle = s match
    case number: WholeNumber      => Angle(number)
    case radians: RationalNumber  => Angle(radians)
    case Real(x, f)               => Angle(new Real(x, f)())
    case Angle(r, _)              => throw AlgebraException(s"Angle.create: $r is already an Angle")
    case _                        => throw AlgebraException(s"Angle.create: not supported for $s")

  /**
    * Provides an implicit conversion instance for transforming an `Angle` type into another `Angle` type.
    *
    * This given instance conforms to the `Convertible` typeclass, offering a no-op conversion logic
    * where the input `Angle` instance is returned as is without any transformation.
    *
    * @group Typeclass Instances
    * @see Convertible
    */
  given Convertible[Angle, Angle] with
    /**
      * Converts one `Angle` instance to another. This method performs an identity operation
      * where the provided source `Angle` object is returned without modification.
      *
      * @param witness a template `Angle` instance, provided to align with the conversion structure, but not used in the method logic
      * @param u       the input `Angle` instance that needs to be "converted"
      * @return the same `Angle` instance as the input parameter `u`
      */
    def convert(witness: Angle, u: Angle): Angle = u

  /**
    * Provides a `Convertible` instance to allow transformations from `Real` to `Angle`.
    *
    * This implementation leverages the `convert` function to create a new `Angle` instance
    * using a `Real` value. The conversion relies on the `asDouble` method of the `Real` type
    * to extract its numeric representation before constructing the `Angle`.
    *
    */
  given Convertible[Angle, Real] with
    /**
      * Converts a `Real` value into an `Angle` instance.
      *
      * @param witness a value of type `Angle` provided as a reference or template, though not
      *                actively utilized in the conversion process
      * @param u       the `Real` value to be converted into an `Angle`
      * @return a new `Angle` instance created from the numeric representation of the provided `Real` value
      */
    def convert(witness: Angle, u: Real): Angle = Angle(Rational.convertDouble(u.asDouble))

  /**
    * Provides a `DyadicOperator` instance for the type `Angle`.
    *
    * This implementation defines a binary operation (`op`) that operates on two angles 
    * and applies a user-defined function `f` to the inputs. The resulting computation 
    * is encapsulated in a `Try` to handle potential failures.
    *
    * @return A `DyadicOperator[Angle]` instance that allows performing binary operations 
    *         on `Angle` values using a function `f`.
    */
  given DyadicOperator[Angle] = new DyadicOperator[Angle] {
    def op[B <: Angle, Z](f: (Angle, B) => Try[Z])(x: Angle, y: B): Try[Z] = f(x, y)
  }

  /**
    * Provides an instance of equality comparison (`Eq`) for the `Angle` type.
    *
    * Compares two `Angle` instances for equivalence based on their internal
    * equality logic. The method delegates to the `eqv` method of one `Angle`
    * instance and processes the result. If the equivalence check returns
    * `None`, the method defaults to `false`.
    *
    * @return an `Eq[Angle]` instance that defines equality behavior for `Angle`
    */
  given Eq[Angle] = Eq.instance {
    (x, y) => x.eqv(y).getOrElse(false)
  }

  /**
    * Provides an instance of `FuzzyEq[Angle]` that defines fuzzy equality for angles.
    *
    * Fuzzy equality is determined by checking if two angles are exactly equal (`===`) 
    * or approximately equal based on a given probability `p`.
    *
    * @return an instance of `FuzzyEq[Angle]` that implements fuzzy equality logic 
    *         for comparing `Angle` values.
    */
  given FuzzyEq[Angle] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || x.fuzzyEqv(p)(y).getOrElse(false)
  }

  val r180 = Rational(180)

  /**
    * Re-attaches a named instance to an already-modulated `Angle`.
    *
    * This is presentation and not arithmetic: `named` must never change the value, only the name
    * it renders under. It is applied AFTER modulation, so that the names cannot disagree with the
    * normal form the way the special cases it replaced did (#668) -- see the NOTE on
    * `Angle.normalize`.
    *
    * @param a an `Angle` whose number has already been through `Radian.modulate`
    * @return the equivalent named instance where one exists, otherwise `a` unchanged
    */
  private def named(a: Angle): Angle = if a.degrees then a else a.number match
    case WholeNumber(x) if x == BigInt(1)                       => pi
    case RationalNumber(r, false) if r == Rational.half         => piBy2
    case RationalNumber(r, false) if r == Rational.half.negate  => negPiBy2
    case _                                                      => a

  /**
    * Represents the additive identity for angles.
    *
    * This value denotes an angle of zero radians, serving as the identity element in
    * the group structure of angles. It is constructed using the `Angle` companion object
    * initialized with the additive identity of `RationalNumber`.
    */
  val zero: Angle = Angle(WholeNumber.zero)

  /**
    * Represents an angle equivalent to mathematical π radians.
    *
    * The value `pi` is an instance of the `Angle` class initialized with the
    * `RationalNumber.one`, which corresponds to the rational representation of π
    * in the specific context of the `Angle` implementation.
    */
  val pi: Angle = new Angle(WholeNumber.one)(Some(sPi))

  /**
    * Alias for the `pi` value, representing an angle equivalent to mathematical π radians.
    *
    * This value is a symbolic representation of π radians, reused from the `Angle.pi` value.
    * It is denoted by the Greek mathematical symbol 𝛑 and can be used interchangeably with `pi`.
    */
  val 𝛑: Angle = pi

  /**
    * Represents an angle equivalent to π/2 radians.
    *
    * The value `piBy2` is a constant instance of the `Angle` class initialized using
    * a `RationalNumber` constructed with a value of 1/2. This corresponds
    * to π/2 radians in mathematical terms.
    */
  val piBy2: Angle = new Angle(RationalNumber(Rational.half))(Some(s"$sHalf$sPi"))
  val piBy3: Angle = Angle(RationalNumber(Rational.third))
  val piBy4: Angle = Angle(RationalNumber(Rational(1, 4)))
  val piBy2Times3: Angle = Angle(RationalNumber(Rational(3, 2)))
  val twoPi: Angle = new Angle(RationalNumber(Rational.two))(Some(s"2$sPi"))
  // NOTE this is a legitimate value to construct, but it is not a normal form: `negPi.normalize`
  // is `pi`, by the rule in `Modulo.normalize`. Likewise `twoPi.normalize` is `zero`. See the
  // NOTE on `normalize` above.
  val negPi: Angle = new Angle(WholeNumber.minusOne)(Some(s"-$sPi"))
  val negPiBy2: Angle = new Angle(RationalNumber(Rational.half).negate)(Some(s"-$sHalf$sPi"))
  // NOTE NoScalar, removed in 1.15.0 (#910), could not stand in for this (#539): it was not an Angle,
  // so apply(Value) could not return it, and it threw from signum and compareExact where this answers.
  private val nan: Angle = Angle(RationalNumber(Rational.NaN))

  // NOTE `showAngle` was here until #755. `Show[Angle]` now comes from `Renderable`'s companion,
  // which declares the rule once for this module; `Angle` is a `Renderable`, so it is served.

  /**
    * Provides an implicit implementation of a commutative group for the `Angle` type, supporting
    * group operations such as identity, combination, and inversion.
    *
    * This allows `Angle` objects to adhere to the algebraic structure of a commutative group, where
    * the `combine` operation is associative and commutative, an identity element exists, and
    * each element has an additive inverse.
    */
  implicit object angleIsCommutativeGroup extends AdditiveCommutativeGroup[Angle] {
    /**
      * Provides the identity element for the `Angle` group, representing an angle of zero radians.
      *
      * @return an `Angle` instance with zero radians, acting as the identity element in the group structure.
      */
    def zero: Angle = Angle.zero

    /**
      * Adds two `Angle` instances together and returns the resulting `Angle` after normalization.
      *
      * NOTE until 1.12.0 this matched both angles' numbers as `CanAdd[Number, Number] @unchecked`
      * and combined them with `Can.plus` (#512). That was not commutative, and so broke the law
      * this very instance claims: `Can.plus` converted its *argument* to the *receiver's* type,
      * which can only narrow, and `Angle.pi` holds a `WholeNumber` while `Angle.piBy2` holds a
      * `RationalNumber`. A half cannot become whole, so `pi + piBy2` threw while `piBy2 + pi`
      * returned the right answer. `Angle.number` is a `Number` already, so the casts were never
      * needed: `Number.+` dispatches on both operands and widens rather than narrowing.
      *
      * NOTE the sum is NOT modulated (#670). Arithmetic on angles is exact; the circle appears
      * only where the angle is used as a point: `eqv`/`Eq`, `compareExact`, trig and `ComplexPolar`.
      * Not in `equals`/`hashCode`, which are structural, nor, since #1061, in `render`/`show`
      * (see the class NOTE). Modulating here would turn
      * `𝛑 + 𝛑` into zero, which is right when the result is an angle and wrong when the angle
      * is on its way to a number: `r × (𝛑 + 𝛑)` must be 2𝛑r. Deferring to the point of use is
      * what lets both be true, because the point of use is where the difference actually lies.
      *
      * @param x the first `Angle` instance to be added
      * @param y the second `Angle` instance to be added
      * @return a new `Angle` instance representing the sum of the two input angles
      */
    def plus(x: Angle, y: Angle): Angle = Angle.create(x.number + y.number)

    /**
      * Computes the additive inverse of the given `Angle`.
      *
      * This method negates the input angle, returning an `Angle` instance
      * that represents its additive inverse, relative to `Angle.zero`.
      *
      * @param a the `Angle` instance to be inverted
      * @return a new `Angle` instance representing the additive inverse of the input
      */
    def negate(a: Angle): Angle = a.number match
      case WholeNumber(x)       => Angle(-x)
      case RationalNumber(r, _) => Angle(RationalNumber(r.negate))
      case Real(x, f)           => Angle(new Real(x.negate, f)())
  }
}

/**
  * The `Radians` trait represents a scalar quantity expressed in radians, a unit of angular measure.
  * It extends the `Scalar` trait, inheriting its properties and behaviors for numerical operations
  * and comparison, while specifically associating the scalar with a conversion factor defined by Pi.
  */
trait Radians extends Scalar with Functional {

  /**
    * Retrieves an optional representation associated with the specified context.
    * The representation may represent a transformation or scaling associated with a computation
    * in a particular evaluation context.
    *
    * @param context the evaluation context within which the representation is to be determined.
    * @return an `Option` containing the representation if it exists; `None` otherwise.
    */
  def maybeRep(context: Context): Option[Representation] =
    Option.when(context.repQualifies(Radian))(Radian)

  /**
    * Represents the scalar value for converting radians to a pure number, using Pi as the scaling factor.
    */
  // NOTE this Double costs no exactness. Exact 𝛑 is the structure Angle(WholeNumber.one), and
  // Angle.isExact reads the nominal value without ever consulting scaleFactor. This is used only
  // by asDouble and the two Double => Double functions below, and converting a Radian value to a
  // PureNumber is approximate by nature, so an exact scaleFactor would have nowhere to go (#615).
  val scaleFactor: Double = math.Pi

  /**
    * This yields the scale function for this Functional.
    *
    * @return a function to transform the nominal value into the actual value as it would appear in a PureNumber context.
    */
  val scaleFunction: Double => Double = _ * scaleFactor
}

/**
  * The `Radians` object provides utilities and type class instances for the `Radians` type.
  * It defines operators and equality mechanisms to enable operations and comparisons for
  * instances of `Radians` and its related subtypes.
  */
object Radians {

  import org.slf4j.{Logger, LoggerFactory}

  import scala.util.Try

  val logger: Logger = LoggerFactory.getLogger(getClass)

  /**
    * Provides a `DyadicOperator` instance for the `Radians` type, enabling binary operations
    * on operands of type `Radians` or its subtypes.
    *
    * This instance delegates the operation logic to the `DyadicOperator` of the `Angle` type
    * if both operands are of type `Angle`. Otherwise, it applies the provided operation function directly
    * to the operands.
    *
    * @return A `DyadicOperator[Radians]` that supports performing operations on `Radians` instances
    *         and optionally delegates to the `Angle` operator when applicable.
    */
  given DyadicOperator[Radians] = new DyadicOperator[Radians] {
    def op[B <: Radians, Z](f: (Radians, B) => Try[Z])(x: Radians, y: B): Try[Z] = (x, y) match {
      case (a: Angle, b: Angle) => summon[DyadicOperator[Angle]].op(f)(a, b)
      case (a, b)               => f(a, b)
    }
  }

  /**
    * Provides an instance of the `Eq` type class for `Radians`, enabling equality comparison
    * between two instances of `Radians`. The comparison is implemented using a dyadic operation,
    * which delegates to the `DyadicOperator` for `Radians`. The equality check may involve evaluating
    * the operands in an eager context and comparing their values.
    *
    * @return An instance of the `Eq` type class for `Radians`, where equality is determined
    *         based on the dyadic operation and the result of the comparison.
    */
  given Eq[Radians] = Eq.instance {
    (x, y) =>
      summon[DyadicOperator[Radians]].op((x: Eager, y: Eager) => x.eqv(y))(x, y).getOrElse(false)
  }

  /**
    * Provides a given `FuzzyEq` instance for the `Radians` type.
    *
    * This instance defines fuzzy equality for `Radians` by checking strict equality first,
    * and if that fails, by using the `fuzzyEqv` method with the given threshold `p`.
    * The logic ensures reliable approximate comparisons for `Radians` values.
    *
    * @return A `FuzzyEq[Radians]` instance enabling approximate equality checks for `Radians`.
    */
  given FuzzyEq[Radians] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || x.fuzzyEqv(p)(y).getOrElse(false)
  }
}
