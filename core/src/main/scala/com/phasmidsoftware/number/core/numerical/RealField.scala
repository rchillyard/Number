/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{Euler, Radian, Rational, Representation, Value}
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.misc.FP.recover
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.{NumberIsFractional, NumberIsOrdering}
import com.phasmidsoftware.number.core.numerical.RealField.fromField

import scala.language.implicitConversions
import scala.util.Try

/**
  * Sub-class of Field: as opposed to Complex.
  *
  * TODO remove (direct) Number references and replace with RealField. (#371)
  *
  * @param x a Number which represents the value of this RealField.
  */
case class RealField(x: FuzzyNumber) extends Field {
  /**
    * @return false.
    */
  lazy val isAlgebraic: Boolean = false

  /**
    * @return false.
    */
  lazy val isComplex: Boolean = false

  /**
    * Method to determine if this NumberLike object is exact.
    * For instance, Number.pi is exact, although if you converted it into a PureNumber, it would no longer be exact.
    *
    * @return true if this NumberLike object is exact in the context of No representation, else false.
    */
  lazy val isExact: Boolean = x.isExact

  /**
    * Method to determine what `Representation`, if there is such, this `NumberLike` object is based on.
    *
    * @return an optional `Representation`.
    */
  lazy val maybeRep: Option[Representation] = x.maybeRep

  /**
    * Method to determine if this RealField has infinite magnitude.
    *
    * @return true if the magnitude of this Field is infinite.
    */
  lazy val isInfinite: Boolean = x.isInfinite

  /**
    * Determines if the current instance is approximately equal to zero with at least the specified confidence level.
    *
    * @param confidence the confidence level, typically between 0 and 1. Ignored if the instance is definitively zero.
    * @return true if the instance is considered approximately zero with the given confidence, false otherwise.
    */
  def isProbablyZero(confidence: Double): Boolean =
    x.isProbablyZero(confidence)

  /**
    * Method to determine if this RealField has zero magnitude.
    * Zero is the additive identity.
    *
    * @return true if the magnitude of this Field is zero.
    */
  lazy val isZero: Boolean = isProbablyZero()

  /**
    * Method to determine if this Complex is real-valued.
    *
    * @return true if this is not imaginary.
    */
  lazy val isReal: Boolean = !isImaginary

  /**
    * Method to determine if this Field is imaginary-valued (i.e. the point lies on the imaginary axis).
    *
    * @return true if this is a root of a negative number.
    */
  lazy val isImaginary: Boolean = x.isImaginary

  /**
    * Method to determine if this Field is equivalent to another Field (x).
    *
    * @param f the other field.
    * @return true if they are the same, otherwise false.
    */
  def isSame(f: Numerical, confidence: Double): Boolean = f match {
    case RealField(n@FuzzyNumber(_, _, None)) => n.isSame(x, confidence)
    case RealField(y) => (x `doSubtract` y).isProbablyZero(confidence)
    case c: Complex => c.isSame(this, confidence)
    case n: FuzzyNumber => isSame(RealField(n), confidence)
    case _ => throw CoreException(s"RealField.isSame: cannot compare RealField with $f")
  }

  /**
    * Method to determine if this RealField has unity magnitude.
    * Unity is the multiplicative identity.
    *
    * @return true if the magnitude of this Field is one.
    */
  lazy val isUnity: Boolean = x.isUnity

  /**
    * Add y to this RealField and return the result.
    * See Number.plus for more detail.
    *
    * @param y the addend.
    * @return the sum.
    */
  def add(y: Field): Field = {
    def isComplexEuler(n: FuzzyNumber): Boolean =
      n.rep == Euler && (n.fuzz.isDefined || Value.maybeInt(n.nominalValue).isEmpty)

    y match {
      case field if this.isInfinite && field.isInfinite && signum != field.signum =>
        Constants.NaN
      // NOTE until #956 this was +∞ whatever the sign of the infinite addend, so -∞ + 5 was +∞.
      case _ if this.isInfinite =>
        if (signum < 0) Constants.negInfinity else Constants.infinity
      case field if field.isInfinite =>
        if (field.signum < 0) Constants.negInfinity else Constants.infinity
      case multivariate: Multivariate =>
        multivariate.add(this)
      // NOTE a sum involving an Euler number e∧iθ is complex unless θ is an exact whole number, so it is
      // added as a ComplexPolar of modulus 1 (#883). A real one is left to the Number sum, which gives ±1.
      case RealField(r) if isComplexEuler(x) || isComplexEuler(r) =>
        def asField(n: FuzzyNumber): Field =
          if (n.rep == Euler) ComplexPolar(FuzzyNumber.one, n.make(Radian)) else RealField(n)

        asField(x) match {
          case c: Complex => c.add(asField(r))
          case f => asField(r).add(f)
        }
      case RealField(r) =>
        RealField(x.doAdd(r))
      case _ =>
        throw CoreException(s"RealField.add: Impossible $this + $y")
    }
  }

  /**
    * Multiply this RealField by y and return the result.
    *
    * * @param y the multiplicand.
    * * @return the product.
    */
  def multiply(y: Field): Field =
    x.multiply(y)

  /**
    * Divide this RealField by y and return the result.
    *
    * @param y the divisor.
    * @return the quotient.
    */
  def divide(y: Field): Field =
    multiply(y.invert)

  /**
    * Change the sign of this RealField.
    */
  def unary_- : Field =
    fromField(-x)

  /**
    * Raise this RealField to the power p where p is a Number.
    *
    * If the Number of this RealField is exact and if the exponent p is rational, then we convert x to a ComplexPolar first
    * and raise that to power p.
    *
    * @param p a Number.
    * @return this RealField raised to power p.
    */
  def power(p: FuzzyNumber): Field = p match {
    case y@FuzzyNumber(Value(_), _, None) =>
      x.power(RealField(y))
    case FuzzyNumber(Value(_, _: Rational), _, None) =>
      asComplex.power(p)
    case n =>
      asComplex.power(n)
  }

  /**
    * Raise this RealField to the power p.
    *
    * If the Number of this RealField is exact and if the exponent p is rational, then we convert x to a ComplexPolar first
    * and raise that to power p.
    *
    * @param p a Field.
    * @return this RealField raised to power p.
    */
  def power(p: Field): Field = p match {
    case RealField(m) if m.isRational =>
      asComplex `power` m
    case RealField(m) =>
      x.power(RealField(m))
    case c: Complex =>
      asComplex `power` c
  }

  /**
    * Squares this Field instance by multiplying it with itself.
    *
    * @return the result of squaring this Field.
    */
  lazy val square: Field = RealField(x.square)

  /**
    * Computes the square root of this RealField number.
    * This is equivalent to raising the number to the power of 1/2.
    *
    * @return the square root as a Field.
    */
  lazy val sqrt: Field = power(RealField(Rational.half))

  /**
    * Yields the inverse of this RealField.
    * This Number is first normalized so that its representation is PureNumber, since we cannot directly invert Numbers with other
    * representations.
    */
  lazy val invert: Field =
    fromField(x.invert)

  /**
    * Method to determine the sine of this RealField.
    * The result will be a RealField with PureNumber representation.
    *
    * @return the sine of this.
    */
  lazy val sin: Field =
    RealField(x.sin)

  /**
    * Method to determine the cosine of this RealField.
    * The result will be a RealField with PureNumber representation.
    *
    * @return the cosine.
    */
  lazy val cos: Field =
    RealField(x.cos)

  /**
    * Method to determine the tangent of this RealField.
    * The result will be a RealField with PureNumber representation.
    *
    * @return the tangent
    */
  lazy val tan: Field =
    RealField(x.tan)

  lazy val sinh: Field = RealField(x.sinh)
  lazy val cosh: Field = RealField(x.cosh)
  lazy val tanh: Field = RealField(x.tanh)
  
  /**
    * Calculate the angle whose opposite length is y and whose adjacent length is this.
    *
    * @param y the opposite length
    * @return the angle defined by x = this, y = y
    */
  def atan(y: RealField): Field =
    RealField(x.atan(y.x))

  /**
    * Method to determine the natural log of this RealField.
    * The result will be a RealField with PureNumber representation.
    *
    * @return the natural log of this.
    */
  lazy val ln: Field =
    x.ln

  /**
    * Method to raise e to the power of this RealField.
    * The result will be a RealField with NatLog representation.
    *
    * @return the e to the power of this.
    */
  lazy val exp: Field =
    RealField(x.exp)

  /**
    * Method to determine the sense of this RealField: negative, zero, or positive.
    *
    * @return an Int which is negative, zero, or positive according to the magnitude of this.
    */
  lazy val signum: Int =
    x.signum

  /**
    * Returns the absolute value of this RealField.
    *
    * @return a RealField representing the absolute value of this.
    */
  lazy val abs: RealField =
    RealField(x.abs)

  /**
    * Method to "normalize" a field.
    *
    * @return a RealField which is in canonical form.
    */
  lazy val normalize: Field =
    x match {
      case FuzzyNumber.i =>
        ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.one)
      case _ =>
        fromField(this)
    }

  /**
    * Method to return the x of this RealField.
    *
    * @return Some(x).
    */
  lazy val asNumber: Option[FuzzyNumber] = Some(x)

  /**
    * Method to return this RealField as an Option[RealField]..
    *
    * @return Some(this).
    */
  lazy val asReal: Option[RealField] = Some(this)

  /**
    * Method to return this RealField as a Complex.
    * If this is a RealField number x, return ComplexPolar(x) otherwise, return this.
    *
    * @return a Complex.
    */
  lazy val asComplex: Complex = ComplexPolar(x)

  /**
    * Method to render this Field in a presentable manner.
    *
    * @return a String
    */
  lazy val render: String = x.render

  /**
    * Show this RealField in a human-friendly manner, delegating to the underlying Number.
    *
    * @return a String
    */
  override lazy val show: String = x.show

  override lazy val toString: String = x.toString

  /**
    * Converts the true value of this RealField to a Double.
    * If the conversion is unsuccessful, it throws a CoreException.
    *
    * @return the Double representation of this RealField, wrapped in Option.
    */
  lazy val maybeDouble: Option[Double] =
    x.toPureNumber.toNominalDouble

  /**
    * Converts the true value of this RealField to a Double: `Double.NaN` for NaN, as IEEE 754 says,
    * where this used to throw a "logic error" (#945).
    * If the conversion is otherwise unsuccessful, it throws a CoreException.
    *
    * @return the Double representation of this RealField.
    */
  lazy val toDouble: Double =
    if (maybeDouble.isEmpty && x.nominalValue == FuzzyNumber.NaN.nominalValue) Double.NaN
    else recover(maybeDouble)(CoreException(s"RealField.toDouble: cannot convert $x"))

  // NOTE equals and hashCode were overridden here with what the case class generates anyway:
  // equality of x, and a hash of x. They were removed (#372); no parent defines either, so the
  // generated pair is the one in force.
}

/**
  * The `RealField` object provides a representation and associated operations for real numbers.
  * It offers methods to create `RealField` instances from various types (String, Int, Double, Rational),
  * and provides several utilities, implicit conversions, and typeclass instances for operations and comparisons.
  */
object RealField {
  /**
    * Constructs a new RealField from the given string representation of a number.
    *
    * @param w the string to be parsed and converted into a RealField.
    * @return a new RealField instance representing the parsed number.
    */
  def apply(w: String): RealField =
    RealField(FuzzyNumber(w))

  /**
    * Constructs a `RealField` object from an integer value.
    *
    * @param x the integer value to be converted to a `RealField`.
    * @return a `RealField` instance representing the supplied integer.
    */
  def apply(x: Int): RealField =
    RealField(FuzzyNumber(x))

  /**
    * Converts a double value into a RealField object.
    *
    * @param d the double value to be converted
    * @return a RealField object representing the provided double value
    */
  def apply(d: Double): RealField =
    RealField(FuzzyNumber(d))

  /**
    * Converts a given Rational number into a RealField number.
    *
    * @param r the Rational number to be converted.
    * @return the corresponding RealField number representation of the input Rational.
    */
  def apply(r: Rational): RealField =
    RealField(FuzzyNumber(r))

  /**
    * Converts a `NumberLike` instance into a `RealField`.
    *
    * The conversion operation determines the specific subtype of `NumberLike` and handles it accordingly.
    * If the input is a `Number`, it delegates the processing to `apply(Number)`.
    * Throws a `CoreException` if the input `NumberLike` cannot be converted into a `RealField`.
    *
    * NOTE: there was a `case r: Rational` here until 1.12.0, delegating to `apply(Rational)`.
    * It went with `Rational extends NumberLike` (#653): a `Rational` can no longer arrive here,
    * and callers holding one should use the `apply(Rational)` overload above, which they would
    * have resolved to anyway.
    *
    * @param n the `NumberLike` instance to be converted to a `RealField`.
    * @return a `RealField` representing the converted `NumberLike` input.
    * @note Throws CoreException if the input cannot be converted into a `RealField`.
    */
  def apply(n: NumberLike): RealField = n match {
    case x: RealField =>
      x
    case x: FuzzyNumber =>
      apply(x)
    case _ =>
      throw CoreException(s"RealField.apply: cannot convert $n to a RealField")
  }

  /**
    * Computes the arctangent of two `Field` values and returns the result as a `RealField`.
    *
    * NOTE that Expression defines a more precise version of atan.
    *
    * This operation calculates the arctangent of the ratio `x / y`, using their numeric representations.
    * If either `x` or `y` cannot be converted into a numeric representation, the result is `NaN`.
    *
    * @param x the first `Field` input, representing the numerator in the arctangent calculation.
    * @param y the second `Field` input, representing the denominator in the arctangent calculation.
    * @return a `RealField` value representing the arctangent of the arguments, or `NaN` if the inputs are not valid numbers.
    */
  def atan(x: Field, y: Field): RealField =
    (for (a <- x.asNumber; b <- y.asNumber) yield RealField(a `atan` b)).getOrElse(RealField(FuzzyNumber.NaN))

  def log(x: Field, y: Field): RealField =
    (for (a <- x.asNumber; b <- y.asNumber) yield RealField(a `log` b)).getOrElse(RealField(FuzzyNumber.NaN))

  //  val atanFunction: (Field, Field) => RealField = atan

  /**
    * Creates a RealField instance from a given Field if it can be represented as a real number.
    *
    * If the input Field is already a RealField, it is returned as-is. If the input is a BaseComplex
    * instance and is identified as real (i.e., has no imaginary component), the corresponding
    * RealField value is extracted. If the input cannot be represented as a RealField, an exception is thrown.
    *
    * @param x the input Field to be converted to a RealField.
    * @return a RealField instance representing the input Field.
    * @note Throws CoreException if the input Field is not real or cannot be converted to a RealField.
    */
  def fromField(x: Field): RealField = x match {
    case r: RealField =>
      r
    case c: BaseComplex if c.isReal =>
      c.asNumber match {
        case Some(value) =>
          RealField(value)
        case None =>
          throw CoreException(s"RealField.fromField: x cannot be represented as a RealField: $x")
      }
    case _ =>
      throw CoreException(s"RealField.fromField: x is not real: $x")
  }

  /**
    * Method to parse a String and yield a Try[Number].
    *
    * NOTE: this method indirectly invokes apply(Rational, Representation, Option of Fuzz[Double] )
    *
    * @param w the String to be parsed.
    * @return a Number.
    */
  def parse(w: String): Try[RealField] =
    FuzzyNumber.parse(w) map (RealField(_))

  /**
    * Implicit class to operate on Numbers introduced as integers.
    *
    * CONSIDER generalizing this to inputs of Values (or Rationals, Doubles). (#238)
    *
    * @param x an Int to be treated as a RealField.
    */
  implicit class RealFieldOps(x: Int) {

    /**
      * Add this x (a RealField) and yield a RealField.
      *
      * @param y the addend, a RealField.
      * @return a RealField whose value is x + y.
      */
    def +(y: RealField): RealField =
      fromField(RealField(x) `add` y)

    /**
      * Multiply x by y (a RealField) and yield a RealField.
      *
      * @param y the multiplicand, a RealField.
      * @return a RealField whose value is x * y.
      */
    def *(y: RealField): RealField =
      fromField(RealField(x) `multiply` y)

    /**
      * Divide x by y (a RealField) and yield a RealField.
      *
      * @param y the divisor, a RealField.
      * @return a RealField whose value is x / y.
      */
    def /(y: RealField): RealField =
      *(fromField(y.invert))

    /**
      * Divide x by y (an Int) and yield a RealField.
      * NOTE: the colon is necessary in order to coerce the left hand operand to be a RealField.
      *
      * @param y the divisor, an Int.
      * @return a RealField whose value is x / y.
      */
    def :/(y: Int): RealField =
      /(RealField(y))
  }

  /**
    * Following are the definitions required by Ordering[RealField]
    */
  trait RealFieldIsOrdering extends Ordering[RealField] {
    /**
      * When we do a compare on NatLog numbers, they are in the same order as PureNumber numbers (i.e. monotonically increasing).
      * It's not necessary to convert exact numbers to fuzzy numbers for this purpose, we simply
      * pretend that the NatLog numbers are PureNumber numbers.
      *
      * @param x the first RealField.
      * @param y the second RealField.
      * @return an Int representing the order.
      */
    def compare(x: RealField, y: RealField): Int =
      NumberIsOrdering.compare(x.x, y.x)
  }

  implicit object RealFieldIsOrdering extends RealFieldIsOrdering

  /**
    * Following are the definitions required by Numeric[RealField]
    */
  trait RealFieldIsNumeric extends Numeric[RealField] with RealFieldIsOrdering {
    /**
      * Adds two RealField numbers and returns the result.
      *
      * @param x The first RealField number to be added.
      * @param y The second RealField number to be added.
      * @return The result of adding x and y as a RealField number.
      */
    def plus(x: RealField, y: RealField): RealField =
      fromField(x `add` y)

    /**
      * Subtracts the second real number from the first real number.
      *
      * @param x the first operand of type RealField
      * @param y the second operand of type RealField to be subtracted from the first operand
      * @return the result of subtracting the second operand from the first operand, of type RealField
      */
    def minus(x: RealField, y: RealField): RealField =
      plus(x, negate(y))

    /**
      * Multiplies two RealField numbers and returns the result as a RealField.
      *
      * @param x the first RealField number
      * @param y the second RealField number
      * @return the product of x and y as a RealField
      */
    def times(x: RealField, y: RealField): RealField =
      fromField(x `multiply` y)

    /**
      * Computes the negation of the given RealField number.
      *
      * @param x the RealField number to be negated
      * @return a new RealField number representing the negation of the input value
      */
    def negate(x: RealField): RealField =
      fromField(-x)

    /**
      * Converts an integer value to a `RealField` instance.
      *
      * @param x the integer value to be converted.
      * @return the `RealField` instance corresponding to the given integer value.
      */
    def fromInt(x: Int): RealField =
      RealField(x)

    /**
      * Parses a given string and attempts to convert it into an `Option[RealField]`.
      *
      * @param str the input string that needs to be parsed
      * @return an `Option[RealField]` representing the parsed value if successful, or `None` if the parsing fails
      */
    def parseString(str: String): Option[RealField] =
      FuzzyNumber.parse(str).map(RealField(_)).toOption

    /**
      * Converts a RealField number to an Int by first converting it to a Long,
      * then narrowing it to an Int.
      *
      * @param x the RealField number to be converted
      * @return the integer representation of the RealField number
      */
    def toInt(x: RealField): Int =
      toLong(x).toInt

    /**
      * Converts a `RealField` value to its corresponding `Long` representation.
      *
      * @param x the `RealField` value to be converted
      * @return the `Long` representation of the given `RealField` value
      */
    def toLong(x: RealField): Long =
      NumberIsFractional.toLong(x.x)

    /**
      * Converts a RealField number into a Double representation.
      *
      * @param x the RealField number to be converted
      * @return the Double representation of the given RealField number
      */
    def toDouble(x: RealField): Double =
      x.toDouble

    /**
      * Converts a RealField number to a Float representation.
      *
      * @param x the RealField number to be converted.
      * @return the Float representation of the given RealField number.
      */
    def toFloat(x: RealField): Float =
      toDouble(x).toFloat
  }

  /**
    * Following are the definitions required by Fractional[RealField]
    */
  trait RealFieldIsFractional extends Fractional[RealField] with RealFieldIsNumeric {
    /**
      * Divides one `RealField` number by another.
      *
      * @param x the numerator as a `RealField` number
      * @param y the denominator as a `RealField` number, should not be zero
      * @return the result of dividing `x` by `y` as a `RealField` number
      */
    def div(x: RealField, y: RealField): RealField =
      times(x, fromField(y.invert))
  }

  implicit object RealFieldIsFractional extends RealFieldIsFractional with RealFieldIsNumeric with RealFieldIsOrdering

  /**
    * Represents a constant RealField number corresponding to "Not a Number" (NaN).
    *
    * This object is a specialized instance of `RealField`, serving as a marker
    * for undefined or unrepresentable numerical values within the RealField number context.
    *
    * Inherits all behavior and operations defined by the `RealField` class, but
    * specific methods and operations involving NaN may yield NaN or
    * other behavior consistent with the IEEE 754 standard for floating-point arithmetic.
    */
  object NaN extends RealField(FuzzyNumber.NaN)
}