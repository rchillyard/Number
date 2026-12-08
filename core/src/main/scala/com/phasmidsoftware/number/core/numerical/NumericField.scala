/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{Rational, Representation, Value}
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.misc.FP.recover
import com.phasmidsoftware.number.core.numerical.Number.{NumberIsFractional, NumberIsOrdering}
import com.phasmidsoftware.number.core.numerical.NumericField.createFromRealField

import scala.language.implicitConversions
import scala.util.Try

/**
  * Sub-class of Field: as opposed to Complex.
  *
  * TODO remove (direct) Number references and replace with NumericField. (#371)
  *
  * @param x a Number which represents the value of this NumericField.
  */
case class NumericField(x: Number) extends Field {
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
    * Method to determine if this NumericField has infinite magnitude.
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
    * Method to determine if this NumericField has zero magnitude.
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
    case NumericField(n: ExactNumber) => n.isSame(x, confidence)
    case NumericField(y) => (x `doSubtract` y).isProbablyZero(confidence)
    case c: Complex => c.isSame(this, confidence)
    case n: Number => isSame(NumericField(n), confidence)
    case _ => throw CoreException(s"NumericField.isSame: cannot compare NumericField with $f")
  }

  /**
    * Method to determine if this NumericField has unity magnitude.
    * Unity is the multiplicative identity.
    *
    * @return true if the magnitude of this Field is one.
    */
  lazy val isUnity: Boolean = x.isUnity

  /**
    * Add y to this NumericField and return the result.
    * See Number.plus for more detail.
    *
    * @param y the addend.
    * @return the sum.
    */
  def add(y: Field): Field = y match {
    case field if this.isInfinite && field.isInfinite && signum != field.signum =>
      Constants.NaN
    case field if this.isInfinite || field.isInfinite =>
      Constants.infinity
    case multivariate: Multivariate =>
      multivariate.add(this)
    case NumericField(r) =>
      NumericField(x.doAdd(r))
    case _ =>
      throw CoreException(s"NumericField.add: Impossible $this + $y")
  }

  /**
    * Multiply this NumericField by y and return the result.
    *
    * * @param y the multiplicand.
    * * @return the product.
    */
  def multiply(y: Field): Field =
    x.multiply(y)

  /**
    * Divide this NumericField by y and return the result.
    *
    * @param y the divisor.
    * @return the quotient.
    */
  def divide(y: Field): Field =
    multiply(y.invert)

  /**
    * Change the sign of this NumericField.
    */
  def unary_- : Field =
    createFromRealField(-x)

  /**
    * Raise this NumericField to the power p where p is a Number.
    *
    * If the Number of this NumericField is exact and if the exponent p is rational, then we convert x to a ComplexPolar first
    * and raise that to power p.
    *
    * @param p a Number.
    * @return this NumericField raised to power p.
    */
  def power(p: Number): Field = p match {
    case y@ExactNumber(Value(_), _) =>
      x.power(NumericField(y))
    case ExactNumber(Value(_, _: Rational), _) =>
      asComplex.power(p)
    case n =>
      asComplex.power(n)
  }

  /**
    * Raise this NumericField to the power p.
    *
    * If the Number of this NumericField is exact and if the exponent p is rational, then we convert x to a ComplexPolar first
    * and raise that to power p.
    *
    * @param p a Field.
    * @return this NumericField raised to power p.
    */
  def power(p: Field): Field = p match {
    case NumericField(m) if m.isRational =>
      asComplex `power` m
    case NumericField(m) =>
      x.power(NumericField(m))
    case c: Complex =>
      asComplex `power` c
  }

  /**
    * Squares this Field instance by multiplying it with itself.
    *
    * @return the result of squaring this Field.
    */
  lazy val square: Field = NumericField(x.square)

  /**
    * Computes the square root of this NumericField number.
    * This is equivalent to raising the number to the power of 1/2.
    *
    * @return the square root as a Field.
    */
  lazy val sqrt: Field = power(NumericField(Rational.half))

  /**
    * Yields the inverse of this NumericField.
    * This Number is first normalized so that its representation is PureNumber, since we cannot directly invert Numbers with other
    * representations.
    */
  lazy val invert: Field =
    createFromRealField(x.invert)

  /**
    * Method to determine the sine of this NumericField.
    * The result will be a NumericField with PureNumber representation.
    *
    * @return the sine of this.
    */
  lazy val sin: Field =
    NumericField(x.sin)

  /**
    * Method to determine the cosine of this NumericField.
    * The result will be a NumericField with PureNumber representation.
    *
    * @return the cosine.
    */
  lazy val cos: Field =
    NumericField(x.cos)

  /**
    * Method to determine the tangent of this NumericField.
    * The result will be a NumericField with PureNumber representation.
    *
    * @return the tangent
    */
  lazy val tan: Field =
    NumericField(x.tan)

  lazy val sinh: Field = NumericField(x.sinh)
  lazy val cosh: Field = NumericField(x.cosh)
  lazy val tanh: Field = NumericField(x.tanh)
  
  /**
    * Calculate the angle whose opposite length is y and whose adjacent length is this.
    *
    * @param y the opposite length
    * @return the angle defined by x = this, y = y
    */
  def atan(y: NumericField): Field =
    NumericField(x.atan(y.x))

  /**
    * Method to determine the natural log of this NumericField.
    * The result will be a NumericField with PureNumber representation.
    *
    * @return the natural log of this.
    */
  lazy val ln: Field =
    x.ln

  /**
    * Method to raise e to the power of this NumericField.
    * The result will be a NumericField with NatLog representation.
    *
    * @return the e to the power of this.
    */
  lazy val exp: Field =
    NumericField(x.exp)

  /**
    * Method to determine the sense of this NumericField: negative, zero, or positive.
    *
    * @return an Int which is negative, zero, or positive according to the magnitude of this.
    */
  lazy val signum: Int =
    x.signum

  /**
    * Returns the absolute value of this NumericField.
    *
    * @return a NumericField representing the absolute value of this.
    */
  lazy val abs: NumericField =
    NumericField(x.abs)

  /**
    * Method to "normalize" a field.
    *
    * @return a NumericField which is in canonical form.
    */
  lazy val normalize: Field =
    x match {
      case Number.i =>
        ComplexCartesian(Number.zero, Number.one)
      case _ =>
        createFromRealField(this)
    }

  /**
    * Method to return the x of this NumericField.
    *
    * @return Some(x).
    */
  lazy val asNumber: Option[Number] = Some(x)

  /**
    * Method to return this NumericField as an Option[NumericField]..
    *
    * @return Some(this).
    */
  lazy val asReal: Option[NumericField] = Some(this)

  /**
    * Method to return this NumericField as a Complex.
    * If this is a NumericField number x, return ComplexPolar(x) otherwise, return this.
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
    * Show this NumericField in a human-friendly manner, delegating to the underlying Number.
    *
    * @return a String
    */
  override lazy val show: String = x.show

  override lazy val toString: String = x.toString

  /**
    * Converts the true value of this NumericField to a Double.
    * If the conversion is unsuccessful, it throws a CoreException.
    *
    * @return the Double representation of this NumericField, wrapped in Option.
    */
  lazy val maybeDouble: Option[Double] =
    x.toPureNumber.toNominalDouble

  /**
    * Converts the true value of this NumericField to a Double.
    * If the conversion is unsuccessful, it throws a CoreException.
    *
    * @return the Double representation of this NumericField.
    */
  lazy val toDouble: Double =
    recover(maybeDouble)(CoreException("NumericField.toDouble: logic error: x"))

  /**
    * Compares the current object with the specified object for equality.
    *
    * CONSIDER eliminating this method as it is simply the default implementation. (#372)
    *
    * @param obj the object to compare with the current object
    * @return true if the specified object is of type `NumericField` and its value matches the current object's value, false otherwise
    */
  override def equals(obj: Any): Boolean = obj match {
    case that: NumericField =>
      x == that.x
    case _ =>
      false
  }

  /**
    * Computes a hash code value for the object.
    * This method is intended to provide a consistent hash code implementation
    * based on the `hashCode` of the encapsulated value or component.
    *
    * @return an integer hash code value for the object
    */
  override def hashCode(): Int =
    x.hashCode()
}

/**
  * The `NumericField` object provides a representation and associated operations for real numbers.
  * It offers methods to create `NumericField` instances from various types (String, Int, Double, Rational),
  * and provides several utilities, implicit conversions, and typeclass instances for operations and comparisons.
  */
object NumericField {
  /**
    * Constructs a new NumericField from the given string representation of a number.
    *
    * @param w the string to be parsed and converted into a NumericField.
    * @return a new NumericField instance representing the parsed number.
    */
  def apply(w: String): NumericField =
    NumericField(Number(w))

  /**
    * Constructs a `NumericField` object from an integer value.
    *
    * @param x the integer value to be converted to a `NumericField`.
    * @return a `NumericField` instance representing the supplied integer.
    */
  def apply(x: Int): NumericField =
    NumericField(Number(x))

  /**
    * Converts a double value into a NumericField object.
    *
    * @param d the double value to be converted
    * @return a NumericField object representing the provided double value
    */
  def apply(d: Double): NumericField =
    NumericField(Number(d))

  /**
    * Converts a given Rational number into a NumericField number.
    *
    * @param r the Rational number to be converted.
    * @return the corresponding NumericField number representation of the input Rational.
    */
  def apply(r: Rational): NumericField =
    NumericField(Number(r))

  /**
    * Converts a `NumberLike` instance into a `NumericField`.
    *
    * The conversion operation determines the specific subtype of `NumberLike` and handles it accordingly.
    * If the input is a `Number`, it delegates the processing to `apply(Number)`.
    * Throws a `CoreException` if the input `NumberLike` cannot be converted into a `NumericField`.
    *
    * NOTE: there was a `case r: Rational` here until 1.12.0, delegating to `apply(Rational)`.
    * It went with `Rational extends NumberLike` (#653): a `Rational` can no longer arrive here,
    * and callers holding one should use the `apply(Rational)` overload above, which they would
    * have resolved to anyway.
    *
    * @param n the `NumberLike` instance to be converted to a `NumericField`.
    * @return a `NumericField` representing the converted `NumberLike` input.
    * @note Throws CoreException if the input cannot be converted into a `NumericField`.
    */
  def apply(n: NumberLike): NumericField = n match {
    case x: NumericField =>
      x
    case x: Number =>
      apply(x)
    case _ =>
      throw CoreException(s"NumericField.apply: cannot convert $n to a NumericField")
  }

  /**
    * Computes the arctangent of two `Field` values and returns the result as a `NumericField`.
    *
    * NOTE that Expression defines a more precise version of atan.
    *
    * This operation calculates the arctangent of the ratio `x / y`, using their numeric representations.
    * If either `x` or `y` cannot be converted into a numeric representation, the result is `NaN`.
    *
    * @param x the first `Field` input, representing the numerator in the arctangent calculation.
    * @param y the second `Field` input, representing the denominator in the arctangent calculation.
    * @return a `NumericField` value representing the arctangent of the arguments, or `NaN` if the inputs are not valid numbers.
    */
  def atan(x: Field, y: Field): NumericField =
    (for (a <- x.asNumber; b <- y.asNumber) yield NumericField(a `atan` b)).getOrElse(NumericField(Number.NaN))

  def log(x: Field, y: Field): NumericField =
    (for (a <- x.asNumber; b <- y.asNumber) yield NumericField(a `log` b)).getOrElse(NumericField(Number.NaN))

  //  val atanFunction: (Field, Field) => NumericField = atan

  /**
    * Creates a NumericField instance from a given Field if it can be represented as a real number.
    *
    * If the input Field is already a NumericField, it is returned as-is. If the input is a BaseComplex
    * instance and is identified as real (i.e., has no imaginary component), the corresponding
    * NumericField value is extracted. If the input cannot be represented as a NumericField, an exception is thrown.
    *
    * @param x the input Field to be converted to a NumericField.
    * @return a NumericField instance representing the input Field.
    * @note Throws CoreException if the input Field is not real or cannot be converted to a NumericField.
    */
  def createFromRealField(x: Field): NumericField = x match {
    case r: NumericField =>
      r
    case c: BaseComplex if c.isReal =>
      c.asNumber match {
        case Some(value) =>
          NumericField(value)
        case None =>
          throw CoreException(s"NumericField.createFromRealField: x cannot be represented as a NumericField: $x")
      }
    case _ =>
      throw CoreException(s"NumericField.createFromRealField: x is not real: $x")
  }

  /**
    * Method to parse a String and yield a Try[Number].
    *
    * NOTE: this method indirectly invokes apply(Rational, Representation, Option of Fuzz[Double] )
    *
    * @param w the String to be parsed.
    * @return a Number.
    */
  def parse(w: String): Try[NumericField] =
    Number.parse(w) map (NumericField(_))

  /**
    * Implicit class to operate on Numbers introduced as integers.
    *
    * CONSIDER generalizing this to inputs of Values (or Rationals, Doubles). (#238)
    *
    * @param x an Int to be treated as a NumericField.
    */
  implicit class NumericFieldOps(x: Int) {

    /**
      * Add this x (a NumericField) and yield a NumericField.
      *
      * @param y the addend, a NumericField.
      * @return a NumericField whose value is x + y.
      */
    def +(y: NumericField): NumericField =
      createFromRealField(NumericField(x) `add` y)

    /**
      * Multiply x by y (a NumericField) and yield a NumericField.
      *
      * @param y the multiplicand, a NumericField.
      * @return a NumericField whose value is x * y.
      */
    def *(y: NumericField): NumericField =
      createFromRealField(NumericField(x) `multiply` y)

    /**
      * Divide x by y (a NumericField) and yield a NumericField.
      *
      * @param y the divisor, a NumericField.
      * @return a NumericField whose value is x / y.
      */
    def /(y: NumericField): NumericField =
      *(createFromRealField(y.invert))

    /**
      * Divide x by y (an Int) and yield a NumericField.
      * NOTE: the colon is necessary in order to coerce the left hand operand to be a NumericField.
      *
      * @param y the divisor, an Int.
      * @return a NumericField whose value is x / y.
      */
    def :/(y: Int): NumericField =
      /(NumericField(y))
  }

  /**
    * Following are the definitions required by Ordering[NumericField]
    */
  trait NumericFieldIsOrdering extends Ordering[NumericField] {
    /**
      * When we do a compare on NatLog numbers, they are in the same order as PureNumber numbers (i.e. monotonically increasing).
      * It's not necessary to convert exact numbers to fuzzy numbers for this purpose, we simply
      * pretend that the NatLog numbers are PureNumber numbers.
      *
      * @param x the first NumericField.
      * @param y the second NumericField.
      * @return an Int representing the order.
      */
    def compare(x: NumericField, y: NumericField): Int =
      NumberIsOrdering.compare(x.x, y.x)
  }

  implicit object NumericFieldIsOrdering extends NumericFieldIsOrdering

  /**
    * Following are the definitions required by Numeric[NumericField]
    */
  trait NumericFieldIsNumeric extends Numeric[NumericField] with NumericFieldIsOrdering {
    /**
      * Adds two NumericField numbers and returns the result.
      *
      * @param x The first NumericField number to be added.
      * @param y The second NumericField number to be added.
      * @return The result of adding x and y as a NumericField number.
      */
    def plus(x: NumericField, y: NumericField): NumericField =
      createFromRealField(x `add` y)

    /**
      * Subtracts the second real number from the first real number.
      *
      * @param x the first operand of type NumericField
      * @param y the second operand of type NumericField to be subtracted from the first operand
      * @return the result of subtracting the second operand from the first operand, of type NumericField
      */
    def minus(x: NumericField, y: NumericField): NumericField =
      plus(x, negate(y))

    /**
      * Multiplies two NumericField numbers and returns the result as a NumericField.
      *
      * @param x the first NumericField number
      * @param y the second NumericField number
      * @return the product of x and y as a NumericField
      */
    def times(x: NumericField, y: NumericField): NumericField =
      createFromRealField(x `multiply` y)

    /**
      * Computes the negation of the given NumericField number.
      *
      * @param x the NumericField number to be negated
      * @return a new NumericField number representing the negation of the input value
      */
    def negate(x: NumericField): NumericField =
      createFromRealField(-x)

    /**
      * Converts an integer value to a `NumericField` instance.
      *
      * @param x the integer value to be converted.
      * @return the `NumericField` instance corresponding to the given integer value.
      */
    def fromInt(x: Int): NumericField =
      NumericField(x)

    /**
      * Parses a given string and attempts to convert it into an `Option[NumericField]`.
      *
      * @param str the input string that needs to be parsed
      * @return an `Option[NumericField]` representing the parsed value if successful, or `None` if the parsing fails
      */
    def parseString(str: String): Option[NumericField] =
      Number.parse(str).map(NumericField(_)).toOption

    /**
      * Converts a NumericField number to an Int by first converting it to a Long,
      * then narrowing it to an Int.
      *
      * @param x the NumericField number to be converted
      * @return the integer representation of the NumericField number
      */
    def toInt(x: NumericField): Int =
      toLong(x).toInt

    /**
      * Converts a `NumericField` value to its corresponding `Long` representation.
      *
      * @param x the `NumericField` value to be converted
      * @return the `Long` representation of the given `NumericField` value
      */
    def toLong(x: NumericField): Long =
      NumberIsFractional.toLong(x.x)

    /**
      * Converts a NumericField number into a Double representation.
      *
      * @param x the NumericField number to be converted
      * @return the Double representation of the given NumericField number
      */
    def toDouble(x: NumericField): Double =
      x.toDouble

    /**
      * Converts a NumericField number to a Float representation.
      *
      * @param x the NumericField number to be converted.
      * @return the Float representation of the given NumericField number.
      */
    def toFloat(x: NumericField): Float =
      toDouble(x).toFloat
  }

  /**
    * CONSIDER inlining this method or making it private. (#237)
    *
    * @param x the first number.
    * @param y the second number.
    * @return the order.
    */
  def doCompare(x: NumericField, y: NumericField): Int =
    NumericFieldIsOrdering.compare(x, y)

  /**
    * Following are the definitions required by Fractional[NumericField]
    */
  trait NumericFieldIsFractional extends Fractional[NumericField] with NumericFieldIsNumeric {
    /**
      * Divides one `NumericField` number by another.
      *
      * @param x the numerator as a `NumericField` number
      * @param y the denominator as a `NumericField` number, should not be zero
      * @return the result of dividing `x` by `y` as a `NumericField` number
      */
    def div(x: NumericField, y: NumericField): NumericField =
      times(x, createFromRealField(y.invert))
  }

  implicit object NumericFieldIsFractional extends NumericFieldIsFractional with NumericFieldIsNumeric with NumericFieldIsOrdering

  /**
    * Represents a constant NumericField number corresponding to "Not a Number" (NaN).
    *
    * This object is a specialized instance of `NumericField`, serving as a marker
    * for undefined or unrepresentable numerical values within the NumericField number context.
    *
    * Inherits all behavior and operations defined by the `NumericField` class, but
    * specific methods and operations involving NaN may yield NaN or
    * other behavior consistent with the IEEE 754 standard for floating-point arithmetic.
    */
  object NaN extends NumericField(Number.NaN)
}