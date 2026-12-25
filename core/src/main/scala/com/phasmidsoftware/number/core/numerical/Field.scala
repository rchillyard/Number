/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{Rational, Representation, Value}
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.misc.FP.*
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.one

import scala.language.implicitConversions

/**
  * Trait which describes the behavior of all Numbers and Complex instances.
  * See [[https://en.wikipedia.org/wiki/Field_(mathematics)]].
  *
  * The operations supported are addition, subtraction, multiplication and division.
  * By inference, we should be able to raise an instance of Field to a numeric power.
  *
  * NOTE: `Field` deliberately does NOT extend `Ordered` (#253). A field has no intrinsic order:
  * the complex numbers cannot be ordered in any way compatible with their arithmetic, and
  * `Complex` is a `Field` here. Comparison lives on the subtypes that really are ordered, such as
  * `Number`, which extends `Ordered[Number]`, and in the `Ordering` instances beside them.
  */
trait Field extends Numerical with Approximatable {

  /**
    * Determines if this Field instance is algebraic.
    * An algebraic Field is one that can be expressed as the root of a non-zero polynomial
    * with rational coefficients.
    * In this type hierarchy, we are going to consider that complex numbers are algebraic.
    * However, the subtrait which should probably be called `Algebraic` is, at least for now,
    * named `MultiVariate`.
    *
    * @return true if this Field is algebraic (multivariate); false otherwise.
    */
  def isAlgebraic: Boolean

  /**
    * Method to determine if this Field is represented by a Complex number.
    *
    * @return true if this is Complex.
    */
  def isComplex: Boolean

  /**
    * Method to determine if this Field is real-valued (i.e., the point lies on the real axis).
    *
    * @return true if not imaginary.
    */
  def isReal: Boolean

  /**
    * Converts this Field instance to its equivalent rational representation if it is real-valued.
    *
    * @return an Option containing the rational representation of this Field if it is real-valued; otherwise, None.
    */
  def toRational: Option[Rational] =
    if (isReal) asNumber.flatMap(_.toNominalRational) else None

  /**
    * Method to determine if this Field is imaginary-valued (i.e., the point lies on the imaginary axis).
    *
    * @return true if this is imaginary.
    */
  def isImaginary: Boolean

  /**
    * Add x to this Field and return the result.
    * See Number.plus for more detail.
    *
    * @param x the addend.
    * @return the sum.
    */
  infix def add(x: Field): Field

  /**
    * Synonym for add.
    *
    * @param x the addend.
    * @return the result.
    */
  infix def +(x: Field): Field = add(x)

  /**
    * Subtract x from this Field and return the result.
    *
    * @param x the subtrahend.
    * @return the difference of this - x.
    */
  infix def subtract(x: Field): Field = this + -x

  /**
    * Synonym for subtract.
    *
    * @param x the subtrahend.
    * @return <code>this - x</code>.
    */
  infix def -(x: Field): Field = subtract(x)

  /**
    * Multiply this Field by x and return the result.
    *
    * * @param x the multiplicand.
    * * @return the product.
    */
  infix def multiply(x: Field): Field

  /**
    * Multiply this Field by the given Field and return the result.
    *
    * @param x the multiplicand, an instance of Field.
    * @return the product of this Field and the given Field.
    */
  infix def *(x: Field): Field = multiply(x)

  /**
    * Divide this Field by x and return the result.
    *
    * @param x the divisor.
    * @return the quotient.
    */
  infix def divide(x: Field): Field

  /**
    * Raise this Field to the power p.
    *
    * @param p an Int.
    * @return this Field raised to power p.
    */
  infix def power(p: Int): Field = p match {
    case 0 =>
      RealField(FuzzyNumber.one)
    case 1 =>
      this
    case 2 =>
      this.square
    case _ =>
      power(FuzzyNumber(p)) // TODO need to simplify the result. See NumberSpec: power/work for squaring Log2 (#319)
  }

  /**
    * Squares this Field instance by multiplying it with itself.
    *
    * @return the result of squaring this Field.
    */
  def square: Field

  /**
    * Yields the inverse of this Field.
    * A Number is first normalized so that its representation is PureNumber, since we cannot directly invert Numbers with other
    * representations.
    * NOTE this was declared in Numerical until 1.14.0 (#362).
    */
  def invert: Field

  /**
    * Raises this Field to the power of the specified number.
    *
    * @param p the exponent, provided as a Number.
    * @return the result of raising this Field to the power p.
    */
  infix def power(p: FuzzyNumber): Field

  /**
    * Raise this Field to the power p.
    *
    * @param p a Field.
    * @return this Field raised to power p.
    */
  infix def power(p: Field): Field

  /**
    * Computes an approximation of the field as a real number, if possible.
    * This method attempts to map the underlying numerical representation
    * to a real value.
    *
    * @return an Option containing the RealField representation of this field if it can be
    *         approximated, or None if the approximation is not possible.
    */
  def approximation: Option[RealField] =
    asNumber map (RealField(_)) // TODO check this is correct (#320)

  /**
    * Computes the sine of this Field.
    *
    * @return the sine of this Field, as an instance of Field.
    */
  def sin: Field

  /**
    * Computes the trigonometric cosine of this Field.
    *
    * @return the cosine of this Field.
    */
  def cos: Field

  /**
    * Computes the tangent of this Field.
    *
    * @return the tangent of this Field as a new Field.
    */
  def tan: Field

  /**
    * Calculates the arctangent (inverse tangent) of the given RealField number.
    *
    * @param y the RealField number whose arctangent is to be calculated.
    * @return the arctangent of the specified RealField number, represented as a Field.
    */
  def atan(y: RealField): Field

  /**
    * Computes the natural logarithm (log base e) of this Field.
    *
    * @return a new Field representing the result of the logarithmic computation.
    */
  def ln: Field

  /**
    * Computes the exponential of this Field.
    *
    * @return a Field representing the exponential of this instance.
    */
  def exp: Field

  def sinh: Field

  def cosh: Field

  def tanh: Field
}

/**
  * Companion object Field provides utility methods and implicit conversions for the Field type.
  * It also acts as a container for implicit definitions and helpers relating to the Field type.
  */
object Field {

  /**
    * Creates a `Field` instance based on the provided `Value` and `Representation`.
    *
    * @param value  the `Value` to be used in the creation of the `Field`.
    * @param rep    the `Representation` to be used in the creation of the `Field`.
    * @return a `Field` instance constructed from the given `Value` and `Representation`.
    */
  def apply(value: Value, rep: Representation): Field =
    RealField(one.make(value, rep))

  /**
    * Attempt to force the given field to be a Number.
    * Because this may throw an Exception, it is much better to use asNumber, an instance method of Field.
    *
    * @param field the given field.
    * @return a Number if field is a Number, otherwise, this will throw a CoreException.
    */
  def convertToNumber(field: Field): FuzzyNumber = recover(field.asNumber)(CoreException(s"$field is not a Number"))

  /**
    * Implicit converter from `Rational` value to a `Field` value.
    *
    * @param r the Rational value to be converted.
    * @return a Field representation of the provided Rational value.
    */
  implicit def convertRationalToField(r: Rational): Field = RealField(r)

  /**
    * Definition of concrete (implicit) type class object for Field being Fuzzy.
    */
  implicit object FieldIsFuzzy extends Fuzzy[Field] {
    /**
      * Method to determine if x1 and x2 can be considered the same with a probability of p.
      *
      * @param confidence a probability between 0 and 1 -- 0 would always result in true; 1 will result in false unless x1 actually is x2.
      * @param x1 a value of X.
      * @param x2 a value of X.
      * @return true if x1 and x2 are considered equal with probability p.
      */
    def same(confidence: Double)(x1: Field, x2: Field): Boolean = x1.add(-x2).asNumber.exists(_.isProbablyZero(confidence))
  }
}

/**
  * A `Field` whose values are those of an algebraically closed field: every non-constant polynomial
  * with coefficients in it has a root in it, so `isAlgebraic` is true. `Complex` is the one such field
  * here; `RealField`, its sibling under `Field`, is not algebraically closed.
  *
  * NOTE until 1.15.0 this was `Multivariate`, which named the two components a complex value has
  * rather than the property `isAlgebraic` records (#321). `Algebraic` would have collided with the
  * algebra module's own `Algebraic`.
  */
trait AlgebraicField extends Field {
  /**
    * @return true.
    */
  lazy val isAlgebraic: Boolean = true
}