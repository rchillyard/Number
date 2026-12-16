/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.inner.Value.{fromDouble, fromInt, fromRational}
import com.phasmidsoftware.number.core.misc.FP.{optional, toTry}
import com.phasmidsoftware.number.core.misc.{CoreException, CoreExceptionWithCause}
import com.phasmidsoftware.number.core.numerical.Field.convertToNumber
import com.phasmidsoftware.number.core.inner.Fuzziness.oneSigma
import com.phasmidsoftware.number.core.numerical.Number.{inverse, negate, rationalToNumber}
import com.phasmidsoftware.number.core.numerical.NumberParser
import com.phasmidsoftware.number.core.inner.RationalParser.parseComponents

import scala.annotation.tailrec
import scala.language.{implicitConversions, postfixOps}
import scala.util.*

/**
  * Trait to model numbers as a sub-class of Field and such that we can order Numbers.
  * That's to say that Numbers have linear domain and all belong, directly or indirectly, to the set R (real numbers).
  *
  * Every number has three properties:
  * * nominalValue: Value
  * * representation: Representation
  * * fuzz: (from extending Fuzz[Double]).
  *
  * NOTE `Serializable` was added in 1.12.0 (#245). `ExactNumber` and `FuzzyNumber` are case
  * classes and so were already marked serializable, but Java serialization also requires the first
  * non-serializable superclass to have an accessible no-arg constructor, and `GeneralNumber` is an
  * abstract class with three constructor parameters. Writing one out therefore failed with
  * `InvalidClassException: no valid constructor`, which is what the "can serialize and deserialize"
  * property in `RealAlgebraicInstancesLawSpec` was reporting. `Rational` never had the problem,
  * being a plain case class.
  */
trait Number extends Fuzz[Double] with Ordered[Number] with Numerical with Serializable {

  /**
    * The nominal value of this `Number`.
    *
    * @return the nominalValue.
    */
  def nominalValue: Value

  /**
    * The representation of this Number.
    * Ordinary numbers are of PureNumber representation, angles have representation Radian, and natural logs have representation NatLog.
    *
    * @return the representation.
    */
  def rep: Representation

  /**
    * Retrieves an optional Representation instance.
    *
    * @return `Some(representation)`.
    */
  def maybeRep: Option[Representation] = Some(rep)

  /**
    * Method to determine if this is a valid Number.
    * An invalid number has a value of form Left(Left(Left(None)))
    *
    * @return true if this is a valid Number
    */
  def isValid: Boolean

  /**
    * Method to determine if this is an imaginary Number,
    * that's to say a number with negative value and SquareRoot as its representation.
    *
    * @return true if imaginary.
    */
  def isImaginary: Boolean

  /**
    * Method to make some trivial simplifications of this Number (only if exact).
    *
    * @return either this Number or a simplified Number.
    */
  def simplify: Number

  /**
    * Method to determine the sense of this number: negative, zero, or positive.
    * If this FuzzyNumber cannot be distinguished from zero with p confidence, then
    *
    * @param confidence the confidence desired.
    * @return an Int which is negative, zero, or positive according to the magnitude of this.
    */
  def signum(confidence: Double = oneSigma): Int

  /**
    * Method to apply a function to this Number.
    *
    * @param f      a function Double=>Double.
    * @param dfByDx the first derivative of rep.
    * @return a Try[Number] which is the result of applying rep to this Number.
    */
  def applyFunc(f: Double => Double, dfByDx: Double => Double): Try[Number]

  /**
    * Converts the current number instance into a pure number representation.
    * The conversion is based on the representation and fuzz values associated with the number.
    * NOTE that even if `this Number` is exact, the result may not be.
    *
    * @return A new instance of Number in pure number representation, performing the necessary conversion
    *         and scaling if required.
    */
  lazy val toPureNumber: Number = (rep, fuzz) match {
    case (PureNumber, _) =>
      this
    case (f, z) =>
      f.convert(nominalValue, PureNumber) match {
        case Some(value) =>
          Number.create(value, PureNumber, z)
        case None =>
          scale(PureNumber)
      }
  }

  /**
    * Method to get the nominalValue of this Number as an optional Double.
    *
    * @return an Some(Double) which is the closest possible nominalValue to the nominal nominalValue,
    *         otherwise None if this is invalid.
    */
  lazy val toNominalDouble: Option[Double] = maybeNominalDouble

  /**
    * An optional Double that corresponds to the value of this Number (but ignoring the representation).
    */
  def maybeNominalDouble: Option[Double]

  /**
    * Method to determine if this Number is actually represented is an Integer.
    *
    * @return true if exact and integral.
    */
  def isInteger: Boolean

  /**
    * Method to determine if this Number is actually represented as a Rational.
    *
    * @return true if exact and rational.
    */
  def isRational: Boolean

  /**
    * Method to get the value of this Number as an (optional) Rational.
    * If this is actually a Double, it will be converted to a Rational according to the implicit conversion from Double to Rational.
    * See Rational.convertDouble(x).
    *
    * @return an Option of Rational.
    */
  def toNominalRational: Option[Rational]

  /**
    * Method to get the value of this Number as an Int.
    *
    * @return an Option of Int. If this Number cannot be converted to an Int, then None will be returned.
    */
  def toInt: Option[Int]

  /**
    * Method to get the value of this Number as an Long.
    *
    * @return an Option of Long. If this Number cannot be converted to a Long, then None will be returned.
    */
  def toLong: Option[Long] =
    toNominalRational flatMap (_.maybeLong)

  /**
    * Method to get the value of this Number as an (optional) BigInt.
    * This will return Some(x) only if this is an Int, or a Rational with unit denominator.
    *
    * @return an Option of BigInt.
    */
  def toBigInt: Option[BigInt]

  /**
    * Method to get the value of this Number as an (optional) BigInt.
    * This will return Some(x) only if this is an Int, or a Rational with unit denominator.
    *
    * @return an Option of BigDecimal.
    */
  def toBigDecimal: Option[BigDecimal]

  /**
    * Method to determine if this Number is positive.
    * Use case: does the String representation not start with a "-"?
    *
    * @return true if this Number is greater than or equal to 0.
    */
  def isPositive: Boolean

  /**
    * Negative of this Number.
    */
  def makeNegative: Number

  /**
    * Negates the value of the instance conditionally based on the input parameter.
    *
    * @param cond A boolean parameter that determines whether to negate the value.
    *             If true, the negation function `makeNegative` is applied.
    *             Otherwise, the current instance is returned unchanged.
    * @return The negated value as a `Number` if the condition is true,
    *         or the current instance if the condition is false.
    */
  def negateConditional(cond: Boolean): Number =
    if (cond) makeNegative else this

  /**
    * Add this Number to n.
    *
    * @param n another Number.
    * @return the sum of this and n.
    */
  infix def doAdd(n: Number): Number

  /**
    * Subtract n from this Number
    *
    * @param n another Number.
    * @return the difference of this and n.
    */
  def doSubtract(n: Number): Number =
    doAdd(negate(n))

  /**
    * Multiply this Number by n.
    *
    * @param n another Number.
    * @return the product of this and n.
    */
  infix def doMultiply(n: Number): Number

  /**
    * Perform an exact scalar multiplication of this `Number` by the scale factor `x`.
    * Implemented by `doMultiple(Rational)` where you should consult NOTE
    *
    * @param x an Int.
    * @return a new Number which is this Number scaled by z.
    */
  def doMultiple(x: Int): Number =
    doMultiple(Rational(x))

  /**
    * Perform an exact scalar multiplication of this `Number` by the scale factor `r`.
    *
    * NOTE that numbers with `Logarithmic` representations cannot be scaled exactly in this way.
    *
    * @param r a Rational.
    * @return a new Number which is this Number scaled by z.
    */
  def doMultiple(r: Rational): Number =
    GeneralNumber.times(this, r)

  /**
    * Divide this Number by n.
    *
    * @param n another Number.
    * @return this quotient of this and n, i.e., this/n.
    */
  infix def doDivide(n: Number): Number


  /**
    * Add x to this Number and return the result.
    *
    * @param x the addend.
    * @return the sum.
    */
  def add(x: Field): Field =
    x match {
      case RealField(n) if n.isImaginary =>
        ComplexCartesian.fromImaginary(n) `doAdd` Complex(this)
      case RealField(n) =>
        RealField(doAdd(n))
      case c@BaseComplex(_, _) =>
        c.add(this.asComplex)
      case _ =>
        throw CoreException(s"logic error: add not supported for this addend: $x")
    }

  /**
    * Raise this Number to the power p.
    *
    * @param p a Number.
    * @return this Number raised to the power of p.
    */
  def doPower(p: Number): Number

  // NOTE Following are methods defined in Field.

  /**
    * Multiplies the current instance by another Field and returns the result.
    * Handles special cases such as multiplication with zero, one, or specific constants.
    *
    * NOTE this code seems almost identical to the times method in GeneralNumber
    * CONSIDER combining them and using the Representation facilities more. (#344)
    *
    * @param x the Field instance to be multiplied with the current instance
    * @return the result of the multiplication as a Field
    */
  def multiply(x: Field): Field = (this, x) match {
    case (Constants.zero, _) if x.isInfinite =>
      Constants.NaN
    case (_, Constants.zero) if this.isInfinite =>
      Constants.NaN
    case (a, b) if a.isInfinite || b.isInfinite =>
      Constants.infinity
    case (Number.zero, _) | (_, Constants.zero) =>
      Constants.zero
    case (Number.one, _) =>
      x
    case (_, Constants.one) =>
      RealField(this)
    case (Number.i, Constants.pi) | (Number.pi, Constants.i) =>
      Constants.iPi
    case (n, Constants.i) =>
      n.asComplex.rotate
    case (a@ExactNumber(va, fa), RealField(b@ExactNumber(vb, fb))) =>
      fa.multiply(va, vb, fb) match {
        case Some((v, f, _)) =>
          RealField(a.make(v, f))
        case None =>
          doMultiply(b).normalize
      }
    case (_, RealField(n)) =>
      doMultiply(n).normalize
    case (_, c@BaseComplex(_, _)) =>
      c.multiply(this.asComplex)
    case _ =>
      throw CoreException("logic error: multiply not supported for non-Number multiplicands")
  }

  /**
    * Divide this Number by x and return the result.
    *
    * @param x the divisor.
    * @return the quotient.
    */
  def divide(x: Field): Field = x match {
    case RealField(n) =>
      RealField(doDivide(n))
    case c@BaseComplex(_, _) =>
      this.asComplex.divide(c)
  }

  /**
    * Change the sign of this Number.
    */
  def unary_- : Field =
    RealField(makeNegative)

  def power(p: Number): Number = p match {
    case Number.zero =>
      Number.one
    case Number.one =>
      this
    case Number.negOne =>
      inverse(this)
    case Number.two =>
      this `doMultiply` this
    case _ =>
      doPower(p)
  }

  /**
    * Calculates the square of a number by multiplying the number by itself.
    * CONSIDER different implementations according to the representation. (#345)
    *
    * @return the result of squaring this number
    */
  lazy val square: Number = this `doMultiply` this

  /**
    * Raise this Number to the power p.
    *
    * @param p a Field.
    * @return this Number raised to power p.
    */
  def power(p: Field): Field = p match {
    case RealField(n) =>
      RealField(doPower(n))
    case ComplexCartesian(x, y) =>
      ComplexPolar(doPower(x), y)
    case _ =>
      throw CoreException("logic error: power not supported for non-Number powers")
  }

  /**
    * Yields the inverse of this Number.
    * This Number is first normalized so that its representation is PureNumber, since we cannot directly invert Numbers with other
    * representations.
    *
    * CONSIDER allowing logarithmic numbers to be inverted simply by changing the sign of the value. (#235)
    */
  lazy val invert: Field =
    RealField(getInverse)

  /**
    * Yields the inverse of this Number.
    * This Number is first normalized so that its representation is PureNumber, since we cannot directly invert Numbers with other
    * representations.
    *
    * CONSIDER allowing logarithmic numbers to be inverted simply by changing the sign of the value. (#235)
    */
  lazy val getInverse: Number =
    Number.inverse(convertToNumber(normalize))

  /**
    * Yields the square root of this Number.
    * If possible, the result will be exact.
    */
  lazy val sqrt: Number

  /**
    * Method to determine the sine of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the sine of this.
    */
  lazy val sin: Number

  /**
    * Method to determine the cosine of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the cosine.
    */
  lazy val cos: Number

  /**
    * Method to determine the tangent of this Number.
    * The result will be a Number with PureNumber representation.
    * NOTE that not all cases have been tested.
    *
    * @return the tangent
    */
  lazy val tan: Number =
    (nominalValue, rep) match { // CONSIDER modulating first. (#240)
      case (Left(Right(r)), Radian) =>
        r match {
          case Rational(Rational.bigOne, Rational.bigThree) =>
            Number.root3
          case Rational(Rational.bigThree, Rational.bigFour) | Rational(Rational.bigSeven, Rational.bigFour) =>
            negate(Number.one)
          case Rational(Rational.bigOne, Rational.bigFour) | Rational(Rational.bigFive, Rational.bigFour) =>
            Number.one
          case Rational(Rational.bigOne, Rational.bigSix) =>
            inverse(Number.root3)
          case _ =>
            sin `doDivide` cos
        }
      case _ =>
        sin `doDivide` cos
    }

  /**
    * Calculate the angle whose opposite length is y and whose adjacent length is this.
    *
    * @param y the opposite length
    * @return the angle defined by x = this, y = y
    */
  def atan(y: Number): Number

  /**
    * Returns the log of this Number in base b.
    *
    * @param b the base for which to calculate the logarithm
    * @return the logarithm of the input number to base b
    */
  def log(b: Number): Number

  /**
    * Method to determine the natural log of this Number.
    * The result will be a Number with `PureNumber` representation.
    *
    * @return the natural log of this.
    */
  def ln: Field

  /**
    * Method to raise e to the power of this number.
    * The result will be a Number with NatLog representation.
    *
    * @return the e to the power of this.
    */
  def exp: Number

  /**
    * Method to determine the sine of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the sine of this.
    */
  def sinh: Number

  /**
    * Method to determine the cosine of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the cosine.
    */
  def cosh: Number
  
  def tanh: Number
  
  /**
    * Method to determine the sense of this number: negative, zero, or positive.
    *
    * @return an Int which is negative, zero, or positive according to the magnitude of this.
    */
  def signum: Int

  /**
    * Method to yield the absolute value of this Number.
    *
    * @return this if its positive, else - this.
    */
  def abs: Number

  /**
    * @return Some(this).
    */
  def asNumber: Option[Number] = Some(this)

  /**
    * Method to return this Number as a Complex.
    *
    * @return Complex(this) as appropriate.
    */
  lazy val asComplex: Complex = if (isImaginary)
    ComplexCartesian.fromImaginary(this)
  else if (isZero)
    ComplexCartesian(Number.zero)
  else
    ComplexPolar(this)

  /**
    * Method to create a new version of this, but with representation rep.
    * NOTE: the result will have the same absolute magnitude as this.
    * In other words,  in the case where rep differs from representation, the numerical value of the result's value will be different
    * from this value.
    *
    * @param f the new representation for the result.
    * @return a Number based on this and representation.
    */
  def scale(f: Representation): Number

  /**
    * Perform a fuzzy comparison where we only require p confidence to know that this and other are effectively the same.
    *
    * @param other the Number to be compared with.
    * @param confidence the confidence expressed as a fraction of 1 (oneSigma would be a typical value).
    * @return -1, 0, 1 as usual.
    */
  def fuzzyCompare(other: Number, confidence: Double = oneSigma): Int

  /**
    * Return optional Fuzziness of Box shape, such that
    * <code>this</code> would be considered just within the resulting tolerance.
    *
    * @param other another Number: the ideal or target value.
    * @return an optional relative Fuzziness.
    */
  def asComparedWith(other: Number): Option[Fuzziness[Double]]

  /**
    * @param confidence the confidence desired. Ignored if isZero is true.
    * @return true if this Number is equivalent to zero with at least p confidence.
    */
  def isProbablyZero(confidence: Double = oneSigma): Boolean

  /**
    * Calculates the probability of an event resulting in zero under the given conditions.
    * The method returns an optional value to represent cases where the probability
    * cannot be determined.
    *
    * @return An Option containing the probability as a Double if it can be computed,
    *         or None if the probability is indeterminate.
    */
  def probabilityOfZero: Option[Double]

  /**
    * Retrieves the optional threshold value for confidence, which can be used
    * to determine a cut-off point for decision-making or validation processes.
    *
    * @return An `Option[Double]` representing the confidence threshold.
    *         `Some(value)` indicates a */
  def thresholdConfidence: Option[Double]

  /**
    * Evaluate a dyadic operator on this and other, using either plus, times, ... according to the value of op.
    * NOTE: this and other must have been aligned by type so that they have the same structure.
    *
    * @param other the other operand, a Number.
    * @param rep   the representation to apply to the result.
    * @param op    the appropriate DyadicOperation.
    * @return a new Number which is result of applying the appropriate function to the operands this and other.
    */
  def composeDyadic(other: Number, rep: Representation)(op: DyadicOperation): Option[Number]

  /**
    * Evaluate a monadic operator on this.
    *
    * @param rep the representation to apply to the result.
    * @param op the appropriate MonadicOperation.
    * @return a new Number which is result of applying the appropriate function to the operand this.
    */
  def transformMonadic(rep: Representation)(op: MonadicOperation): Option[Number]

  /**
    * Evaluate a query operator on this.
    *
    * @param op the appropriate QueryOperation.
    * @return a T.
    */
  def query[T](op: QueryOperation[T], defaultVal: => T): T

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Both the value and the representation will be changed.
    *
    * @param v the value.
    * @param rep the representation.
    * @return either a Number.
    */
  def make(v: Value, rep: Representation): Number

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the representation will change.
    * This method does not need to be followed by a call to specialize.
    *
    * @param rep the representation.
    * @return either a Number.
    */
  def make(rep: Representation): Number

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the value.
    * @return either a Number.
    */
  def make(v: Value): Number

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the value.
    * @param rep Representation.
    * @return either a Number.
    */
  def make(v: Int, rep: Representation): Number

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the value.
    * @return either a Number.
    */
  def make(v: Int): Number

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value and the representation will change.
    * This method should be followed by a call to specialize.
    *
    * @param r a Rational.
    * @param rep Representation.
    * @return either a Number.
    */
  def make(r: Rational, rep: Representation): Number

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the value.
    * @return either a Number.
    */
  def make(v: Rational): Number

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value and representation will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the value (a Double).
    * @param rep Representation.
    * @return either a Number.
    */
  def make(v: Double, rep: Representation): Number

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value and representation will change.
    * This method should be followed by a call to specialize.
    *
    * @param v  the value (a Double).
    * @param rep Representation.
    * @param fo optional fuzz.
    * @return either a Number.
    */
  def make(v: Double, rep: Representation, fo: Option[Fuzziness[Double]]): Number

  /**
    * Make a copy of this Number, with the same value and representation but with a different value of fuzziness.
    *
    * @param fo the (optional) fuzziness.
    * @return a Number.
    */
  def make(fo: Option[Fuzziness[Double]]): Number

  /**
    * Return a Number which uses the most restricted type possible.
    * A Number based on a Double will yield a Number based on a Rational (if the conversion is exact).
    * A Number based on a Rational will yield a Number based on a BigInt (if there is a unit denominator).
    * A Number based on a BigInt will yield a Number based on a Int (if it is sufficiently small).
    *
    * CONSIDER do we really need this in Number? (#346)
    *
    * @return a Number with the same magnitude as this.
    */
  def specialize: Number

  /**
    * Method to ensure that the value is within some representation-specific range.
    * In particular, Radian=based numbers are modulated to the range 0..2
    *
    * @return this or an equivalent Number.
    */
  def modulate: Number
}

object Number {

  /**
    * The implicit conversion from `Rational` to `Number`.
    *
    * NOTE this lived in `object Rational` as `convertToNumber` until 1.12.0 (#652). It was the
    * last thing making `core.inner` depend on `core.numerical`, and moving it here made `core`
    * acyclic: see the NOTE in `Rational` and `docs/architecture/package-dependencies.md`.
    *
    * NOTE the move is not invisible to callers, and the two directions differ. Where the expected
    * type is a `Number` -- `val n: Number = r`, or passing an argument -- this companion is in
    * implicit scope and nothing need be imported. Where the conversion has to supply a MEMBER,
    * as in `r.sin`, there is no expected type to work from, so the compiler looks only in the
    * companion of `Rational` and will not find this. Such call sites need
    * `import com.phasmidsoftware.number.core.numerical.Number.rationalToNumber`, and the compiler
    * says so by name. Renamed from `convertToNumber` because `Field.convertToNumber` is imported
    * into this file and the two would be ambiguous.
    *
    * @param x a `Rational`.
    * @return the corresponding `Number`.
    */
  implicit def rationalToNumber(x: Rational): Number =
    Number(x)

  /**
    * Applies the given input to create a Number instance.
    *
    * NOTE: there was a `case r@Rational(_, _)` here until 1.12.0, which went with
    * `Rational extends NumberLike` (#653). The compiler did not object to it — a `case class`
    * is not `final`, so it could not rule out a subclass that was both — but it had become
    * unreachable. Callers holding a `Rational` want the `apply(Rational)` overload.
    *
    * @param x the input value of type NumberLike, which can be
    *          a Number, or another acceptable form from which a Number
    *          can be created.
    * @return a Number instance created from the input x if its type matches
    *         the expected forms. Throws a CoreException otherwise.
    */
  def apply(x: NumberLike): Number = x match {
    case n: Number => n
    case _ => throw CoreException(s"Cannot create a Number from $x")
  }

  /**
    * Provides an implicit object for handling operations on `Number` with fractional, numeric, and ordering capabilities.
    *
    * This implicit object combines the functionality of `NumberIsFractional`, `NumberIsNumeric`, and `NumberIsOrdering`,
    * enabling division operations along with general numeric and ordering functionalities for the `Number` type.
    */
  implicit object NumberIsFractional extends NumberIsFractional with NumberIsNumeric with NumberIsOrdering

  /**
    * Exact value of 0
    */
  lazy val zero: Number = 0
  /**
    * Exact value of -0
    */
  lazy val negZero: Number = Rational.negZero
  /**
    * Exact value of 1
    */
  lazy val one: Number = 1
  /**
    * Exact value of -1
    */
  lazy val negOne: Number = -1
  /**
    * Exact value of 2
    */
  lazy val two: Number = 2
  /**
    * A constant value representing the number three as a `Number` type.
    */
  lazy val three: Number = 3
  /**
    * Exact value of 1/2
    */
  lazy val half: Number = Rational.half
  /**
    * Exact value of 10
    */
  lazy val ten: Number = Rational.ten
  /**
    * Exact value of pi
    */
  lazy val pi: Number = Number(1, Radian)
  /**
    * Exact value of 𝛑
    */
  //noinspection NonAsciiCharacters
  lazy val `𝛑`: Number = pi
  /**
    * Exact value of 2 pi
    */
  lazy val twoPi: Number = Number(2, Radian)
  /**
    * Exact value of pi/2
    */
  lazy val piBy2: Number = Number(Rational.half, Radian)
  /**
    * Exact value of pi/4
    */
  lazy val piBy4: Number = Number(Rational(1, 4), Radian)
  /**
    * Represents the mathematical constant π/3.
    * It is defined as a `Number` with a rational value of 1/3
    * and a unit of measurement as `Radian`.
    */
  lazy val piBy3: Number = Number(Rational(1, 3), Radian)
  /**
    * Exact value of -pi
    */
  lazy val minusPi: Number = negate(pi)
  /**
    * Exact value of zero radians
    */
  lazy val zeroR: Number = Number(0, Radian)
  /**
    * Exact value of e
    */
  lazy val e: Number = ExactNumber(1, NatLog)
  /**
    * Exact value of i
    */
  lazy val i: Number = ExactNumber(-1, SquareRoot)

  /**
    * Represents the mathematical concept of infinity as a lazy value of type `Number`.
    * The value is constructed using an exact representation of infinity via the `ExactNumber` class.
    */
  lazy val `∞`: Number = ExactNumber(Rational.infinity)

  /**
    * Exact value of the Number √2 (not Complex)
    */
  lazy val root2: Number = Number(2, SquareRoot)
  /**
    * Exact value of √3
    */
  lazy val root3: Number = Number(3, SquareRoot)
  /**
    * Exact value of √5
    */
  lazy val root5: Number = Number(5, SquareRoot)

  // NOTE the `~` operators for attaching fuzz now live in Fuzziness, beside the Box and
  // Gaussian constructors they are built from. Import Fuzziness.~ for them (#619).

  /**
    * Attaches a stated uncertainty to a `Double`, yielding a fuzzy `Number`: an alternative to
    * parsing a fuzzy number from a String.
    *
    * NOTE this and its String counterpart below live here, beside the type they build, rather
    * than beside `lastPlaceDigits`, which they call. `lastPlaceDigits` moved to
    * `core.inner.Fuzziness` with the rest of the fuzz model, which cannot know about `Number`
    * (issues #640 and #631); these cannot follow it, because a `Number` is exactly what they
    * return. What #619 asked to keep visible is the contrast between `Fuzziness.halfLastPlace`,
    * which is **Box** because it says only how many digits were written, and
    * `Fuzziness.lastPlaceDigits`, which is **Gaussian** because the author is stating a measured
    * uncertainty; those two are still side by side, and `~` is the Gaussian one.
    *
    * NOTE use the String counterpart below, rather than this, where the fractional part ends in
    * a zero: a `Double` cannot preserve that, and the precision would be understated.
    *
    * @param x a Double.
    */
  extension (x: Double)
    /**
      * Yields a scalar `Number` whose value is x and whose fuzziness is Gaussian, with the given
      * two digits standing in the last two places of x as written.
      *
      * @param y a two-digit Int.
      * @return a Number with absolute, Gaussian fuzziness.
      */
    def ~(y: Int): Number =
      if (y >= 10 && y < 100)
        Number(x, PureNumber, Some(Fuzziness.lastPlaceDigits(y, BigDecimal(x).scale)))
      else
        throw CoreException(s"The ~ operator for defining fuzz for numbers must be followed by two digits: " + y)

  /**
    * Attaches a stated uncertainty to a number written as a String, yielding a fuzzy `Number`.
    *
    * This differs from the `Double` form in two ways. The input is a String, so that trailing
    * zeros in the fractional part are not lost, which would otherwise understate the precision.
    * And the result is a `Try[Number]`, because the String may not parse.
    *
    * NOTE the string is parsed twice, once by `Number.parse` for the value and once by
    * `parseComponents` for the written precision. See #621.
    *
    * @param w a String.
    */
  extension (w: String)
    /**
      * Yields a scalar `Number` whose value is w and whose fuzziness is Gaussian, with the given
      * two digits standing in the last two places of w as written.
      *
      * @param n a two-digit Int.
      * @return a Try of a Number with absolute, Gaussian fuzziness.
      */
    def ~(n: Int): Try[Number] =
      for {
        x <- Number.parse(w)
        components <- parseComponents(w)
        f <- toTry(components._3)(Failure(CoreException(s"no fractional part: " + w)))
        exp = components._4.getOrElse("0")
        e <- toTry(summon[Numeric[Int]].parseString(exp))(Failure(CoreException(s"Logic error: " + exp)))
        y <- toTry(optional[Int](x => x >= 10 && x < 100)(n))(Failure(CoreException(s"The ~ operator for defining fuzz for numbers must be followed by two digits: " + n)))
      } yield x.make(Some(Fuzziness.lastPlaceDigits(y, f.length, e)))

  /**
    * Implicit class to operate on Numbers introduced as integers.
    * CONSIDER reinstating the ∧ operator definitions (but they were never used). (#347)
    * CONSIDER generalizing this to inputs of Values (or Rationals, Doubles). (#238)
    *
    * @param x an Int to be treated as a Number.
    */
  implicit class NumberOps(x: Int) {

    /**
      * Treat this x as an imaginary number: the square root of the negated square of x.
      *
      * NOTE: this used to be a separate `implicit class IntToImaginary` at the foot of
      * `inner/Representation.scala`, inside `object SquareRoot`, which put the representation
      * layer in the business of building a `Number` (issues #636 and #631). It is folded into
      * `NumberOps` rather than moved as it stood, because a second implicit class on `Int`
      * beside this one would simply compete with it.
      *
      * @return a Number whose value is x times i.
      */
    lazy val i: Number = Number().make(-x * x, SquareRoot)

    /**
      * Add this x (a Number) and yield a Number.
      *
      * @param y the addend, a Number.
      * @return a Number whose value is x + y.
      */
    def +(y: Number): Number =
      Number(x) `doAdd` y

    /**
      * Multiply x by y (a Number) and yield a Number.
      *
      * @param y the multiplicand, a Number.
      * @return a Number whose value is x * y.
      */
    def *(y: Number): Number =
      Number(x) `doMultiply` y

    /**
      * Divide x by y (a Number) and yield a Number.
      *
      * @param y the divisor, a Number.
      * @return a Number whose value is x / y.
      */
    def /(y: Number): Number =
      convertToNumber(Number(x) `multiply` y.invert)

    /**
      * Divide x by y (an Int) and yield a Number.
      * NOTE: the colon is necessary in order to coerce the left hand operand to be a Number.
      *
      * @param y the divisor, an Int.
      * @return a Number whose value is x / y.
      */
    def :/(y: Int): Number = /(y)
  }

  /**
    * Implicit converter from Int to Number.
    *
    * @param x the Int to be converted.
    * @return the equivalent Number.
    */
  implicit def convertInt(x: Int): Number = Number(x)

  /**
    * Implicit converter from Double to Number.
    *
    * @param x the Double to be converted.
    * @return the equivalent Number.
    */
  implicit def convertDouble(x: Double): Number = Number(x)

  /**
    * NOTE: this unapply method does not match on the fuzz of a Number.
    *
    * @param arg a Number to be unapplied.
    * @return optional Value and Representation.
    */
  def unapply(arg: Number): Option[(Value, Representation)] =
    Some(arg.nominalValue, arg.rep)

  def createFromDouble(x: Double): Number =
    createFromDouble(x, PureNumber)

  /**
    * CONSIDER why do we need this method? (#348)
    *
    * NOTE not all double values should be given fuzz.
    *
    * @param x      a Double.
    * @param rep    a Representation.
    * @return a Number formed from x and representation using standard double precision fuzziness.
    */
  def createFromDouble(x: Double, rep: Representation): Number =
    apply(x, rep, Some(Fuzziness.doublePrecision))

  /**
    * Method to construct a Number from a Double.
    *
    * @param x      the Double value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Double, rep: Representation, fuzz: Option[Fuzziness[Double]]): Number =
    x match {
      case Double.NaN =>
        Number(None, rep, fuzz)
      case _ =>
        Number(Some(x), rep, fuzz)
    }

  /**
    * Method to construct a Number from an optional Double.
    *
    * @param xo     an optional Double.
    * @param representation the appropriate representation
    * @return a Number based on xo.
    */
  def apply(xo: Option[Double], rep: Representation, fuzz: Option[Fuzziness[Double]]): Number =
    create(fromDouble(xo), rep, fuzz)

  /**
    * Method to construct a new Number from value, representation and fuzz, according to whether there is any fuzziness.
    *
    * @param value      the value of the Number, expressed as a nested Either type.
    * @param actualFuzz the fuzziness of this Number.
    * @return a Number.
    */
  def create(value: Value, actualFuzz: Fuzziness[Double]): Number =
    create(value, PureNumber, Some(actualFuzz))

  /**
    * Method to construct a new Number from value, representation and fuzz, according to whether there is any fuzziness.
    *
    * @param value the value of the Number, expressed as a nested Either type.
    * @return a Number.
    */
  def create(value: Value): Number =
    create(value, PureNumber)

  /**
    * Method to construct a new Number from value, representation and fuzz, according to whether there is any fuzziness.
    *
    * @param value  the value of the Number, expressed as a nested Either type.
    * @param rep    the representation of the Number: valid representations are: PureNumber, Radian, and NatLog.
    * @return a Number.
    */
  def create(value: Value, rep: Representation): Number =
    create(value, rep, None)

  /**
    * Method to construct a Number from a String.
    * This is by far the best way of creating the number that you really want.
    *
    * @param x   the String rendering of the value.
    * @param rep the Representation of the value.
    * @return a Number based on x.
    */
  def apply(x: String, rep: Representation): Number =
    parse(x) match {
      // CONSIDER we should perhaps process n (e.g. to modulate a Radian value) (#236)
      case Success(n) =>
        n.make(rep)
      case Failure(e) =>
        throw CoreExceptionWithCause(s"apply(String, Representation): unable to parse $x", e)
    }

  /**
    * Method to construct a `Number` from a `String`.
    * This is by far the best way of creating the number that you really want.
    *
    * NOTE this does not invoke `apply(String, Representation)`, because no representation passed
    * there would do: `make(rep)` relabels the parsed value rather than converting it,
    * so "2𝛑" given `PureNumber` would become 2. Here the string's own representation is kept (#349).
    *
    * @param x the `String` representation of the value.
    * @return a Number based on `x`.
    */
  def apply(x: String): Number =
    parse(x) match {
      // CONSIDER we should perhaps process n (e.g. to modulate a Radian value) (#236)
      case Success(n) =>
        n
      case Failure(e) =>
        throw CoreExceptionWithCause(s"apply(String): unable to parse $x", e)
    }

  /**
    * Method to construct a unit Number with explicit representation.
    *
    * @param rep the appropriate representation
    * @return a unit Number with the given rep.
    */
  def apply(rep: Representation): Number =
    Number(1, rep)

  /**
    * Method to construct a Number from an Int.
    *
    * @param x      the Int value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Int, rep: Representation): Number =
    Number(x, rep, None)

  /**
    * Method to construct a Number from an Int.
    *
    * @param x      the Int value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Int, rep: Representation, fuzz: Option[Fuzziness[Double]]): Number =
    create(fromInt(x), rep, fuzz)

  /**
    * Method to construct a new Number from value, representation and fuzz, according to whether there is any fuzziness.
    *
    * CONSIDER modulate the result so that, in the case of a multiple of Radian, we restrict the range to 0 to 2pi immediately. (#240)
    * However, note that this will change the behavior such that it is no longer possible to have the constant 2pi.
    *
    * @param value  the value of the Number, expressed as a nested Either type.
    * @param rep    the representation of the Number: valid representations are: PureNumber, Radian, and NatLog.
    * @param fuzz   the fuzziness of this Number, wrapped in Option.
    * @return a Number.
    */
  def create(value: Value, rep: Representation, fuzz: Option[Fuzziness[Double]]): Number =
    (fuzz match {
      case None =>
        ExactNumber(value, rep)
      case _ =>
        FuzzyNumber(value, rep, fuzz)
    }).specialize

  /**
    * Method to construct a Number from an Int.
    *
    * @param x the Int value.
    * @return a Number based on x.
    */
  def apply(x: Int): Number =
    Number(x, PureNumber)

  /**
    * Method to construct a Number from a BigInt.
    *
    * @param x a BigInt value.
    * @return a Number based on x.
    */
  def apply(x: BigInt): Number =
    Number(x, PureNumber)

  /**
    * Method to construct a Number from a BigInt.
    *
    * @param x      the BigInt value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: BigInt, rep: Representation): Number =
    Number(x, rep, None)

  /**
    * Method to construct a Number from a BigInt.
    *
    * @param x      the BigInt value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: BigInt, rep: Representation, fuzz: Option[Fuzziness[Double]]): Number =
    apply(Rational(x), rep, fuzz)

  /**
    * Method to construct a Number from a Rational.
    *
    * @param x a Rational value.
    * @return a Number based on x.
    */
  def apply(x: Rational): Number =
    Number(x, PureNumber)

  /**
    * Method to construct a Number from a Rational.
    *
    * @param x      the BigInt value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Rational, rep: Representation): Number =
    Number(x, rep, None)

  /**
    * Applies the given representation to the specified long x and returns a Number result.
    *
    * @param x      the input value as a Long to be processed
    * @param rep    the Representation to be applied to the input value
    * @return a Number instance derived from the input value and representation
    */
  def apply(x: Long, rep: Representation): Number = Number(BigInt(x), rep)

  /**
    * Constructs a `Number` instance from the given long value.
    *
    * @param x the input long value
    * @return a `Number` instance representing the provided long value
    */
  def apply(x: Long): Number = Number(BigInt(x), PureNumber)

  /**
    * Method to construct a Number from a BigDecimal.
    *
    * @param x the BigDecimal value.
    * @return a Number based on x.
    */
  def apply(x: BigDecimal): Number =
    Number(x, PureNumber)

  /**
    * Method to construct a Number from a BigDecimal.
    *
    * @param x      the BigDecimal value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: BigDecimal, rep: Representation): Number =
    Number(x, rep, None)

  /**
    * Method to construct a Number from a BigDecimal.
    *
    * @param x      the BigDecimal value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: BigDecimal, rep: Representation, fuzz: Option[Fuzziness[Double]]): Number =
    Number(Rational(x), rep, fuzz)

  /**
    * Method to construct a Number from a Rational.
    * NOTE: this method is invoked indirectly by parse(String).
    *
    * @param x      the BigInt value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Rational, rep: Representation, fuzz: Option[Fuzziness[Double]]): Number =
    create(fromRational(x), rep, fuzz)

  /**
    * Method to construct a Number from an optional Double.
    *
    * @param xo an optional Double.
    * @return a Number based on xo.
    */
  def apply(xo: Option[Double]): Number =
    Number(xo, PureNumber)

  /**
    * Method to construct a Number from an optional Double.
    *
    * @param xo     an optional Double.
    * @param rep    the appropriate representation
    * @return a Number based on xo.
    */
  def apply(xo: Option[Double], rep: Representation): Number =
    Number(xo, rep, None)

  /**
    * Method to construct a Number from a Double.
    *
    * @param x the Double value.
    * @return a Number based on x.
    */
  def apply(x: Double): Number =
    Number(x, PureNumber)

  /**
    * Method to construct an invalid Number.
    *
    * @return a invalid Number.
    */
  def apply(): Number = NaN

  /**
    * Invalid number.
    */
  lazy val NaN: Number = Number(None)

  /**
    * Represents a constant value for positive infinity.
    * This value is defined using a `Number` wrapper around `Double.PositiveInfinity`.
    */
  lazy val Infinity: Number = Number(Double.PositiveInfinity)

  private val numberParser = NumberParser

  /**
    * Method to parse a String and yield a Try[Number].
    *
    * NOTE: this method indirectly invokes apply(Rational, Representation, Option of Fuzz[Double] )
    *
    * @param w the String to be parsed.
    * @return a Number.
    */
  def parse(w: String): Try[Number] = {
    val ny: Try[Number] = numberParser.parseNumber(w) map (_.specialize)
    ny flatMap (n => if (n.isValid) Success(n) else Failure(CoreException(s"parse: cannot parse $w as a Number")))
  }

  /**
    * Following are the definitions required by Ordering[Number]
    */
  trait NumberIsOrdering extends Ordering[Number] {
    /**
      * When we do a compare on NatLog numbers, they are in the same order as PureNumber numbers (i.e. monotonically increasing).
      * It's not necessary to convert exact numbers to fuzzy numbers for this purpose, we simply
      * pretend that the NatLog numbers are PureNumber numbers.
      *
      * @param x the first Number.
      * @param y the second Number.
      * @return an Int representing the order.
      */
    def compare(x: Number, y: Number): Int = {
      if (x == Number.NaN && y == Number.NaN) 0
      else if (x == Number.NaN || y == Number.NaN) throw CoreException("cannot compare NaN with non-NaN")
      else if (x.rep == NatLog && y.rep == NatLog)
        compare(x.make(PureNumber), y.make(PureNumber))
      else if (x.rep == Euler && y.rep == Euler)
        compare(x.make(Radian), y.make(Radian))
      else {
        // NOTE GeneralNumber has no compare, and ExactNumber.compare comes back here (#350).
        GeneralNumber.plus(x, Number.negate(y)).signum
      }
    }
  }

  implicit object NumberIsOrdering extends NumberIsOrdering

  /**
    * Method to construct a Number from a Double.
    *
    * @param x      the Double value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Double, rep: Representation): Number =
    Number(x, rep, None)

  /**
    * CONSIDER inlining this method or making it private. (#237)
    *
    * @param x the first number.
    * @param y the second number.
    * @return the order.
    */
  def doCompare(x: Number, y: Number): Int =
    NumberIsOrdering.compare(x, y)

  /**
    * Prepares and specializes a given optional number.
    *
    * @param no An optional value of type Number to be prepared.
    * @return A specialized Number derived from the prepared input.
    */
  def prepareWithSpecialize(no: Option[Number]): Number =
    prepare(no).specialize

  /**
    * Method to deal with a change of representation.
    *
    * TODO: this will work for FuzzyNumber but only if the fuzz is relative, and even then perhaps not for NatLog conversions. (#351)
    *
    * @param n      the Number to be scaled.
    * @param rep    the representation to which it should be converted.
    * @return the resulting Number (equivalent in value, but with a potentially different representation).
    */
  def scale(n: Number, rep: Representation): Number =
    (n.rep, rep) match {
      case (a, b) if a == b =>
        n
      case (NatLog, PureNumber) =>
        prepare(n.transformMonadic(rep)(MonadicOperationExp))
      case (PureNumber, NatLog) =>
        prepare(n.transformMonadic(rep)(MonadicOperationLn))
      case (NthRoot(_), PureNumber) if Value.signum(n.nominalValue) < 0 =>
        // CONSIDER we should handle i, the imaginary number here (#352)
        Number.NaN
      case (SquareRoot, PureNumber) =>
        prepare(n.transformMonadic(rep)(MonadicOperationSqrt)) // CONSIDER use of convert (#353)
      case (InversePower(r), PureNumber) =>
        prepare(n.composeDyadic(r.invert, rep)(DyadicOperationPower)) // CHECK that this handles fuzz correctly
      case (NatLog, Scalar(_)) | (Scalar(_), NatLog) | (Logarithmic(_), NthRoot(_)) =>
        scale(scale(n, PureNumber), rep)
      case (PureNumber, Logarithmic(_)) =>
        scale(scale(n, NatLog), rep)
      case (PureNumber, NthRoot(f)) =>
        convertScalarToRoot(n, rep, f)
      case (NthRoot(f), NatLog) =>
        convertRootToNatLog(n, rep, f)
      case (Scalar(_), Scalar(_)) =>
        prepare(n.rep.convert(n.nominalValue, rep) map (v => n.make(v, rep)))
      case (Logarithmic(_), Logarithmic(_)) =>
        prepare(n.rep.convert(n.nominalValue, rep) map (v => n.make(v, rep)))
      case (pr@InversePower(p), qr@InversePower(q)) =>
        pr.raise(n.nominalValue, Value.fromRational(q / p), PureNumber) match {
          case Some((v, _, _)) =>
            n.make(v, qr)
          case _ =>
            prepare(n.rep.convert(n.nominalValue, rep) map (v => n.make(v, rep)))
        }
      // NOTE this used to carry a commented-out `n` and the question "will this cause problems?
      // Should we throw an Exception instead?" (#245). It throws, and returning `n` unchanged
      // would be the worse answer: a caller that asked to scale into another representation and
      // silently got the original back would carry a number labelled with the wrong
      // representation into every later operation. The decision is recorded here rather than left
      // as a question in a comment that tracked nothing.
      //
      // NOTE the case is not redundant with the catch-all below, which raises the same error.
      // `Euler` is a `Logarithmic`, so without this it would fall into `(Logarithmic(_),
      // Scalar(_))` further down and recurse through `NatLog` instead of failing.
      case (Euler, _) | (_, Euler) =>
        throw CoreException(s"Number.scale: scaling between ${n.rep} and $rep representations is not supported")
      case (Logarithmic(_), Scalar(_)) =>
        scale(scale(n, NatLog), rep)
      case (InversePower(_), Logarithmic(_)) =>
        scale(scale(n, NatLog), rep)
      case (InversePower(_), Scalar(_)) =>
        scale(n, rep)
      case _ =>
        throw CoreException(s"Number.scale: scaling between ${n.rep} and $rep representations is not supported")
    }

  // CONSIDER some of the following should probably be moved to GeneralNumber (#354)

  /**
    * Method to change the sign of this Number.
    * The meaning of "change the sign" is in terms of pure numbers (PureNumber, Radian).
    * For any other representation, we convert <code>x</code> into PureNumber form (which will most likely introduce fuzziness).
    * Imaginary numbers cannot be negated--they must first be converted to Complex form and then negated.
    *
    * @param x a Number to be negated.
    * @return <code>-x</code> unless the negative cannot be represented, in which case a CoreException will be thrown.
    */
  @tailrec
  def negate(x: Number): Number =
    x.rep match {
      case p@Scalar(_) =>
        prepare(x.transformMonadic(p)(MonadicOperationNegate))
      case NthRoot(_) if Value.signum(x.nominalValue) < 0 =>
        throw CoreException(s"cannot negate imaginary number: $x")
      case _ =>
        negate(x.scale(PureNumber))
    }

  /**
    * Computes the inverse of the given number based on its representation type.
    *
    * @param x the number to be inverted
    * @return the inverted number, processed according to its representation type
    */
  def inverse(x: Number): Number = x.rep match {
    case PureNumber =>
      prepare(x.transformMonadic(PureNumber)(MonadicOperationInvert))
    case f@NthRoot(_) =>
      f.invert(x.nominalValue) match {
        case Some((v, f, _)) =>
          ExactNumber(v, f)
        case None =>
          prepare(x.transformMonadic(f)(MonadicOperationInvert))
      }
    case Radian | Euler | Log2 | NatLog | Log10 => // NOTE that we consider inverse of Radians to be the negative of the corresponding value
      negate(x)
    case _ =>
      throw CoreException(s"Number.inverse: cannot invert $x")
  }

  /**
    * CONSIDER move this to GeneralNumber as an instance method. (#355)
    *
    * @param x a Number.
    * @return -1, 0, or 1 according to its sign.
    */
  def signum(x: Number): Int = x match {
    case z: GeneralNumber =>
      z.query(QueryOperationSignum, 0)
  }

  /**
    * Implement sin of a Number.
    * See [[https://en.wikipedia.org/wiki/Sine_and_cosine]].
    *
    * CONSIDER implementing this (and cos) as part of exp method (providing a Complex parameter, of course). (#239)
    *
    * CONSIDER implementing this (and cos) by using MonadicOperationSin throughout. But NOTE that said operation will need enhancement before it can work identically. (#239)
    *
    * CONSIDER returning an Expression rather than a Number. That would enable an exact result for 1/12 and 5/12 pi. (#239)
    *
    * @param x a Number, typically in Radians, but if not, then will be converted.
    * @return a PureNumber Number which represents the sine of x.
    */
  def sin(x: Number): Number = {
    // TODO much of the logic here is a repeat of what's in transformMonadic. { (#356)
    val maybeModulated = x.scale(Radian).transformMonadic(Radian)(MonadicOperationModulate(-1, 1, inclusive = true, true))
    maybeModulated match {
      case Some(z) =>
        if (z.signum >= 0) {
          val y = x.scale(Radian)
          val q = y.doMultiply(12)
          if (q.rep == Radian) {
            lazy val oneOverRoot2 = Number(Rational.half, SquareRoot)
            lazy val rootThreeQuarters = Number(Rational(3, 4), SquareRoot)
            lazy val rootSix = Number(6, SquareRoot)
            q.toInt match {
              case Some(3) | Some(9) =>
                oneOverRoot2 // pi/4 and 3pi/4
              case Some(4) | Some(8) =>
                rootThreeQuarters // pi/3 and 2pi/3
              case Some(1) | Some(11) =>
                rootSix `doSubtract` root2 `doDivide` 4 // pi/12 and 11pi/12
              case Some(5) | Some(7) =>
                rootSix `doAdd` root2 `doDivide` 4 // 5pi/12 and 7pi/12 ditto
              case _ =>
                prepareWithSpecialize(y.transformMonadic(PureNumber)(MonadicOperationSin)) // this takes proper care of 0, 2, 6, 10, 12.
            }
          }
          else
            prepareWithSpecialize(y.transformMonadic(PureNumber)(MonadicOperationSin)) // this takes proper care of 0, 2, 6, 10, 12.

        } else negate(sin(negate(x)))
      case None =>
        throw CoreException(s"Number.sin: logic error")
    }
  }

  /**
    * Calculates the arctangent of the angle specified by the ratio of y to x.
    * The result is an angle expressed in radians.
    * NOTE x being zero needs no check here: y/x is then ±∞, which MonadicOperationAtan maps exactly to ±½π (#357).
    *
    * @param x the horizontal coordinate of the point
    * @param y the vertical coordinate of the point
    * @return the arctangent of the angle, in radians
    */
  def atan(x: Number, y: Number): Number =
    doAtan(x, y)

  /**
    * Yield the natural log of x.
    * If the representation is NatLog, then we force the representation to be PureNumber and simplify.
    * Otherwise, if the representation is PureNumber, we first convert it to a NatLog number, then call ln recursively.
    * Otherwise, we convert to a PureNumber number and call ln recursively.
    *
    * CONSIDER using x.rep.log(x.nominalValue) (#358)
    *
    * @param x a Number.
    * @return the natural log of x.
    */
  def ln(x: Number): Field = x.rep match {
    case NatLog =>
      RealField(x.make(PureNumber).simplify)
    case Euler =>
      ComplexPolar(Number.one, x.make(Radian).simplify)
    case PureNumber if x.signum < 0 =>
      // NOTE a negative has no real log, and scaling one to NatLog yields <undefined> with its
      // representation UNCHANGED, so the PureNumber branch below would recurse on it for ever --
      // a tail call, hence a hang rather than a StackOverflow (#739).
      // The principal value is ln|x| + iπ, which is what the SquareRoot branch below already
      // computes for its own case: a negative real is the polar (|x|, π).
      ComplexPolar(x.makeNegative, pi).ln
    case PureNumber =>
      ln(x.scale(NatLog))
    case SquareRoot if x.signum < 0 =>
      ComplexPolar(x.make(PureNumber).makeNegative, piBy2, 2).ln
    case NthRoot(r) if x.signum > 0 =>
      RealField(ln(x.make(PureNumber)) `divide` RealField(r))
    case _ =>
      ln(x.scale(PureNumber))
  }

  /**
    * Yield the exponential of x i.e., e to the power of x.
    * If the representation is `PureNumber`, then we force the representation to be `NatLog` and simplify.
    * Otherwise, we convert to a `PureNumber` number and call `exp` recursively.
    *
    * @param x a (real) Number whose representation is NatLog.
    * @return the value of e raised to the power of x.
    */
  @tailrec
  def exp(x: Number): Number = x.rep match {
    case PureNumber =>
      x.make(NatLog).simplify
    case _ =>
      exp(x.scale(PureNumber))
  }

  def sinh(x: Number): Number =
    prepareWithSpecialize(x.scale(PureNumber).transformMonadic(PureNumber)(MonadicOperationSinh))

  def cosh(x: Number): Number =
    prepareWithSpecialize(x.scale(PureNumber).transformMonadic(PureNumber)(MonadicOperationCosh))

  def tanh(x: Number): Number =
    prepareWithSpecialize(x.scale(PureNumber).transformMonadic(PureNumber)(MonadicOperationTanh))

  /**
    * Method to yield the square root of a Number.
    *
    * @param x the Number whose square root we need.
    * @return the square root of x.
    */
  def sqrt(x: Number): Number = x.rep match {
    case PureNumber =>
      x.make(SquareRoot).simplify
    case _ =>
      x.power(Number.half)
  }

  /**
    * This method returns a Number equivalent to x but with the value in an explicit representation-dependent range.
    * Only Radian is currently fixed within a range (-1 -> 1).
    *
    * @param x the Number to operate on.
    * @return either x or a number equivalent to x with value in defined range.
    */
  def modulate(x: Number): Number = x.rep match {
    case Radian | Euler => // CONSIDER why Euler? (#240)
      // CONSIDER using rep.modulate(...) (#240)
      prepare(x.transformMonadic(x.rep)(MonadicOperationModulate(-1, 1, inclusive = true, x.rep == Radian)))
    case _ =>
      x
  }

  /**
    * Prepares a valid Number based on the provided optional input.
    *
    * @param no An optional Number that may or may not be defined.
    * @return The provided Number if it exists, otherwise a default Number instance.
    */
  def prepare(no: Option[Number]): Number =
    no.getOrElse(Number())

  /**
    * Computes the square root of the given integer value.
    *
    * @param x The integer value for which the square root is to be computed.
    * @return A Number representing the square root of the input value.
    */
  def √(x: Int): Number = x.sqrt

  /**
    * Calculates the arctangent (atan) of the given number with a specified sign.
    * This method performs recursive computation based on the representation type of the input number.
    *
    * @param number The input number for which to calculate the arctangent.
    * @param sign   The sign modifier that affects the outcome of the arctangent calculation.
    * @return A `Number` representing the computed arctangent in radians. If the input number's representation is not supported or valid, the method may throw an exception.
    */
  @tailrec
  private def doAtan(x: Number, y: Number): Number = {
    val ratio = y doDivide x
    val xSign = x.signum
    val ySign = y.signum

    ratio.rep match {
      case PureNumber =>
        prepareWithSpecialize(ratio.transformMonadic(Radian)(MonadicOperationAtan(xSign, ySign))).modulate

      case SquareRoot =>
        val ry = ratio.toNominalRational map (_.abs) match {
          case Some(Rational(Rational.bigThree, Rational.bigOne)) =>
            Success(Rational(1, 3)) // √3 → π/3
          case Some(Rational(Rational.bigOne, Rational.bigThree)) =>
            Success(Rational(1, 6)) // 1/√3 → π/6
          case None =>
            Failure(CoreException("input to atan is not rational"))
          case _ =>
            Failure(CoreException("rational is not matched"))
        }

        (for {
          flip <- ratio.toNominalRational.map(_.signum < 0)
          z <- MonadicOperationAtan(xSign, ySign).modulateAngle(ry, flip).toOption
        } yield z) match {
          case Some(r) =>
            Number(r, Radian)
          case None =>
            doAtan(ratio.scale(PureNumber), Number.one)
        }

      case _ =>
        throw CoreException(s"atan: representation not matched: ${ratio.rep}")
    }
  }

  /**
    * Following are the definitions required by Numeric[Number]
    */
  trait NumberIsNumeric extends Numeric[Number] with NumberIsOrdering {
    /**
      * Adds two `Number` instances and returns their sum.
      *
      * @param x the first `Number` to be added
      * @param y the second `Number` to be added
      * @return the result of adding `x` and `y` as a `Number`
      */
    def plus(x: Number, y: Number): Number =
      GeneralNumber.plus(x, y)

    /**
      * Subtracts the second number from the first number.
      *
      * @param x the number from which the second number will be subtracted
      * @param y the number to be subtracted from the first number
      * @return the result of subtracting y from x
      */
    def minus(x: Number, y: Number): Number =
      GeneralNumber.plus(x, negate(y))

    /**
      * Negates the given `Number` instance.
      *
      * @param x the `Number` to be negated
      * @return a new `Number` that is the negation of the input `Number`
      */
    def negate(x: Number): Number =
      Number.negate(x)

    /**
      * Multiplies two `Number` values and returns the result.
      *
      * @param x the first `Number` operand
      * @param y the second `Number` operand
      * @return the product of the two given `Number` values
      */
    def times(x: Number, y: Number): Number =
      GeneralNumber.times(x, y)

    /**
      * Creates a `Number` instance from the given integer value.
      *
      * @param x the integer value to be converted to a `Number`
      * @return a `Number` representing the given integer value
      */
    def fromInt(x: Int): Number = Number(x)

    /**
      * Parses the given string representation of a number and attempts to convert it into an Option of `Number`.
      *
      * @param str the string to be parsed as a potential representation of a `Number`
      * @return an `Option` containing the parsed `Number` if conversion is successful, or `None` if parsing fails
      */
    def parseString(str: String): Option[Number] =
      parse(str).toOption

    /**
      * Converts a given `Number` instance to an `Int`.
      *
      * @param x the `Number` to be converted to an `Int`
      * @return the integer representation of the given `Number`
      */
    def toInt(x: Number): Int =
      toLong(x).toInt

    /**
      * Converts the given `Number` instance to a `Long` representation.
      * If the number is a `GeneralNumber` and contains a rational value, the rational is converted to a `Long`.
      * If the rational is absent but a double value is present, it rounds the double to the closest `Long`.
      * Throws an exception if neither a rational nor a valid double representation can be derived.
      *
      * @param x the number to be converted to a `Long`
      * @return the `Long` representation of the given number
      * @note Throws CoreException if the conversion is not possible
      */
    def toLong(x: Number): Long = x match {
      case z: GeneralNumber =>
        z.maybeNominalRational match {
          case Some(r) if r.maybeLong.isDefined =>
            r.toLong
          case _ =>
            x.maybeNominalDouble match {
              case Some(z) =>
                Math.round(z)
              case None =>
                throw CoreException("toLong: this is invalid")
            }
        }
    }

    /**
      * Converts the given `Number` instance to a `Double`.
      *
      * @param x the `Number` instance to be converted to a `Double`
      * @return the `Double` representation of the input `Number`
      * @note Throws CoreException if the `Number` instance cannot be converted to a `Double`
      */
    def toDouble(x: Number): Double = x.maybeNominalDouble match {
      case Some(y) =>
        y
      case None =>
        throw CoreException("toDouble: this is invalid")
    }

    /**
      * Converts a given Number to a Float value by first converting it to a Double and then to a Float.
      *
      * @param x the Number to be converted to a Float
      * @return the Float representation of the given Number
      */
    def toFloat(x: Number): Float = toDouble(x).toFloat
  }

  /**
    * Following are the definitions required by Fractional[Number]
    */
  trait NumberIsFractional extends Fractional[Number] with NumberIsNumeric {
    /**
      * Divides one Number by another Number.
      *
      * @param x the numerator, represented as a Number
      * @param y the denominator, represented as a Number, which must be invertible
      * @return the result of dividing x by y, represented as a Number
      */
    def div(x: Number, y: Number): Number =
      GeneralNumber.times(x, y getInverse)
  }

  /**
    * Converts a scalar number to a root representation by applying a power function
    * and associating it with a given representation.
    *
    * @param n      the scalar number to be converted
    * @param rep    the representation to associate with the result
    * @param f      the exponent to be applied during conversion
    */
  private def convertScalarToRoot(n: Number, rep: Representation, f: Double) =
    n.doPower(ExactNumber(Value.fromDouble(Some(f)), PureNumber)).make(rep)

  /**
    * Converts the root representation of a number into its natural logarithm, scaled by a given factor.
    *
    * @param n      the number to be converted, containing a possible double value
    * @param rep    a representation used during the conversion process
    * @param f      a scaling factor for adjusting the natural logarithm
    */
  private def convertRootToNatLog(n: Number, rep: Representation, f: Double) = {
    val yo = for (x <- n.maybeNominalDouble; z = math.log(x)) yield z / f
    n.make(Value.fromDouble(yo), rep).specialize
  }
}
