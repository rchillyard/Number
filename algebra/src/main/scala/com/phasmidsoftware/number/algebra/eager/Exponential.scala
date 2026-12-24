/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import algebra.CommutativeMonoid
import cats.implicits.catsSyntaxEq
import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager.Exponential.ExponentialIsCommutativeMonoid
import com.phasmidsoftware.number.algebra.util.{AlgebraException, LatexRenderer}
import com.phasmidsoftware.number.algebra.util.LatexRenderer.latexE
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core.inner
import com.phasmidsoftware.number.core.inner.{PureNumber, Rational, Representation}
import com.phasmidsoftware.number.core.inner.Notation.sELatin
import com.phasmidsoftware.number.core.inner.{Fuzziness, WithFuzziness}
import org.slf4j.{Logger, LoggerFactory}

import scala.reflect.ClassTag
import scala.util.Try

/**
  * Represents an abstract exponential number.
  *
  * For example, for an `Exponential` object whose effective value is `e` (2.718...),
  * then the member: `number` should be 1, that's to say ln(e).
  *
  * The `Exponential` class defines properties and operations related to values
  * that are represented internally as logarithmic values.
  *
  * There are subtypes: NaturalExponential and BinaryExponential.
  * We probably don't need DecimalExponential because we have BigDecimal as an alternative.
  *
  * @constructor Creates a new instance of `Exponential` with the specified value.
  * @param number the numerical value defined as the logarithm of this.
  */
abstract class Exponential(val number: Number) extends Transformed with CanAdd[Exponential]:

  /**
    * Returns the base of the exponentiation, viz. `e` for NaturalExponential and `2` for BinaryExponential
    * In general, this value will not be exact (particularly in the case of NaturalExponential).
    *
    * @return the base of type `Number`
    */
  def base: Number

  /**
    * Computes an Exponential instance based on the input number.
    *
    * @param x the number to transform, of type `Number`
    * @return a new `Exponential` instance representing the transformed value
    */
  def unit(x: Number): Exponential

  /**
    * This yields the scale function for this Functional.
    *
    * @return a function to transform the nominal value into the actual value as it would appear in a PureNumber context.
    */
  val scaleFunction: Double => Double =
    x => math.pow(base.toDouble, x)
  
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
  val derivativeFunction: Double => Double =
    x => math.log(base.toDouble) * scaleFunction(x)

  /**
    * Defines a transformation that transforms a `Structure` instance into a corresponding `Scalar` value.
    *
    * The transformation defines how a `Structure` is interpreted or converted in the context of `Scalar`.
    *
    * @return a transformation that maps a `Structure` object to a `Scalar` result
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the input is not a Real number.
    */
  def transformation[T: ClassTag]: Option[T] =
    if (summon[ClassTag[T]].runtimeClass == classOf[Real]) {
      val result: Real =
        number match {
          case IsUnity(_) =>
            Real(base.toDouble)
          case RationalNumber(Rational.infinity, _) =>
            Real.∞
          case q: Q =>
            Real(scaleFunction(q.toDouble))
          case Real(_, _) =>
            toReal
          case _ =>
            throw AlgebraException(s"NaturalExponential.transformation: $number not supported")
        }
      Some(result.asInstanceOf[T])
    }
    else
      None

  /**
    * Retrieves an optional fuzziness value associated with this instance.
    *
    * The fuzziness value, if present, provides information about the level of uncertainty
    * or imprecision, modeled as a `Fuzziness[Double]`.
    *
    * @return an `Option` containing the `Fuzziness[Double]` value if defined, or `None` if no fuzziness is specified.
    */
  def fuzz: Option[Fuzziness[Double]] =
    Eager(number.toField.exp) match {
      case fuzzy: WithFuzziness =>
        fuzzy.fuzz
      case _ =>
        // NOTE no fuzz is the answer, not a failure: an exact result such as e^0 has none (#544),
        // as for InversePower.fuzz (#548).
        None
    }

  /**
    * Compares this `Exponential` instance with another `Functional` instance.
    *
    * This method compares the `number` values of the current `Exponential` instance
    * and the specified `Exponential` instance using their natural order.
    *
    * NOTE do not promote this into `Transformed` as this applies only to Transformed elements
    * that do not involve another variable.
    *
    * @param that the `Exponential` instance to compare with the current instance
    * @return an integer value:
    *         - a negative value if this `Exponential` is less than `that`
    *         - zero if this `Exponential` is equal to `that`
    *         - a positive value if this `Exponential` is greater than `that`
    */
  def compare(that: Functional): Int =
    number.compare(that.number) * derivativeFunction(number.toDouble).sign.toInt

  /**
    * Normalizes this `Valuable` to its simplest equivalent form.
    * This may change the type (e.g., RationalNumber → WholeNumber, Complex(5,0) → WholeNumber(5)).
    *
    * For Expression types, this will attempt to simplify and materialize if the result is exact.
    * For Eager types, this will reduce to the simplest type representation.
    *
    * @return the simplest `Valuable` representation of this value
    */
  lazy val normalize: Eager = number.normalize match {
    case WholeNumber(0)   => WholeNumber.one
    case x if x == number => this
    case x: Number        => unit(x)
  }

  /**
    * Converts the current number to a representation of the specified type `T`, if possible.
    *
    * This method attempts to convert the number to a type `T` that has implicit evidence
    * of `Ordering`. If the conversion is successful, it returns an `Option` containing the
    * resulting typed value. If the conversion is not valid or not possible for the given
    * type `T`, it returns `None`.
    *
    * @return an `Option` containing the converted value of type `T` if successful, or `None` if the conversion is not possible.
    */
  def convert[T <: Structure : ClassTag](t: T): Option[T] = t match {
    case x if x.getClass == this.getClass =>
      Some(this.asInstanceOf[T])
    case _: Real =>
      transformation
    case _ =>
      None
  }

  /**
    * Determines if the current number is equal to zero.
    *
    * @return true if the number is zero, false otherwise
    */
  def isZero: Boolean = false

  /**
    * Determines whether this object represents unity.
    *
    * @return true if the object represents unity, false otherwise
    */
  def isUnity: Boolean = number.isZero

  /**
    * Determines the sign of the scalar value represented by this instance.
    * Returns an integer indicating whether the value is positive, negative, or zero.
    *
    * The value is a positive base raised to a real exponent, so it is positive, unless the exponent
    * is -∞, when it is zero.
    *
    * NOTE until #939 this was the sign of the exponent, as a Logarithm's signum rightly is: so e^-1
    * gave -1 and e^0 gave 0, and a fuzzy exponent threw, since compareExact needs exact operands.
    *
    * @return 1 if the value is positive, -1 if the value is negative, and 0 if the value is zero
    */
  def signum: Int = if (number.maybeDouble.contains(Double.NegativeInfinity)) 0 else 1

  /**
    * Method to determine if this Structure object is exact.
    * For instance, `Number.pi` is exact, although if you converted it into a PureNumber, it would no longer be exact.
    *
    * @return true if this Structure object is exact in the context of No representation, else false.
    */
  def isExact: Boolean = number.isExact

  /**
    * Checks for structural equality between this `Eager` instance and the specified `Eager` instance.
    * The method is overridden to provide specific equivalence logic for `NaturalExponential`.
    * For other cases, it delegates to the superclass implementation.
    *
    * @param that the `Eager` instance to compare with this instance
    * @return a `Try[Boolean]` indicating whether the two instances are equivalent
    */
  override def eqv(that: Eager): Try[Boolean] = (this, that) match {
    case (a: NaturalExponential, b: NaturalExponential) =>
      a.exponent.eqv(b.exponent)
    case _ =>
      super.eqv(that)
  }

  /**
    * Compares the current `Exponential` instance with another `Eager` instance using a fuzzy equivalence strategy.
    * This method considers two values to be "fuzzy equivalent" if their difference falls within a specified precision margin.
    * The method handles cases where the `Eager` instance belongs to different subtypes such as `NaturalExponential` or `Structure`,
    * applying transformations and delegating to subtype-specific implementations as needed.
    *
    * @param confidence the precision margin within which the two instances are considered equal, of type `Double`
    * @param that the `Eager` instance to compare with the current instance
    * @return a `Try[Boolean]` indicating whether the two instances are fuzzy equivalent
    */
  override def fuzzyEqv(confidence: Double)(that: Eager): Try[Boolean] = (this, that) match {
    case (a: NaturalExponential, b: NaturalExponential) =>
      a.exponent.fuzzyEqv(confidence)(b.exponent)
    case (a: NaturalExponential, b: Structure) =>
      for {
        aReal <- FP.recoverAsTry(a.transformation[Real])(AlgebraException(s"Cannot transform $a to Real"))
        result <- aReal.fuzzyEqv(confidence)(b)
      } yield result
    case _ =>
      super.fuzzyEqv(confidence)(that)
  }

  /**
    * Computes the additive inverse of the current `Exponential` instance.
    *
    * This method negates the current Exponential, returning a new `Exponential` instance
    * with the opposite value, relative to `Exponential.zero`.
    *
    * @return a new `Exponential` instance representing the additive inverse of the current Exponential.
    */
  def unary_- : Exponential = // TODO Issue #929
    throw new UnsupportedOperationException("Exponential.unary_-")

  /**
    * Adds the specified `Exponential` to the current `Exponential` instance. NOTE Issue #929
    * This method combines the current Exponential with the provided Exponential
    * by adding their respective values, returning a new `Exponential` instance
    * representing the sum.
    *
    * @param a the `Exponential` to be added to the current `Exponential`
    * @return a new `Exponential` representing the sum of the current `Exponential` and the specified `Exponential`
    */
  def +(a: Exponential): Exponential = ExponentialIsCommutativeMonoid.combine(this, a)

  /**
    * Renders the base of this logarithm as a string representation for presentation,
    * including the prefix "^" as appropriate.
    *
    * @return the rendered string representation of the base
    */
  private[eager] def renderNumber: String =
    if number.normalize == WholeNumber.one
    then ""
    else s"^${number.normalize.render}"

/**
  * A case class representing a Exponential. This class implements the `Additive` and `Radians` traits,
  * allowing operations such as addition, subtraction, and various type conversions.
  *
  * Exponential does not support ordering or comparison.
  *
  * An example of the use of this class is as in this definition of Euler's number:
  * {{{
  *   val e: Eager = NaturalExponential(WholeNumber.one)
  * }}}
  *
  * @param x the value of the Exponential of this instance.
  */
case class NaturalExponential(exponent: Number)(val maybeName: Option[String] = None) extends Exponential(exponent) {

  /**
    * Returns the base of this exponential, viz. `e`.
    *
    * @return the base of type `Number`
    */
  val base: Number = Real(math.E)

  /**
    * Represents the additive identity element for the type `T`.
    *
    * The additive identity, commonly referred to as "zero," is the element in an
    * additive algebraic structure that, when added to any element of the structure,
    * results in the same element. For any element `value`, `value + zero` and `zero + value` should
    * equal `value`.
    */
  lazy val zero: Exponential = NaturalExponential(WholeNumber.zero)(Some("1"))

  /**
    * Returns a new instance of `Structure` that is the negation of the current instance.
    * CONSIDER sorting out the use of CanNegate so that we can extend that for Structure. (#497)
    *
    * @return a `Structure` representing the negation of this instance
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the input is not a Real number.
    */
  lazy val negate: Structure = throw AlgebraException(s"NaturalExponential.negate: not supported")

  /**
    * Compares the current `Exponential` instance with another `Number` to determine their exact order.
    *
    * If the provided `Number` is a `Exponential`, this method compares their underlying radian values.
    * If the provided `Number` is not a `Exponential`, the comparison cannot be performed, and `None` is returned.
    *
    * @param that the `Number` instance to compare with the current `Exponential` instance
    * @return an `Option[Int]`, where `Some(-1)` indicates that the current `Exponential` is less than the provided `Exponential`,
    *         `Some(0)` indicates that both Logarithms are equal, `Some(1)` indicates that the current `Exponential` is greater,
    *         and `None` is returned if the comparison cannot be made
    */
  def compareExact(that: Structure): Option[Int] = that match {
    case NaturalExponential(r)  => Some(exponent.compare(r))
    case _                      => None
  }

  /**
    * Constructs a natural logarithm (`NaturalExponential`) from the given `Number`.
    *
    * This method creates a `Exponential` instance by interpreting
    * the input `Number` as the argument for the natural logarithm representation.
    *
    * @param x the `Number` value to be used in generating the `Exponential`
    * @return a `Exponential` instance representing the natural logarithm of the input `Number`
    */
  def unit(x: Number): Exponential = NaturalExponential(x)

  /**
    * Renders this `Exponential` instance as a string representation of value in terms of π.
    *
    * The method formats the radius equivalent to π, omitting the numeric coefficient if it is 1.
    *
    * @return a string representation of the `Exponential` in terms of π
    */
  lazy val render: String = maybeName getOrElse {
    // NOTE an exact exponent is written as core writes a NatLog number: "e²", "√e", "e∧-1" (#906). It was "e^2".
    val maybePower: Option[String] = exponent match {
      case q: Q if q.isExact =>
        inner.NatLog.asPower(inner.Value.fromRational(q.toRational))
      case _ =>
        None
    }
    maybePower getOrElse {
      val numberStr = exponent.render
      sELatin + (if (numberStr == "1") "" else s"^$numberStr")
    }
  }

  /**
    * Computes the potential representation associated with this instance.
    *
    * @return an `Option` containing a `Representation` if available, otherwise `None`
    */
  def maybeRep(context: Context): Option[Representation] =
    Option.when(context.repQualifies(inner.NatLog))(inner.NatLog)
}

/**
  * Represents a binary exponential number structure, extending the `Exponential` class
  * with operations and transformations specifically relevant to base-2 exponential numbers.
  *
  * This class provides methods to manipulate and interact with the exponential representation,
  * including rendering, comparison, construction of new instances, and providing structural properties.
  *
  * @param exponent  the exponent value for the binary exponential
  * @param maybeName an optional name or label for the instance
  */
case class BinaryExponential(exponent: Number)(val maybeName: Option[String] = None) extends Exponential(exponent) {

  /**
    * Returns the base of this logarithm, viz. `e`.
    *
    * @return the base of type `Number`
    */
  val base: Number = WholeNumber.two

  /**
    * Represents the additive identity element for the type `T`.
    *
    * The additive identity, commonly referred to as "zero," is the element in an
    * additive algebraic structure that, when added to any element of the structure,
    * results in the same element. For any element `value`, `value + zero` and `zero + value` should
    * equal `value`.
    */
  lazy val zero: Exponential = NaturalExponential(WholeNumber.zero)

  /**
    * Returns a new instance of `Structure` that is the negation of the current instance.
    * CONSIDER sorting out the use of CanNegate so that we can extend that for Structure. (#497)
    * TODO sort this out. (#497)
    *
    * @return a `Structure` representing the negation of this instance
    */
  lazy val negate: Structure = 
    throw AlgebraException(s"BinaryExponential.negate: not supported")

  /**
    * Compares the current `Exponential` instance with another `Number` to determine their exact order.
    *
    * If the provided `Number` is a `Exponential`, this method compares their underlying radian values.
    * If the provided `Number` is not a `Exponential`, the comparison cannot be performed, and `None` is returned.
    *
    * @param that the `Number` instance to compare with the current `Exponential` instance
    * @return an `Option[Int]`, where `Some(-1)` indicates that the current `Exponential` is less than the provided `Exponential`,
    *         `Some(0)` indicates that both Logarithms are equal, `Some(1)` indicates that the current `Exponential` is greater,
    *         and `None` is returned if the comparison cannot be made
    */
  def compareExact(that: Structure): Option[Int] = that match {
    case BinaryExponential(r) => Some(exponent.compare(r))
    case _                    => None
  }

  /**
    * Constructs a natural logarithm (`NaturalExponential`) from the given `Number`.
    *
    * This method creates a `Exponential` instance by interpreting
    * the input `Number` as the argument for the natural logarithm representation.
    *
    * @param x the `Number` value to be used in generating the `Exponential`
    * @return a `Exponential` instance representing the natural logarithm of the input `Number`
    */
  def unit(x: Number): Exponential = BinaryExponential(x)

  /**
    * Renders this `Exponential` instance as a string representation of value in terms of π.
    *
    * The method formats the radius equivalent to π, omitting the numeric coefficient if it is 1.
    *
    * @return a string representation of the `Exponential` in terms of π
    */
  lazy val render: String = maybeName getOrElse {
    val numberStr = exponent.render
    "2" + (if (numberStr == "1") "" else s"^$numberStr")
  }

  /**
    * Computes the potential representation associated with this instance.
    *
    * @return an `Option` containing a `Representation` if available, otherwise `None`
    */
  def maybeRep(context: Context): Option[Representation] = Some(PureNumber)
}

/**
  * Represents a binary exponential number structure, which provides
  * specialized operations and transformations for exponential numbers.
  */
object BinaryExponential {
  /**
    * Creates an instance of Exponential based on the given number input.
    *
    * @param x the input number used to initialize the exponential value
    * @return a new Exponential instance constructed using the provided input
    */
  def apply(x: Number): Exponential = new BinaryExponential(x)()
}
/**
  * The `Exponential` companion object contains utility methods, predefined constants, and
  * typeclass instances for working with Logarithms. Logarithms are represented using
  * rational numbers and comply with the algebraic structure of a commutative group.
  */
object Exponential {

  import org.slf4j.{Logger, LoggerFactory}

  import scala.util.Try

  val logger: Logger = LoggerFactory.getLogger(getClass)

  given DyadicOperator[Exponential] = new DyadicOperator[Exponential] {
    def op[B <: Exponential, Z](f: (Exponential, B) => Try[Z])(x: Exponential, y: B): Try[Z] = (x, y) match {
      case (a: NaturalExponential, b: NaturalExponential) =>
        summon[DyadicOperator[NaturalExponential]].op(f)(a, b)
      case (a, b) =>
        f(a, b)
    }
  }

  given Eq[Exponential] = Eq.instance {
    (x, y) =>
      summon[DyadicOperator[Exponential]].op((x: Eager, y: Eager) => x.eqv(y))(x, y).getOrElse(false)
  }

  given FuzzyEq[Exponential] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || x.fuzzyEqv(p)(y).getOrElse(false)
  }

  // NOTE `showLogarithm` was here until #755, and `given Show[NaturalExponential]` in that
  // companion below. Both came from `Renderable`'s rule and both now come from its companion.

  // In Exponential companion object
  implicit val latexRenderer: LatexRenderer[Exponential] = LatexRenderer.instance {
    // NOTE an exponent is braced, as LaTeX needs for any but one character: e² was \mathrm{e}^2 (#906).
    case log: NaturalExponential if log.exponent.normalize == WholeNumber.one => latexE
    case log: NaturalExponential => s"$latexE^{${summon[LatexRenderer[Eager]].toLatex(log.exponent)}}"
    case log => s"${log.base.render}${log.renderNumber}"
  }

  /**
    * Provides an implicit implementation of a commutative group for the `Exponential` type, supporting
    * group operations such as identity, combination, and inversion.
    *
    * This allows `Exponential` objects to adhere to the algebraic structure of a commutative group, where
    * the `combine` operation is associative and commutative, an identity element exists, and
    * each element has an additive inverse.
    */
  implicit object ExponentialIsCommutativeMonoid extends CommutativeMonoid[Exponential] {
    /**
      * Provides the identity element for the `Exponential` group, representing a Exponential of zero value.
      *
      * @return a `Exponential` instance with zero value, acting as the identity element in the group structure.
      */
    lazy val empty: Exponential = NaturalExponential(WholeNumber.zero)

    /**
      * Combines two `Exponential` instances by adding their respective value.
      * NOTE that this is the equivalent of multiplying the corresponding (exponential) values.
      * This method is associative and commutative, meaning that the order of the arguments does not matter.
      * The identity element is the zero value, which is the neutral element for the addition operation.
      *
      * @param x the first `Exponential` to combine
      * @param y the second `Exponential` to combine
      * NOTE across bases, the binary one is rebased: 2^y is e^(y ln 2), so e^x combined with 2^y is
      * e^(x + y ln 2), whose exponent is fuzzy because ln 2 is. This used to throw (#945).
      *
      * @return a new `Exponential` representing the sum of the value of the two provided `Exponential` instances
      */
    def combine(x: Exponential, y: Exponential): Exponential = (x, y) match {
      case (a: NaturalExponential, b: NaturalExponential) =>
        NaturalExponential(a.exponent + b.exponent) // Add exponents directly
      case (a: BinaryExponential, b: BinaryExponential) =>
        BinaryExponential(a.exponent + b.exponent)
      case (a: NaturalExponential, b: BinaryExponential) =>
        NaturalExponential(a.exponent + b.exponent * Real(math.log(2)))
      case (a: BinaryExponential, b: NaturalExponential) =>
        combine(b, a)
      case _ =>
        throw AlgebraException(s"Exponential.combine: $x, $y")
    }
  }
}

/**
  * Companion object for the `NaturalExponential` class, providing predefined constants and utility methods.
  *
  * The object contains common values associated with natural logarithmic operations
  * and other relevant constants that can be used with `Exponential` instances.
  */
object NaturalExponential {

  def apply(x: Number): NaturalExponential = new NaturalExponential(x)()

  val logger: Logger = LoggerFactory.getLogger(getClass)

  given DyadicOperator[NaturalExponential] = new DyadicOperator[NaturalExponential] {
    def op[B <: NaturalExponential, Z](f: (NaturalExponential, B) => Try[Z])(x: NaturalExponential, y: B): Try[Z] = f(x, y)
  }

  given Eq[NaturalExponential] = Eq.instance {
    (x, y) =>
      summon[DyadicOperator[NaturalExponential]].op((x: Eager, y: Eager) => x.eqv(y))(x, y).getOrElse(false)
  }

  given FuzzyEq[NaturalExponential] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || x.fuzzyEqv(p)(y).getOrElse(false)
  }

  /**
    * Represents the zero value of the `Exponential` class.
    *
    * This is a predefined constant that corresponds to a `Exponential` of zero value.
    * It is used as the additive identity in operations involving Logarithms.
    */
  val one: Exponential = NaturalExponential(WholeNumber.zero)(Some("1"))

  /**
    * Represents the natural logarithmic base `e` as a `Exponential` instance.
    *
    * The value corresponds to the natural logarithm of one in terms of base `e`,
    * often used as a mathematical constant in logarithmic and exponential calculations.
    */
  val e: Exponential = NaturalExponential(WholeNumber.one)(Some(sELatin))
}
