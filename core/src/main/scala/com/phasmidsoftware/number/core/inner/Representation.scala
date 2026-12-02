/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Operations.doComposeValueDyadic
import com.phasmidsoftware.number.core.inner.Rational.{cubeRoots, squareRoots, toIntOption}
import com.phasmidsoftware.number.core.inner.Representation.{composeDyadic, sPercent}
import com.phasmidsoftware.number.core.inner.Value.{fromDouble, scaleDouble, valueToString}
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.misc.FP.*
import com.phasmidsoftware.number.core.numerical.{Field, Fuzziness, Number, Real}

import scala.annotation.unused
import scala.util.*

/**
  * A Representation says how the nominal value of a number is to be interpreted:
  * as a plain number, a multiple of π, a logarithm, a root, and so on.
  * It is used for evaluations, conversions, and rendering in a specific context.
  *
  * NOTE this trait was called Factor before version 1.11.0 (Factor is now a deprecated alias).
  *
  * CONSIDER defining an imaginary (or Complex) subclass of Representation. (#232)
  *
  * This trait serves as a foundation for different kinds of representations and provides functionality such as:
  * - Determining whether the representation is additive.
  * - Checking if the representation meets certain conditions within a specific context.
  * - Performing conversions of values between compatible representations.
  * - Rendering values in the context of the representation.
  */
sealed trait Representation {
  /**
    * A value which can be used to convert a value associated with this Representation to a different Representation.
    * CONSIDER redefining this as a Number (which could be exact or fuzzy). (#229)
    */
  val value: Double

  /**
    * Determines whether the current scalar can be exactly converted to a PureNumber.
    *
    * @return true if the scalar represents an exact value; false otherwise.
    */
  def isExact: Boolean

  /**
    * Determines whether the current representation can be augmented by the given representation.
    * CONSIDER do we need this method now that we have add(x, y, this)? (#228)
    *
    * @param rep the representation to be checked for compatibility with addition.
    * @return true if the representations can be added; false otherwise.
    */
  def canAdd(rep: Representation): Boolean =
    rep == this

  /**
    * Determines whether the current representation can be multiplied by the given representation.
    * CONSIDER do we need this method now that we have multiply(x, y, this)? (#228)
    *
    * @param rep the representation to be checked for compatibility with multiplication.
    * @return true if the representations can be multiplied; false otherwise.
    */
  def canMultiply(rep: Representation): Boolean

  /**
    * Modulates the given value according to the context or rules defined by this representation.
    *
    * @param v the value to be modulated
    * @return the modulated value
    */
  def modulate(v: Value): Value

  /**
    * Determines whether `this` representation can be raised by the given representation `rep`.
    * CONSIDER do we need this method now that we have raise(x, y, this)? (#228)
    *
    * @param rep the representation to be checked for compatibility with raising to a power.
    * @return true if the representations can be powered; false otherwise.
    */
  def canRaise(rep: Representation, @unused exponent: Field): Boolean = rep match {
    case PureNumber =>
      true
    case Radian =>
      this == PureNumber // CONSIDER CHECK this (#389)
    case NatLog =>
      this == PureNumber // CONSIDER CHECK this (#389)
    case _ =>
      false
  }

  /**
    * Determines if the current representation operates additively.
    *
    * CONSIDER rewriting in terms of canAdd (#230)
    *
    * @return true if the representation is additive; false otherwise.
    */
  def isAdditive: Boolean

  /**
    * Determines if the current representation satisfies certain conditions within the given context.
    *
    * @param context the context in which the representation is evaluated.
    * @return a Boolean indicating whether the representation satisfies the specified conditions in the given context.
    */
  def isA(context: CoreContext): Boolean

  /**
    * Convert a value x from this representation to rep if possible, using the simplest possible mechanism.
    * If the representations are incompatible, then None will be returned.
    *
    * NOTE: only Scalar<->Scalar, NthRoot<->NthRoot or Logarithmic<->Logarithmic conversions can be effected.
    *
    * @param v the value to be converted.
    * @param rep the representation of the result.
    * @return an optional Value which, given representation rep, represents the same quantity as v given this.
    */
  def convert(v: Value, rep: Representation): Option[Value]

  /**
    * Determines whether given `value` with this `Representation` can be rendered exactly.
    *
    * @return true if this `Representation` can be rendered exactly; false otherwise.
    */
  def canShow(value: Value): Boolean

  /**
    * Method to render a Value in the context of this Representation.
    *
    * @param x the Value.
    * @return a String.
    */
  def render(x: Value): String =
    render(valueToString(x, skipOne = false))

  /**
    * Method to render a Value (which has already been converted to a String) in the context of this Representation.
    *
    * @param v a String representing the Value.
    * @return a String.
    */
  def render(v: String): String

  // CONSIDER adding the following methods for exact arithmetic, (#278)
  // or possibly with an additional member in the result defining any additional fuzz.

  /**
    * Computes the negation of the given value `x` within the context of this representation.
    *
    * @param x the value to negate
    * @return an optional `ProtoNumber` representing the negated value, or `None` if the operation is not valid
    */
  def negate(x: Value): Option[ProtoNumber]

  /**
    * Computes the multiplicative inverse of the given value if it exists.
    *
    * @param x the value to be inverted
    * @return an optional `ProtoNumber` representing the inverse of `x`,
    *         or `None` if the inverse cannot be computed
    */
  def invert(x: Value): Option[ProtoNumber]

  /**
    * Attempts to add two values together (each based on `this Representation`) and computes an appropriate representation for the result.
    *
    * @param x        the first value
    * @param y        the addend
    * @param rep      the representation associated with y
    * @param negative true if the y value has negative sense (this is relevant for some representations such as SquareRoot).
    * @return an optional tuple containing the resultant value and its representation
    */
  def add(x: Value, y: Value, rep: Representation, negative: Boolean = false): Option[ProtoNumber]

  /**
    * Multiplies two values together and computes an appropriate representation for the result.
    *
    * @param x the first value
    * @param y the multiplicand
    * @param rep the representation associated with y
    * @return an optional tuple containing the resultant value and its representation
    */
  def multiply(x: Value, y: Value, rep: Representation): Option[ProtoNumber]

  /**
    * Raises x to the power of y and compute an appropriate representation for the result.
    * NOTE: for now, we only allow raising to a power of a PureNumber.
    * TODO: enable powers of Radian representation. (#231)
    *
    * @param x the first value
    * @param y the power
    * @param rep the representation associated with y
    * @return an optional tuple containing the resultant value and its representation
    */
  def raise(x: Value, y: Value, rep: Representation): Option[ProtoNumber] =
    (this, rep) match {
      case (_, PureNumber) =>
        clean(doRaiseByPureNumber(x, y))
      case (_, Log2) =>
        for {
          z <- Log2.asPureValue(y)
          q <- clean(doRaiseByPureNumber(x, z))
        } yield q
      case (PureNumber, _) =>
        rep.raise(y, x, this)
      case _ =>
        None
    }

  /**
    * Cleans a given optional ProtoNumber by potentially simplifying its root quantities
    * based on specific conditions and returning the modified result.
    *
    * @param po an optional ProtoNumber that may be simplified
    * @return an optional ProtoNumber, simplified if applicable, or `None` if input is `None`
    */
  def clean(po: Option[ProtoNumber]): Option[ProtoNumber] =
    po match {
      case Some(p@(v, f, zo)) =>
        // ASIDE simplify root quantities
        f match {
          case AnyRoot(k) if k == Rational.one =>
            Some((v, PureNumber, zo))
          case r@InversePower(k) if (k / 2).isInteger =>
            r.simplifyRoot(p, v, k, 2)
          case _ =>
            Some(p)
        }
      case None => None
    }


  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  def doRaiseByPureNumber(x: Value, y: Value): Option[ProtoNumber]
}

/**
  * Trait to define a Representation which is a scalar (something that can be scaled by a pure number).
  */
sealed trait Scalar extends Representation {
  /**
    * Determines whether given `value` with this `Representation` can be rendered exactly.
    *
    * @return true (value is ignored).
    */
  def canShow(value: Value): Boolean = true

  /**
    * Determines whether the current representation can be multiplied by the given representation.
    *
    * @param rep the representation to be checked for compatibility with multiplication.
    * @return true if the representations can be multiplied; false otherwise.
    */
  def canMultiply(rep: Representation): Boolean = rep match {
    case _: Scalar =>
      true
    case _ =>
      false
  }

  /**
    * Determines if the current representation operates additively.
    *
    * @return true if the representation is additive; false otherwise.
    */
  lazy val isAdditive: Boolean = true

  /**
    * Determines if the current representation satisfies certain conditions within the given context.
    *
    * @param context the context in which the representation is evaluated.
    * @return a Boolean indicating whether the representation satisfies the specified conditions in the given context.
    */
  def isA(context: CoreContext): Boolean =
    context.repQualifies(this)

  /**
    * Convert a value x from this representation to rep if possible, using simple scaling.
    * Result is defined only if rep is a Scalar.
    *
    * @param v the value to be converted.
    * @param rep the representation of the result.
    * @return a Try of Value which, given representation rep, represents the same quantity as x given this.
    */
  def convert(v: Value, rep: Representation): Option[Value] = rep match {
    case Scalar(z) =>
      Some(fromDouble(Value.maybeDouble(v) map (x => scaleDouble(x, this.value, z))))
    case _ =>
      None
  }

  /**
    * This doesn't seem to be invoked and looks wrong anyway.
    *
    *
    * @param x the value to negate
    * @return an optional `ProtoNumber` representing the negated value, or `None` if the operation is not valid
    */
  def negate(x: Value): Option[ProtoNumber] =
    for {v <- Operations.doTransformValueMonadic(x)(MonadicOperationNegate.functions)} yield (v, this, None)

  /**
    * Adds two values together, applying the specified representation, to compute a resultant value and representation.
    *
    * TODO handle the negative cases properly (#231)
    *
    * @param x        the first value to be added
    * @param y        the second value (addend) to be added
    * @param rep      the representation associated with the operation
    * @param negative NOTE ignored.
    * @return an optional tuple containing the resultant value, its representation, and optional fuzziness,
    *         or None if the operation cannot be performed under the given representation
    */
  def add(x: Value, y: Value, rep: Representation, negative: Boolean): Option[ProtoNumber] =
    (this, rep) match {
      case (_: PureNumber.type, _: PureNumber.type) =>
        for {
          v <- Representation.composeDyadic(x, y)(DyadicOperationPlus)
        } yield (v, this, None)
      case (a: PureNumber.type, b: Scalar) if b.isExact =>
        b.convert(y, a) flatMap (v => a.add(x, v, PureNumber, negative))
      case (b: Scalar, a: PureNumber.type) if b.isExact =>
        b.convert(x, a) flatMap (v => a.add(y, v, PureNumber, negative))
      case _ =>
        None
    }
}

/**
  * Companion object for the `Scalar` trait, providing utility methods.
  *
  * The `unapply` method allows pattern matching on an instance of `Scalar`
  * to extract its underlying `Double` value.
  */
object Scalar {
  def unapply(arg: Scalar): Option[Double] = Some(arg.value)
}

/**
  * Trait to define a `Representation` which indicates that the true value of a Number with this `Representation`
  * is the base raised to the power of the (nominal) `Value`.
  */
sealed trait Logarithmic extends Representation {
  /**
    * This is a `String` representation of the base of the logarithm used for this `Representation`.
    */
  val base: String

  /**
    * Modulates a given value and returns the result.
    *
    * @param v the value to be modulated
    * @return the original value
    */
  def modulate(v: Value): Value = v

  /**
    * Determines whether given `value` with this `Representation` can be rendered exactly.
    *
    * @return true if this `Representation` can be rendered exactly; false otherwise.
    */
  def canShow(value: Value): Boolean =
    asPower(value).isDefined

  /**
    * Determines whether the current representation can be multiplied by the given representation.
    *
    * TODO implement me properly (#231)
    *
    * @param rep the representation to be checked for compatibility with multiplication.
    * @return true if the representations can be multiplied; false otherwise.
    */
  def canMultiply(rep: Representation): Boolean = false

  /**
    * Determines if the current representation operates additively.
    *
    * @return false.
    */
  lazy val isAdditive: Boolean = false

  /**
    * Determines if the current representation satisfies certain conditions within the given context.
    *
    * @param context the context in which the representation is evaluated.
    * @return a Boolean indicating whether the representation satisfies the specified conditions in the given context.
    */
  def isA(context: CoreContext): Boolean =
    context.repQualifies(this)

  /**
    * Convert a value x from this representation to rep if possible, using simple scaling.
    * Result is defined only if rep is Logarithmic.
    *
    * @param v the value to be converted.
    * @param rep the representation of the result.
    * @return a Try of Value which, given representation rep, represents the same quantity as x given this.
    */
  def convert(v: Value, rep: Representation): Option[Value] = rep match {
    case l@Logarithmic(_) =>
      Some(fromDouble(Value.maybeDouble(v) map (x => scaleDouble(x, this.value, l.value))))
    case _ =>
      None
  }

  /**
    * Converts a given value into a string representation of its corresponding power notation or root notation
    * based on specific conditions.
    *
    * @param v the value to be converted, which can represent an integer power or a rational root.
    * @return a string representing the value in power notation, root notation, or a generic exponential format.
    */
  def asPower(v: Value): Option[String] = v match {
    case Right(1) =>
      Some(base)
    case Right(2) =>
      Some(base + "\u00B2")
    case Right(3) =>
      Some(base + "\u00B3")
    case Right(x) if x > 3 & x < 10 =>
      Some(base + Logarithmic.incrementUnicode("\u2070", 0, x))
    case Left(Right(r)) if r * 2 == Rational.one =>
      Some("\u221A" + base)
    case Left(Right(r)) if r * 3 == Rational.one =>
      Some("\u221B" + base)
    case Left(Right(r)) if r * 4 == Rational.one =>
      Some("\u221C" + base)
    case Right(x) =>
      Some(base + "∧" + x)
    case _ =>
      None
  }

  /**
    * Renders a string representation of the given value based on specific conditions.
    * If the value can be represented in power or root notation, it uses that representation;
    * otherwise, it falls back to the string representation of the value.
    *
    * @param x the value to be rendered into a string representation.
    * @return a string representation of the value, using power or root notation when applicable.
    */
  override def render(x: Value): String =
    asPower(x) getOrElse toString

  /**
    * Renders a string representation of the value based on the current base and the given input value.
    * CONSIDER why do we have a second signature for render? (#279)
    *
    * @param v the input value to be rendered, represented as a string
    * @return a string combining the base and the input value in a specific exponential format
    */
  def render(v: String): String = base + "∧" + v

  /**
    * Inverts the given value by raising it to the power of -1, using a pure number representation.
    *
    * @param x the value to be inverted
    * @return an optional result of type `ProtoNumber`, representing the inverted value if the operation is valid, or `None` otherwise
    */
  def invert(x: Value): Option[ProtoNumber] =
    this.raise(x, Value.fromInt(-1), PureNumber)

  /**
    * Negates the given value and returns the result as an optional ProtoNumber.
    *
    * @param x the value to be negated
    * @return an optional ProtoNumber representing the negated value, or None if the operation is invalid
    */
  def negate(x: Value): Option[ProtoNumber] = None

  /**
    * Adds two values together and computes an appropriate representation for the result.
    *
    * @param x        the first value
    * @param y        the addend
    * @param rep      the representation associated with y
    * @param negative NOTE ignored.
    * @return an optional tuple containing the resultant value and its representation
    */
  def add(x: Value, y: Value, rep: Representation, negative: Boolean): Option[ProtoNumber] = None

  /**
    * Multiplies two values together and computes an appropriate representation for the result.
    * TODO implement for Log10 (#231)
    *
    * @param x the first value
    * @param y the multiplicand
    * @param rep the representation associated with y
    * @return an optional tuple containing the resultant value and its representation
    */
  def multiply(x: Value, y: Value, rep: Representation): Option[ProtoNumber] = this match {
    case `rep` =>
      clean(for {v <- Representation.composeDyadic(x, y)(DyadicOperationPlus)} yield (v, this, None))
    case Logarithmic("2") =>
      clean(for {
        a <- Value.maybeRational(x)
        b <- Value.maybeRational(y)
        log <- convertRationalToMaybeLog(b, "2", rep)
      } yield (Value.fromRational(a + log), this, None))
    case _ =>
      None
  }

  /**
    * Converts a given Rational number to an optional logarithmic representation based on the provided base and representation.
    *
    * @param b    the input rational number to be converted.
    * @param base the base of the logarithm, such as "2".
    * @param f    the representation indicating whether the conversion is logarithmic or a pure number.
    * @return an Option containing the converted rational value if successful, or None otherwise.
    */
  private def convertRationalToMaybeLog(b: Rational, base: String, f: Representation): Option[Rational] = f match {
    case Logarithmic(`base`) =>
      Some(b)
    case PureNumber =>
      base match {
        case "2" =>
          for {
            i <- b.maybeInt
            r <- Rational.binaryLogs.get(i)
          } yield Rational.apply(r)
//        case "10" =>
//          Rational.base10Logs.get(b)
        case _ =>
          None // Not yet implemented
      } 
    case _ =>
      None
  }

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  def doRaiseByPureNumber(x: Value, y: Value): Option[ProtoNumber] =
    for {v <- Representation.composeDyadic(x, y)(DyadicOperationTimes)} yield (v, this, None)
}

/**
  * Companion object for the `Logarithmic` class.
  *
  * This object provides utilities associated with the `Logarithmic` class, including
  * operations for pattern matching and internal functionality for string manipulation.
  */
object Logarithmic {
  /**
    * Extractor method for the `Logarithmic` trait that enables pattern matching to extract the inner value.
    *
    * @param arg the `Logarithmic` instance from which the value will be extracted.
    * @return an `Option` containing the extracted `Double` value if available, otherwise `None`.
    */
  def unapply(arg: Logarithmic): Option[String] = Some(arg.base)

  /**
    * Increments the Unicode value of the character at the specified index in the given string by the given amount.
    *
    * @param str   the input string whose character's Unicode value will be incremented
    * @param index the index of the character in the string to be incremented
    * @param x     the value to increment the character's Unicode value by
    * @return a new string with the character at the specified index incremented by the specified value
    */
  private def incrementUnicode(str: String, index: Int, x: Int): String = {
    val chars: Array[Char] = str.toArray
    chars.update(index, (chars(index) + x).toChar)
    new String(chars)
  }
}

/**
  * A sealed trait extending the `Representation` trait, representing a root (such as a square root or cube root).
  *
  * This trait provides mechanisms to convert values associated with one root-based representation
  * to another, when such conversions are mathematically possible.
  */
sealed trait InversePower extends Representation {

  /**
    * Retrieves the root degree represented by this representation.
    *
    * The root degree indicates the mathematical nth root applicable to this representation.
    * For instance, a root degree of 2 represents a square root, a root degree of 3
    * represents a cube root, and so on.
    *
    * @return the integer value of the root degree.
    */
  def inversePower: Rational

  /**
    * A value which can be used to convert a value associated with this Representation to a different Representation.
    */
  val value: Double = inversePower.toDouble

  /**
    * Determines whether the current scalar can be exactly converted to a PureNumber.
    *
    * @return true if the scalar represents an exact value; false otherwise.
    */
  lazy val isExact: Boolean = false

  /**
    * Converts the given value into its root representation if applicable.
    *
    * @param value the Value object to be converted into its root representation.
    * @return an optional String representing the root form of the value, or None if the conversion is not applicable.
    */
  def asRoot(value: Value): Option[String]

  /**
    * Modulates the given value according to the context or rules defined by this representation.
    *
    * @param v the value to be modulated
    * @return the modulated value
    */
  def modulate(v: Value): Value = v

  /**
    * Determines whether given `value` with this `Representation` can be rendered exactly.
    *
    * @return true if this `Representation` can be rendered exactly; false otherwise.
    */
  def canShow(value: Value): Boolean =
    asRoot(value).isDefined

  /**
    * Converts the object into its string representation.
    *
    * @return a string representation of the object
    */
  override def toString: String = s"∧(${inversePower.invert})"

  /**
    * Generates a string representation of the cube root for a given input.
    *
    * @param x the input string to be represented with the cube root symbol
    * @return a string in the format ³√ followed by the input
    */
  def render(x: String): String = toString

  /**
    * Method to render a Value in the context of this Representation.
    *
    * @param x the Value.
    * @return a String.
    */
  override def render(x: Value): String =
    asImaginary(x) orElse asRoot(x) getOrElse convert(x, PureNumber).toString

  /**
    * Simplifies a root representation of a number based on the given parameters.
    * The method computes whether the provided value `v` can be converted into a simpler root form
    * using the provided `divisor` (e.g., square root for divisor 2, cube root for divisor 3).
    *
    * @param p       the prototype number containing initial value and metadata
    * @param v       the value to be simplified
    * @param r       the rational factor determining the type of root operation
    * @param divisor the root degree (e.g., 2 for square root, 3 for cube root)
    * @return an optional ProtoNumber containing the simplified root representation,
    *         or the original input if simplification is not applicable
    */
  def simplifyRoot(p: ProtoNumber, v: Value, r: Rational, divisor: Int): Option[ProtoNumber] = {
    val q: Option[Rational] =
      for {
        Rational(n, d) <- Value.maybeRational(v)
        if n.isValidInt
        i = n.toInt
        if d.isValidInt
        j = d.toInt
        k <- if (divisor == 2) squareRoots.get(i) else if (divisor == 3) cubeRoots.get(i) else None
        l <- if (divisor == 2) squareRoots.get(j) else if (divisor == 3) cubeRoots.get(j) else None
      } yield Rational(k, l)
    q match {
      case Some(x) =>
        val representation =
          (r, divisor) match {
            case (Rational.four, 2) => SquareRoot
            case (Rational.nine, 3) => CubeRoot
            case (Rational.two, 2) => PureNumber
            case (Rational.three, 3) => PureNumber
            case (_, 1) => AnyRoot(r) // NOTE: actually, this is impossible
            case _ => throw CoreException("simplifyRoot: unimplemented case: $r, $divisor")
          }
        clean(Some((Value.fromRational(x), representation, p._3)))
      case None =>
        (r, divisor) match {
          case (Rational.two, 2) => Some((v, SquareRoot, p._3))
          case (Rational.three, 3) => Some((v, CubeRoot, p._3))
          case _ => Some(p)
        }
    }
  }

  /**
    * Inverts the given value by raising it to the power of -1, using a pure number representation.
    *
    * @param x the value to be inverted
    * @return an optional result of type `ProtoNumber`,
    *         representing the inverted value if the operation is valid, or `None` otherwise
    */
  def invert(x: Value): Option[ProtoNumber] =
    this.raise(x, Value.fromInt(-1), PureNumber)

  /**
    * Negates the given value and computes an appropriate output tuple.
    * The computation may include a value, its associated representation, and an optional fuzziness.
    *
    * @param x the value to be negated
    * @return an optional tuple containing the negated value, its representation,
    *         and an optional fuzziness; `None` if the operation is not applicable
    */
  def negate(x: Value): Option[ProtoNumber] = None

  /**
    * Adds two values together and computes an appropriate representation for the result.
    *
    * @param x        the first value
    * @param y        the addend
    * @param rep      the representation associated with y
    * @param negative NOTE ignored.
    * @return an optional tuple containing the resultant value and its representation
    */
  def add(x: Value, y: Value, rep: Representation, negative: Boolean): Option[ProtoNumber] = None

  /**
    * Multiplies two values together and computes an appropriate representation for the result.
    *
    * @param x the first value
    * @param y the multiplicand
    * @param rep the representation associated with y
    * @return an optional tuple containing the resultant value and its representation
    */
  def multiply(x: Value, y: Value, rep: Representation): Option[ProtoNumber] =
    (this, rep) match {
      case (NthRoot(r), PureNumber) =>
        clean(for {
          a <- Value.maybeRational(x)
          b <- Value.maybeRational(y)
          z = a * (b ∧ r) if b.signum > 0
        } yield (Value.fromRational(z), this, None))
      case (NthRoot(r), NthRoot(s)) =>
        clean(multiplyRootValues(x, r, y, s))
      case (_, Log2) =>
        clean(for {
          z <- Log2.asPureValue(y)
          q <- multiply(x, z, PureNumber)
        } yield q)
      case _ =>
        None
    }

  /**
    * Multiplies the root values of two given `Value` objects based on their respective root degrees.
    *
    * This method computes the product of the rational representations of `x` and `y`, each raised
    * to their specified root degrees (`r` and `s` respectively). The result is wrapped with an associated
    * representation and optional additional information if the operation is valid. The method ensures that the
    * input values are positive and can be represented rationally.
    *
    * @param x the first value to be multiplied
    * @param r the root degree of the first value
    * @param y the second value to be multiplied
    * @param s the root degree of the second value
    * @return an optional tuple containing the resultant value, its associated representation, and optional metadata;
    *         `None` if the values are not positive or cannot be represented rationally
    */
  def multiplyRootValues(x: Value, r: Int, y: Value, s: Int): Option[ProtoNumber] =
    if (r == s && r >= 0 && Value.signum(x) > 0 && Value.signum(y) > 0)
      for {
        a <- Value.maybeRational(x)
        b <- Value.maybeRational(y)
      } yield (Value.fromRational(a * b), AnyRoot(Rational(r)), None)
    else
      for {
        a <- Value.maybeRational(x)
        b <- Value.maybeRational(y)
        z = (a ∧ s) * (b ∧ r) if b.signum > 0 && a.signum > 0
      } yield (Value.fromRational(z), AnyRoot(Rational(r) * s), None)

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  def doRaiseByPureNumber(x: Value, y: Value): Option[ProtoNumber] = this match {
    case NthRoot(r) =>
      for {
        q: Rational <- Value.maybeRational(y)
        z = q / r
        i <- z.maybeInt
      } yield (x, AnyRoot(Rational(i)), None)
    case _ =>
      throw CoreException(s"doRaiseByPureNumber: unexpected representation: $this")
  }

  /**
    * Converts a given Value into its imaginary representation, if applicable.
    *
    * The method checks if the provided `value` can be represented as an imaginary number
    * based on specific mathematical conditions, such as whether it is a negative integer
    * and has a corresponding square root.
    *
    * @param value the Value object to be evaluated and potentially converted into its
    *              imaginary representation.
    * @return an optional String representing the imaginary form of the value, or None if
    *         the value does not meet the conditions for conversion to an imaginary number.
    */
  def asImaginary(value: Value): Option[String] =
    (for {
      r <- Value.maybeRational(value)
      n <- toIntOption(r) if r.signum < 0 && r.isInteger
      x <- Rational.squareRoots.get(-n)
      s = if (x == 1) "" else x.toString
    } yield s) map ("i" + _)

  /**
    * Determines if the current representation operates additively.
    *
    * @return false.
    */
  def isAdditive: Boolean = false

  /**
    * Determines if the current representation satisfies certain conditions within the given context.
    *
    * @param context the context in which the representation is evaluated.
    * @return a Boolean indicating whether the representation satisfies the specified conditions in the given context.
    */
  def isA(context: CoreContext): Boolean =
    context.repQualifies(this)
}

/**
  * Companion object for the `NthRoot` trait, providing utility methods for working with `NthRoot` instances.
  */
object InversePower {
  /**
    * Extractor method to retrieve the root degree from a `NthRoot` instance.
    *
    * This method is used for pattern matching to extract the integer root degree
    * associated with the given `NthRoot` object.
    *
    * @param arg the `NthRoot` instance from which to extract the root degree.
    * @return an `Option` containing the root degree as an `Int`, or `None` if the extraction fails.
    */
  def unapply(arg: InversePower): Option[Rational] = Some(arg.inversePower)
}

/**
  * Represents an abstract base class for mathematical root operations by extending `InversePower`.
  *
  * A number with value `x` and representation `InversePower(n)` represents the `nth` root of `x` where `n` is a `Rational`.
  * For example, `ExactNumber(5, SquareRoot)` is the square root of 5, where `SquareRoot` is an alias for `NthRoot(2)`.
  *
  * The `NthRoot` class encapsulates the concept of a mathematical `nth` root and provides
  * methods to retrieve the degree of the root.
  * It is intended to be extended by concrete implementations that define specific behaviors
  * for inverse power computation.
  *
  * @constructor Creates a new instance of the `NthRoot` class with the specified root degree.
  * @param n the integer value representing the nth root degree.
  */
abstract class NthRoot(val n: Int) extends InversePower {

  /**
    * Retrieves the root degree represented by this representation in the form of a Rational.
    *
    * The root degree indicates the mathematical `nth` root applicable to this representation.
    * For instance, a root degree of 2 represents a square root, a root degree of 3
    * represents a cube root, and so on.
    *
    * @return the integer value of the root degree.
    */
  def inversePower: Rational = Rational(n)

  /**
    * Converts a given Value `v` from one Representation `this` to another Representation `rep`, if possible.
    * Specifically handles cases where the target representation `rep` is of type NthRoot.
    *
    * @param v the value to be converted.
    * @param rep the target representation for the conversion.
    * @return an optional Value which represents the same quantity as `v` under the representation `rep`, or `None` if the
    *         conversion is not possible.
    */
  def convert(v: Value, rep: Representation): Option[Value] = rep match {
    case NthRoot(z) =>
      val po = this.raise(v, Value.fromRational(Rational(z, n)), PureNumber)
      (po map {
        case (x, _, _) =>
          x
      }).orElse(for {
        q <- doComposeValueDyadic(v, Number(z).specialize.nominalValue)(DyadicOperationPower.functions)
        inverseV <- Value.inverse(v)
        z <- doComposeValueDyadic(q, inverseV)(DyadicOperationPower.functions)
      } yield z)
    case _ =>
      None
  }

  /**
    * Determines whether the current representation can be raised by the given representation.
    *
    * @param rep the representation to be checked for compatibility with raising to a power.
    * @return true if the representations can be powered; false otherwise.
    */
  override def canRaise(rep: Representation, exponent: Field): Boolean = rep match {
    case PureNumber =>
      exponent match {
        case Real(z: Number) if z.isInteger =>
          z.toInt.exists { x => x > 0 && x % n == 0 }
        case _ =>
          exponent.isZero || exponent.isUnity
      }
    case _ =>
      super.canRaise(rep, exponent)
  }

  /**
    * Determines whether the current representation can be multiplied by the given representation.
    *
    * TODO check the logic here (#231)
    *
    * @param rep the representation to be checked for compatibility with multiplication.
    * @return true if the representations can be multiplied; false otherwise.
    */
  def canMultiply(rep: Representation): Boolean = rep match {
    case x: NthRoot =>
      x.n == this.n
    case _ =>
      false
  }

}

/**
  * Represents the companion object for the `NthRoot` class.
  *
  * Provides utility functionality related to `NthRoot`, including methods for
  * matching and extracting values from instances of the `NthRoot` type.
  */
object NthRoot {
  /**
    * Extracts the root integer value encapsulated in the given `NthRoot` instance.
    *
    * @param r the `NthRoot` instance from which the integer value is to be extracted.
    * @return an `Option` containing the root integer if extraction is successful, or `None` if not.
    */
  def unapply(r: NthRoot): Option[Int] = Some(r.n)
}

/**
  * A case object representing the pure number 1.
  * `PureNumber` extends the `Scalar` trait and behaves as a unit scalar representation.
  *
  * CONSIDER expanding to include a DecimalNumber as well as a PureNumber (which logically should be represented in binary). (#232)
  * Just because we can represent something exactly in binary doesn't mean we can represent it in decimal (and vice versa).
  *
  * This object encapsulates the value of 1, providing a representation of a pure scalar.
  * It includes functionality to render a string representation of a value.
  */
case object PureNumber extends Scalar {
  /**
    * Represents a specific constant scalar value (1).
    */
  val value: Double = 1

  /**
    * Determines whether the current scalar can be exactly converted to a PureNumber.
    *
    * @return true if the scalar represents an exact value; false otherwise.
    */
  def isExact: Boolean = true

  /**
    * Determines if the current representation satisfies certain conditions within the given context.
    *
    * @param context the context in which the representation is evaluated.
    * @return a Boolean indicating whether the representation satisfies the specified conditions in the given context.
    */
  override def isA(context: CoreContext): Boolean =
    context.repQualifies(this)

  override def toString: String = ""

  /**
    * Renders the given string and returns it.
    *
    * @param x the input string to be rendered
    * @return the rendered string
    */
  def render(x: String): String = x

  /**
    * Applies modulation to the given value.
    *
    * @param v the input value to be modulated
    * @return the given value
    */
  def modulate(v: Value): Value = v

  /**
    * Computes the inverse of a given Value, leveraging the monadic transformation functions defined
    * in MonadicOperationInvert. This method allows for the calculation of an inverted number when valid.
    *
    * @param x the input Value to be inverted
    * @return an Option containing the resulting ProtoNumber if the inversion is successful, or None otherwise
    */
  def invert(x: Value): Option[ProtoNumber] =
    for {v <- Operations.doTransformValueMonadic(x)(MonadicOperationInvert.functions)} yield (v, this, None)

  /**
    * Multiplies two values together and computes an appropriate representation for the result.
    *
    * @param x the first value
    * @param y the multiplicand
    * @param rep the representation associated with y
    * @return an optional tuple containing the resultant value and its representation
    */
  def multiply(x: Value, y: Value, rep: Representation): Option[ProtoNumber] =
    if (this == rep)
      clean(for {v <- Representation.composeDyadic(x, y)(DyadicOperationTimes)} yield (v, rep, None))
    else
      rep.multiply(y, x, this)

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  def doRaiseByPureNumber(x: Value, y: Value): Option[ProtoNumber] =
    Value.inverse(y) flatMap Value.maybeRational match {
      case Some(Rational.two) =>
        clean(Some((x, SquareRoot, None)))
      case Some(Rational.three) =>
        clean(Some((x, CubeRoot, None)))
      case Some(r) if r > 1 =>
        clean(Some((x, AnyRoot(r), None)))
      case _ =>
        for {
          v <- Representation.composeDyadic(x, y)(DyadicOperationPower)
        } yield (v, this, None)
    }
}

/**
  * The `Percent` object represents the percentage scalar.
  * It serves as a representation for scaling values, interpreting them as percentages.
  */
case object Percent extends Scalar {
  /**
    * A value which can be used to convert a value associated with this Representation to a different Representation.
    * CONSIDER redefining this as a Number (which could be exact or fuzzy). (#229)
    */
  val value: Double = 0.01

  /**
    * Determines whether the current scalar can be exactly converted to a PureNumber.
    *
    * @return true if the scalar represents an exact value; false otherwise.
    */
  def isExact: Boolean = true

  /**
    * Modulates the given value according to the context or rules defined by this representation.
    *
    * @param v the value to be modulated
    * @return the modulated value
    */
  def modulate(v: Value): Value = v

  /**
    * Method to render a Value (which has already been converted to a String) in the context of this Representation.
    *
    * @param v a String representing the Value.
    * @return a String.
    */
  def render(v: String): String = v + sPercent

  /**
    * Computes the multiplicative inverse of the given value if it exists.
    *
    * @param x the value to be inverted
    * @return an optional `ProtoNumber` representing the inverse of `x`,
    *         or `None` if the inverse cannot be computed
    */
  def invert(x: Value): Option[(Value, Representation, Option[Fuzziness[Double]])] =
    Value.maybeRational(x).map(r => (Value.fromRational(r.invert * 100), PureNumber, None))

  /**
    * Multiplies two values together and computes an appropriate representation for the result.
    *
    * @param x the first value
    * @param y the multiplicand
    * @param rep the representation associated with y
    * @return an optional tuple containing the resultant value and its representation
    */
  def multiply(x: Value, y: Value, rep: Representation): Option[(Value, Representation, Option[Fuzziness[Double]])] =
    // CONSIDER clean this up (#280)
    rep match {
      case PureNumber =>
        clean(for {
          a <- Value.maybeRational(x)
          b <- Value.maybeRational(y)
          z = a * b
        } yield (Value.fromRational(z), this, None))
      case Percent =>
        clean(for {
          a <- Value.maybeRational(x)
          b <- Value.maybeRational(y)
          z = a * b
        } yield (Value.fromRational(z / 100), this, None))
      case _ =>
        None
    }

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  def doRaiseByPureNumber(x: Value, y: Value): Option[(Value, Representation, Option[Fuzziness[Double]])] =
    for {
      q <- Value.maybeRational(x)
      result <- doRaiseByPureNumber(Value.fromRational(q / 100), y)
    } yield result

  override def toString: String = "%"
}

/**
  * This representation is primarily used for rotation by an angle.
  *
  * A number x with representation Radian (theoretically) evaluates to e raised to the power ix.
  * So, you could think of it as essentially a shorthand for writing both cosine and sine.
  * NOTE however that, unlike, with the representation NatLog, we currently do not treat Radian values in quite this way in the code.
  *
  * CONSIDER implementing the Radian representation conversions in a manner similar to that of NatLog. (#281)
  * This would entail conversion from a single number to a pair of Doubles when going from Radian to PureNumber.
  * We could do that using a Complex number but I'd rather do it as a 2-tuple of Doubles.
  * Perhaps the whole idea of our Complex implementation is misguided (although it does allow us to represent
  * complex numbers in Polar form since, in that case, the real part is a PureNumber number, and the imaginary part is coded in
  * with representation Radian).
  *
  * The range of these values is 0 thru 2, which represents the radian values of 0 thru 2pi.
  */
case object Radian extends Scalar {
  /**
    * Represents the mathematical constant π (pi), approximately equal to 3.14159.
    * This value is commonly used in trigonometric, geometric, and other mathematical computations.
    */
  val value: Double = Math.PI

  /**
    * Determines whether the current Radian instance represents an exact value.
    *
    * @return true if the instance is considered exact, false otherwise.
    */
  def isExact: Boolean = false

  /**
    * Modulates the provided value using a monadic transformation defined by
    * a specific range and circularity settings.
    *
    * TODO there are other places in the code where we use the MonadicOperationModulate more directly. (#282)
    * We should get those place to use this method.
    *
    * @param value the input value to be modulated.
    * @return the modulated value if the transformation is successful,
    *         or the original value if the operation fails.
    */
  def modulate(value: Value): Value =
    (for {v <- Operations.doTransformValueMonadic(value)(MonadicOperationModulate(-1, 1, inclusive = false, true).functions)} yield v) getOrElse value

  /**
    * Determines whether `this` representation can be raised by the given representation `rep`.
    *
    * @param rep the representation to be checked for compatibility with raising to a power.
    * @return true if the representations can be powered; false otherwise.
    */
  override def canRaise(rep: Representation, exponent: Field): Boolean =
    exponent.isZero || exponent.isUnity

  /**
    * Returns the string representation of the `Radian` representation.
    *
    * @return a string representation of the mathematical constant π.
    */
  override def toString: String = Representation.sPi

  /**
    * Renders a string by appending the mathematical symbol for pi (π).
    *
    * @param x the input string to which the mathematical symbol for pi will be appended
    * @return a new string consisting of the input string followed by the symbol for pi
    */
  def render(x: String): String = x + Representation.sPi

  /**
    * Inverts the given value by raising it to the power of -1, using a pure number representation.
    *
    * @param x the value to be inverted
    * @return None.
    */
  def invert(x: Value): Option[ProtoNumber] =
    None

  /**
    * Multiplies x with y provided that rep is a PureNumber.
    *
    * @param x the first value
    * @param y the multiplicand
    * @param rep the representation associated with y
    * @return an optional tuple containing the resultant value and its representation
    */
  def multiply(x: Value, y: Value, rep: Representation): Option[ProtoNumber] =
    clean(for {v <- Representation.composeDyadic(x, y)(DyadicOperationTimes); if rep == PureNumber} yield (v, this, None))

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  def doRaiseByPureNumber(x: Value, y: Value): Option[ProtoNumber] = None
}

/**
  * Case object representing the Degree unit, which is a scalar representation for angle measurements.
  * It provides functionality to convert, manipulate, and perform mathematical operations
  * associated with the degree unit.
  */
case object Degree extends Scalar {
  /**
    * Represents the conversion factor from degrees to radians.
    * The value is defined as the mathematical constant π divided by 180.
    */
  val value: Double = math.Pi / 180

  /**
    * Determines whether the current Radian instance represents an exact value.
    *
    * @return true if the instance is considered exact, false otherwise.
    */
  def isExact: Boolean = false

  /**
    * Modulates a given `Value` within the range of -180 to 180, using a monadic transformation.
    *
    * @param value the `Value` to be modulated.
    * @return the modulated `Value`. If the transformation fails, the original `Value` is returned.
    */
  def modulate(value: Value): Value =
    (for {v <- Operations.doTransformValueMonadic(value)(MonadicOperationModulate(-180, 180, inclusive = false, true).functions)} yield v) getOrElse value

  /**
    * Determines whether `this` representation can be raised by the given representation `rep`.
    *
    * @param rep the representation to be checked for compatibility with raising to a power.
    * @return true if the representations can be powered; false otherwise.
    */
  override def canRaise(rep: Representation, exponent: Field): Boolean =
    exponent.isZero || exponent.isUnity

  /**
    * Returns the string representation of the `Radian` representation.
    *
    * @return a string representation of the mathematical constant π.
    */
  override def toString: String = Representation.sDegree

  /**
    * Renders a string by appending the mathematical symbol for pi (π).
    *
    * @param x the input string to which the mathematical symbol for pi will be appended
    * @return a new string consisting of the input string followed by the symbol for pi
    */
  def render(x: String): String = x + Representation.sDegree

  /**
    * Inverts the given value by raising it to the power of -1, using a pure number representation.
    *
    * @param x the value to be inverted
    * @return None.
    */
  def invert(x: Value): Option[ProtoNumber] =
    None

  /**
    * Multiplies x with y provided that rep is a PureNumber.
    *
    * @param x the first value
    * @param y the multiplicand
    * @param rep the representation associated with y
    * @return an optional tuple containing the resultant value and its representation
    */
  def multiply(x: Value, y: Value, rep: Representation): Option[ProtoNumber] =
    clean(for {v <- Representation.composeDyadic(x, y)(DyadicOperationTimes); if rep == PureNumber} yield (v, this, None))

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  def doRaiseByPureNumber(x: Value, y: Value): Option[ProtoNumber] = None
}

/**
  * This representation essentially provides log/exponent arithmetic.
  *
  * NOTE: A number in representation NatLog will evaluate as e raised to that power.
  * So, the `value` is the natural log of the evaluation.
  *
  * Thus the range of such values is any positive number.
  */
case object NatLog extends Logarithmic {
  /**
    * Represents the base symbol used for the `NatLog` representation.
    *
    * The symbol is defined as the mathematical constant ℯ (e).
    * This constant is used to indicate the base of the natural logarithm
    * and is sourced from the `Representation` object.
    */
  val base: String = Representation.sE

  /**
    * Represents the default value for the `NatLog` representation.
    *
    * This value is used in conversions (it's the natural log of e, viz., 1.0).
    */
  val value: Double = 1.0

  /**
    * Determines whether the current scalar can be exactly converted to a PureNumber.
    *
    * @return true if the scalar represents an exact value; false otherwise.
    */
  def isExact: Boolean = false

  override def toString: String = Representation.sE
}

/**
  * This representation allows the representation of quantities of the form `e power ix`.
  *
  * NOTE: A number in representation Euler will evaluate as e raised to (`i` times that power).
  * So, the `value` is the natural log of the evaluation.
  *
  * We call this Euler because it is used in Euler's formula [[https://en.wikipedia.org/wiki/Euler's_formula]].
  * However, let the record state that Roger Cotes, an English mathematician, used this quantity before Euler
  * [[https://en.wikipedia.org/wiki/Euler's_formula#History]].
  *
  * Thus the range of such values is subject to the same modulation as Radian.
  */
case object Euler extends Logarithmic {
  /**
    * Represents the base symbol used for the `NatLog` representation.
    *
    * The symbol is defined as the mathematical constant `ℯ` to the power `i`.
    * This constant is used to indicate the base of the imaginary natural logarithm
    * and is sourced from the `Representation` object.
    */
  val base: String = Representation.sEi

  /**
    * Represents the default value for the `Euler` representation. Should not be used.
    */
  val value: Double = 1.0

  /**
    * Determines whether the current scalar can be exactly converted to a PureNumber.
    *
    * @return true if the scalar represents an exact value; false otherwise.
    */
  def isExact: Boolean = true

  override def toString: String = Representation.sEi
}

/**
  * Object representing the logarithm to base 2.
  *
  * This object extends the `Logarithmic` trait and provides specific functionality
  * for dealing with logarithms to the base 2. It defines the base as "2" and computes the
  * logarithmic value (`math.log(2)`).
  *
  * Methods include:
  * - `toString`: Returns "log2" as the string representation.
  * - `render(x: Value)`: Converts the input value to a string representation based on the power notation
  * specific to the base 2.
  *
  * @see Logarithmic
  */
case object Log2 extends Logarithmic {
  /**
    * Represents the base of the logarithm as a string.
    *
    * For this specific implementation, the base is "2", which corresponds
    * to logarithms computed for base 2 (binary logarithms).
    */
  val base: String = "2"

  /**
    * Represents the default value for the `NatLog` representation.
    *
    * This value is used in conversions (it's the natural log of 2, approximately 0.69).
    */
  val value: Double = math.log(2)

  /**
    * Determines whether the current scalar can be exactly converted to a PureNumber.
    *
    * @return true if the scalar represents an exact value; false otherwise.
    */
  def isExact: Boolean = false

  override def toString: String = "log2"

  /**
    * Converts the given `Value` into a pure integral value, if possible.
    * The method evaluates the input as a rational number, raises it to the power of 2,
    * and extracts its integer representation, if it is exact.
    *
    * @param y the `Value` to be evaluated and potentially converted to a pure integral value.
    * @return an `Option` containing the resulting integral `Value` if successful,
    *         otherwise `None`.
    */
  def asPureValue(y: Value): Option[Value] =
    for {
      v <- Value.maybeRational(y)
      p <- (Rational.two ∧ v).toOption
      i <- p.maybeInt
    } yield Value.fromInt(i)
}

/**
  * Represents the logarithm with base 10.
  *
  * This object extends the `Logarithmic` trait and provides functionality for representing
  * and rendering logarithms of base 10.
  *
  * @constructor Creates an instance of `Log10`.
  */
case object Log10 extends Logarithmic {
  /**
    * Represents the base of the logarithm, which is set to "10".
    */
  val base: String = "10"

  /**
    * Represents the natural logarithm of 10.
    *
    * This value is a constant that evaluates to the natural logarithm (base e) of the number 10.
    */
  val value: Double = math.log(10)

  /**
    * Determines whether the current scalar can be exactly converted to a PureNumber.
    *
    * @return true if the scalar represents an exact value; false otherwise.
    */
  def isExact: Boolean = false

  override def toString: String = "log10"
}

/**
  * This object represents the square root representation.
  */
case object SquareRoot extends NthRoot(2) {

  override def toString: String = "√"

  /**
    * Renders the input string with a square root symbol.
    *
    * @param x the input string to be rendered
    * @return a string prefixed with the square root symbol
    */
  override def render(x: String): String = s"√$x"

  /**
    * Constructs an optional string representation of the current root object concatenated
    * with the string representation of the specified value.
    *
    * @param value the value to be represented as part of the root string.
    * @return an Option containing the concatenated string representation of the root
    *         and the value, or None if the string construction is unsuccessful.
    */
  def asRoot(value: Value): Option[String] = Some(s"$toString${valueToString(value, skipOne = false)}")

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * TODO move this up into NthRoot. (#283)
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  override def doRaiseByPureNumber(x: Value, y: Value): Option[ProtoNumber] =
    Value.maybeInt(y) match {
      case Some(`n`) =>
        Some((x, PureNumber, None))
      case None =>
        for {
          p <- Value.maybeRational(y)
          z = p / n
          q <- composeDyadic(x, Value.fromRational(z.n))(DyadicOperationPower)
        } yield (q, AnyRoot(z.d), None)
      case _ =>
        None
    }

  /**
    * Attempts to add two `Value` instances under the influence of a given `Representation`.
    *
    * The method verifies whether the operation can be applied with the given representation
    * (e.g., a square root) and performs rational arithmetic to compute the result.
    * The operation ensures that the values can be combined via integer arithmetic
    * after factoring out common divisors and applies root simplifications where necessary.
    *
    * @param x        the first value to be added
    * @param y        the second value to be added
    * @param rep      the representation defining the context for the addition (e.g., square root)
    * @param negative true if the `y` value should be considered as being subtracted from the x value.
    *                 NOTE this is not the same thing as the `y` value being negative, which would imply an imaginary number.
    * @return an optional `ProtoNumber` that contains the resultant `Value`, its representation,
    *         and optional metadata; `None` if the operation cannot be performed
    */
  override def add(x: Value, y: Value, rep: Representation, negative: Boolean = false): Option[ProtoNumber] =
    whenever(this == rep)(
      for {
        a <- Value.maybeRational(x)
        b <- Value.maybeRational(y)
        h = a.d.gcd(b.d)
        p = a * h if p.isInteger
        q = b * h if q.isInteger
        g = p.n.gcd(q.n)
        z = p / g + (if (negative) -q else q) / g
        if h.isValidInt
        r <- Rational.squareRoots.get(h.toInt) // NOTE this is the only code that depends on this being SquareRoot
      } yield (Value.fromRational(z * g / r), rep, None))

  /**
    * Provides an implicit conversion from an `Int` to an imaginary number representation.
    *
    * This class allows integers to be interpreted as imaginary numbers by appending `.i`
    * to an integer. The imaginary number is constructed using the square of the integer
    * negated, combined with the square root notation.
    *
    * @param x the integer to be converted into an imaginary number
    */
  implicit class IntToImaginary(x: Int) {
    /**
      * Converts an integer to its imaginary number representation.
      *
      * This method creates an imaginary number by negating the square of the integer
      * and associating it with the square root operator.
      *
      * @return a `Number` instance representing the imaginary number constructed
      *         from the integer.
      */
    lazy val i: Number = Number().make(-x * x, SquareRoot)
  }
}

/**
  * This object represents the cube root representation.
  */
case object CubeRoot extends NthRoot(3) {

  /**
    * Converts the object into its string representation.
    *
    * @return a string representation of the object
    */
  override def toString: String = "³√"

  /**
    * Generates a string representation of the cube root for a given input.
    *
    * @param x the input string to be represented with the cube root symbol
    * @return a string in the format ³√ followed by the input
    */
  override def render(x: String): String = s"³√$x"

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  override def doRaiseByPureNumber(x: Value, y: Value): Option[ProtoNumber] =
    y match {
      case Right(`n`) =>
        Some((x, PureNumber, None))
      case _ =>
        None
    }

  /**
    * Converts a given value into a string representation and appends it to the
    * root symbol.
    *
    * @param value the value to be converted into a string representation.
    * @return an optional string representing the root concatenated with the value.
    */
  def asRoot(value: Value): Option[String] =
    Some(s"$toString${valueToString(value, skipOne = false)}")
}

/**
  * This object represents a general inverse power representation.
  */
case class AnyRoot(inversePower: Rational) extends InversePower {
  /**
    * Determines whether the current representation can be multiplied by the given representation.
    * CONSIDER do we need this method now that we have multiply(x, y, this)? (#228)
    *
    * @param rep the representation to be checked for compatibility with multiplication.
    * @return true if the representations can be multiplied; false otherwise.
    */
  def canMultiply(rep: Representation): Boolean =
    false // TODO figure this out (#231)

  /**
    * Convert a value x from this representation to rep if possible, using the simplest possible mechanism.
    * If the representations are incompatible, then None will be returned.
    *
    * NOTE: only Scalar<->Scalar, NthRoot<->NthRoot or Logarithmic<->Logarithmic conversions can be effected.
    *
    * @param v the value to be converted.
    * @param rep the representation of the result.
    * @return an optional Value which, given representation rep, represents the same quantity as v given this.
    */
  def convert(v: Value, rep: Representation): Option[Value] =
    None // TODO figure this out (#231)

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  override def doRaiseByPureNumber(x: Value, y: Value): Option[ProtoNumber] =
    Value.maybeRational(y) match {
      case Some(`inversePower`) =>
        Some((x, PureNumber, None))
      case Some(r) =>
        val z: Option[Value] = composeDyadic(x, y)(DyadicOperationPower)
        val representation = inversePower * r match {
          case Rational.two => SquareRoot
          case Rational.three => CubeRoot
          case Rational.one => PureNumber
          case _ => AnyRoot(inversePower * r)
        }
        clean(for {v <- z} yield (v, representation, None))
      case _ =>
        None
    }

  /**
    * Converts a given value into a string representation and appends it to the
    * root symbol.
    *
    * @param value the value to be converted into a string representation.
    * @return an optional string representing the root concatenated with the value.
    */
  def asRoot(value: Value): Option[String] =
    Some(s"${valueToString(value, skipOne = false)}$toString")
}

/**
  * The `Composite` object represents a composite representation which cannot be reduced to a unique representation.
  * It is used essentially as a placeholder for `Eager` values such as `Algebraic`s.
  */
case object Composite extends Representation {
  /**
    * A value which can be used to convert a value associated with this Representation to a different Representation.
    * CONSIDER redefining this as a Number (which could be exact or fuzzy). (#229)
    */
  val value: Double = 0

  /**
    * Determines whether the current scalar can be exactly converted to a PureNumber.
    *
    * @return true if the scalar represents an exact value; false otherwise.
    */
  def isExact: Boolean = false

  /**
    * Determines whether the current representation can be multiplied by the given representation.
    * CONSIDER do we need this method now that we have multiply(x, y, this)? (#228)
    *
    * @param rep the representation to be checked for compatibility with multiplication.
    * @return true if the representations can be multiplied; false otherwise.
    */
  def canMultiply(rep: Representation): Boolean = false

  /**
    * Modulates the given value according to the context or rules defined by this representation.
    *
    * @param v the value to be modulated
    * @return the modulated value
    */
  def modulate(v: Value): Value = v

  /**
    * Determines if the current representation operates additively.
    *
    * CONSIDER rewriting in terms of canAdd (#230)
    *
    * @return true if the representation is additive; false otherwise.
    */
  def isAdditive: Boolean = false

  /**
    * Determines if the current representation satisfies certain conditions within the given context.
    *
    * @param context the context in which the representation is evaluated.
    * @return a Boolean indicating whether the representation satisfies the specified conditions in the given context.
    */
  def isA(context: CoreContext): Boolean = false

  /**
    * Convert a value x from this representation to rep if possible, using the simplest possible mechanism.
    * If the representations are incompatible, then None will be returned.
    *
    * NOTE: only Scalar<->Scalar, NthRoot<->NthRoot or Logarithmic<->Logarithmic conversions can be effected.
    *
    * @param v the value to be converted.
    * @param rep the representation of the result.
    * @return an optional Value which, given representation rep, represents the same quantity as v given this.
    */
  def convert(v: Value, rep: Representation): Option[Value] = None

  /**
    * Determines whether given `value` with this `Representation` can be rendered exactly.
    *
    * @return true if this `Representation` can be rendered exactly; false otherwise.
    */
  def canShow(value: Value): Boolean = false

  /**
    * Method to render a Value (which has already been converted to a String) in the context of this Representation.
    *
    * @param v a String representing the Value.
    * @return a String.
    */
  def render(v: String): String = s"Composite: $v"

  /**
    * Computes the negation of the given value `x` within the context of this representation.
    *
    * @param x the value to negate
    * @return an optional `ProtoNumber` representing the negated value, or `None` if the operation is not valid
    */
  def negate(x: Value): Option[(Value, Representation, Option[Fuzziness[Double]])] = None

  /**
    * Computes the multiplicative inverse of the given value if it exists.
    *
    * @param x the value to be inverted
    * @return an optional `ProtoNumber` representing the inverse of `x`,
    *         or `None` if the inverse cannot be computed
    */
  def invert(x: Value): Option[(Value, Representation, Option[Fuzziness[Double]])] = None

  /**
    * Attempts to add two values together (each based on `this Representation`) and computes an appropriate representation for the result.
    *
    * @param x        the first value
    * @param y        the addend
    * @param rep      the representation associated with y
    * @param negative true if the y value has negative sense (this is relevant for some representations such as SquareRoot).
    * @return an optional tuple containing the resultant value and its representation
    */
  def add(x: Value, y: Value, rep: Representation, negative: Boolean): Option[(Value, Representation, Option[Fuzziness[Double]])] = None

  /**
    * Multiplies two values together and computes an appropriate representation for the result.
    *
    * @param x the first value
    * @param y the multiplicand
    * @param rep the representation associated with y
    * @return an optional tuple containing the resultant value and its representation
    */
  def multiply(x: Value, y: Value, rep: Representation): Option[(Value, Representation, Option[Fuzziness[Double]])] = None

  /**
    * Raises the value `x` to the power of the value `y`.
    *
    * @param x the base value to be raised
    * @param y the exponent value (from a PureNumber)
    * @return an optional result of type `ProtoNumber`,
    *         representing the computed value if the operation is valid, or `None` otherwise
    */
  def doRaiseByPureNumber(x: Value, y: Value): Option[(Value, Representation, Option[Fuzziness[Double]])] = None
}

/**
  * An object that provides a mechanism to map input strings to specific representations such as Radian, NatLog, or PureNumber.
  * It acts as a factory for creating instances of the `Representation` sealed trait.
  *
  * The object includes predefined constants representing symbols or keywords associated with certain representations.
  * These constants include mathematical symbols like 'ℯ' and 'π', as well as their textual alternatives.
  *
  * The `apply` method takes a string input and matches it to one of the predefined constants to return an appropriate `Representation` instance.
  *
  * Matching logic:
  * - Strings representing π (like "π", "pi", "Radian", "PI") will return the `Radian` representation.
  * - The symbol 'ℯ' will return the `NatLog` representation.
  * - All other strings default to the `PureNumber` representation.
  */
object Representation {
  /**
    * Represents the percent symbol (`%`) as a constant string.
    *
    * This field is used within the `Representation` class to identify specific behavior
    * or matching criteria, potentially related to percentages or division operations.
    */
  lazy val sPercent: String = Percent.toString
  
  /**
    * Represents the degree symbol ("°") used to denote angular measurement.
    */
  val sDegree = "°"
  
  /**
    * Represents the Unicode character ℯ (𝜀), which is commonly used to denote Euler's number in mathematics.
    */
  val sE = "\uD835\uDF00"
  
  /**
    * Represents the Unicode sequence for the mathematical constant ℯ
    * combined with a modifier character.
    *
    * The value is a combination of:
    * - The Unicode character for ℯ (U+1D700)
    * - A modifier character (U+02E3)
    */
  val sEi = "\uD835\uDF00\u2071"
  
  /**
    * Represents the symbol for π (pi) in Unicode format.
    * This constant can be used to identify and match the mathematical symbol π
    * within the `Representation` class operations and logic.
    */
  val sPi = "\uD835\uDED1"
  
  /**
    * Alternate representation of the mathematical constant π as a string.
    * Used as one of the predefined constants within the `Representation` class
    * for identifying and handling π-related symbols.
    */
  val sPiAlt0 = "pi"
  
  /**
    * Represents an alternative designation for the mathematical constant π (pi) in radians.
    *
    * This string serves as a predefined constant within the `Representation` class,
    * used for matching and identifying inputs associated with the radian unit
    * when applying the `Representation` class's methods.
    */
  val sPiAlt1 = "Radian"
  
  /**
    * Represents an alternative string representation for the mathematical constant π (Pi).
    * This value is one of several predefined symbols within the `Representation` class
    * that correspond to π-related constants.
    */
  val sPiAlt2 = "PI"

  /**
    * Applies the given string to derive a corresponding `Representation` instance.
    *
    * The method matches the input string against predefined constants representing
    * specific representations.
    * Depending on the match, it returns an instance of either `Radian`, `NatLog`, or `PureNumber`.
    *
    * @param w the input string to match, which can represent a mathematical symbol or name.
    *          Supported values:
    *           - Strings representing π (e.g., `sPi`, `sPiAlt0`, `sPiAlt1`, `sPiAlt2`)
    *           - String representing ℯ (`sE`)
    *           - Any other string is treated as a pure number.
    * @return a `Representation` representing the input:
    *         - `Radian` if the input matches a π-related symbol.
    *         - `NatLog` if the input matches the ℯ symbol.
    *         - `PureNumber` otherwise.
    */
  def apply(w: String): Representation = w match {
    case `sPercent` =>
      Percent
    case `sDegree` =>
      Degree
    case `sPi` | `sPiAlt0` | `sPiAlt1` | `sPiAlt2` =>
      Radian
    case `sE` =>
      NatLog
    case `sEi` =>
      Euler
    case _ =>
      PureNumber
  }

  /**
    * Composes two `Value` instances using the specified dyadic operation.
    * Evaluate a dyadic operator on this and other, using the various functions passed in.
    * NOTE: this and other must have been aligned by type so that they have the same structure.
    * This method is similar to its namesake in GeneralNumber (which, is soon going to be deprecated).
    *
    * This method internally uses the `Operations.doComposeValueDyadic` function,
    * which evaluates the given dyadic operation on the provided values, based on
    * the associated conversion functions.
    *
    * @param x  the first operand, a `Value`.
    * @param y  the second operand, a `Value`.
    * @param op the dyadic operation to be performed, containing the conversion functions.
    * @return an optional `Value` representing the result of the dyadic operation, or `None` if the operation fails.
    */
  def composeDyadic(x: Value, y: Value)(op: DyadicOperation): Option[Value] =
    Operations.doComposeValueDyadic(x, y)(op.functions)
}

/**
  * The `Render` object provides functionality to render various value types as a formatted string,
  * along with a flag indicating whether the value could be rendered exactly or approximately.
  */
object Render {

  /**
    * Method to render a Value as a tuple of String and Boolean where the latter represents whether we were able
    * to render the value exactly or not.
    *
    * @param v     the Value to be rendered.
    * @param exact true if the Value is exact.
    * @return a tuple of String and Boolean.
    *         If the value is an Int or a Rational, then the Boolean returned is true; otherwise, it's false.
    */
  def renderValue(v: Value, exact: Boolean = true): (String, Boolean) =
    optionMap(v)(
      y => renderInt(y),
      x => optionMap(x)(
        // NOTE Render a Rational (not all Rationals can be rendered precisely in decimal format)
        renderRationalMaybeNonExact(exact),
        renderDoubleOrNaN
      )
    ).getOrElse(("<undefined>", true))

  private val renderDoubleOrNaN: PartialFunction[Option[Double], Option[(String, Boolean)]] = {
    // ASIDE Render a Double (all Doubles can be rendered precisely in decimal format)
    case Some(n) =>
      Some(renderDouble(n))
    case None =>
      None // ASIDE NaN
  }

  /**
    * Renders an integer as a tuple containing its string representation and a boolean flag indicating exact rendering.
    *
    * @param x the integer value to be rendered.
    * @return a tuple where the first element is the string representation of the integer and the second element is `true`,
    *         indicating it is rendered exactly.
    */
  private def renderInt(x: Int): (String, Boolean) = (x.toString, true)

  /**
    * Renders a `Rational` value as a tuple of its string representation and a boolean flag
    * indicating whether the value was rendered exactly or approximately.
    *
    * @param y     the `Rational` value to be rendered.
    * @param exact a boolean flag indicating whether the value should be rendered exactly.
    *              If `true`, the method attempts to render the value exactly; otherwise,
    *              it renders an approximate representation.
    * @return a tuple where the first element is the string representation of the `Rational` value and
    *         the second element is a boolean flag indicating whether the rendering was exact (`true`)
    *         or approximate (`false`).
    */
  private def renderRationalMaybeNonExact(exact: Boolean)(y: Rational): (String, Boolean) = {
    if (exact)
      renderRational(y)
    else
      (y.renderApproximate(100, Some(16)).stripLeading(), false)
  }

  /**
    * Add exact parameter.
    *
    * @param x the Rational value to be rendered.
    * @return a String.
    */
  private def renderRational(x: Rational): (String, Boolean) =
    x.renderConditional(true)

  /**
    * Renders a `Double` value as a tuple containing its string representation
    * and a boolean flag indicating that it is not rendered exactly.
    *
    * @param x the `Double` value to be rendered.
    * @return a tuple where the first element is the string representation of the `Double`
    *         and the second element is always `false`, indicating it is not rendered exactly.
    */
  private def renderDouble(x: Double): (String, Boolean) =
    (x.toString, false)
}

