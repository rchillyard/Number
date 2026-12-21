/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.Value.{fromDouble, fromInt, fromRational}
import com.phasmidsoftware.number.core.misc.FP.{optional, toTry}
import com.phasmidsoftware.number.core.misc.CoreExceptionWithCause
import com.phasmidsoftware.number.core.numerical.Field.convertToNumber
import com.phasmidsoftware.number.core.inner.RationalParser.parseComponents
import scala.annotation.tailrec
import scala.language.{implicitConversions, postfixOps}
import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.inner.Fuzziness.comparisonConfidence
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.withinWiggleRoom
import com.phasmidsoftware.number.core.numerical.GeneralNumber.normalizeRoot
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.{inverse, negate, one, rationalToNumber}
import com.phasmidsoftware.number.core.inner.Notation.{Asterisk, Ellipsis, sPlusMinus, withAsterisk}

import scala.collection.mutable
import scala.util.*

/**
  * This class models a Number, exact or fuzzy: it is exact when `fuzz` is `None` (#330). It can hold
  * a value of various types: Int, BigInt, Rational, Double. The representations are: Scalar,
  * Logarithmic, and NthRoot (with various subtypes). Until #330 the representation was described at
  * the abstract class GeneralNumber, which is now merged into this one, as is the trait Number (#823).
  * Numbers have a linear domain and all belong, directly or indirectly, to the set R (real numbers).
  *
  * NOTE until 1.14.0 an exact number was an `ExactNumber`, a sibling class. That class is gone, and
  * `ExactNumber` is now an object that builds and matches a `FuzzyNumber` with no fuzz. Where the two
  * classes behaved differently, this class still does, according to `fuzz`: each such method sends an
  * exact number to `ExactNumber`'s version, or to the `GeneralNumber` and `Number` methods the exact
  * class used. Those are to be unified one at a time, keeping only what leaves every result the same.
  *
  * TODO ensure that every Double calculation contributes fuzziness. (#331)
  *
  * NOTE it is not necessary to override compareTo because the operative method is signum for all Number comparisons,
  * and that is overridden here.
  *
  * NOTE equals and hashCode, defined below, compare the nominal value, the representation and the fuzz.
  * A fuzzy equality, such as compare(...)==0 or Same, cannot be equals: no hashCode could agree with it, and it
  * would widen the set of equal values. Fuzzy comparison belongs to compare and FuzzyEq (#332).
  *
  * @param nominalValue the (nominal) value of the Number, expressed as a nested Either type.
  * @param rep          the representation of the Number: valid representations are: PureNumber, Radian, and NatLog.
  * @param fuzz         the fuzziness of this Number.
  */
case class FuzzyNumber(nominalValue: Value, rep: Representation, fuzz: Option[Fuzziness[Double]]) extends Fuzz[Double] with Ordered[FuzzyNumber] with Numerical with Serializable {
  // NOTE what follows, down to the NOTE about GeneralNumber, was the trait Number, whose only
  // implementation this class became (#823). The trait's abstract declarations are gone, since this
  // class defines each of them; its concrete members are here. `Number` is now a deprecated alias.
  /**
    * Retrieves an optional Representation instance.
    *
    * @return `Some(representation)`.
    */
  def maybeRep: Option[Representation] = Some(rep)

  /**
    * Converts the current number instance into a pure number representation.
    * The conversion is based on the representation and fuzz values associated with the number.
    * NOTE that even if `this Number` is exact, the result may not be.
    *
    * @return A new instance of Number in pure number representation, performing the necessary conversion
    *         and scaling if required.
    */
  lazy val toPureNumber: FuzzyNumber = (rep, fuzz) match {
    case (PureNumber, _) =>
      this
    case (f, z) =>
      f.convert(nominalValue, PureNumber) match {
        case Some(value) =>
          FuzzyNumber.create(value, PureNumber, z)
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
    * Method to get the value of this Number as an Long.
    *
    * @return an Option of Long. If this Number cannot be converted to a Long, then None will be returned.
    */
  def toLong: Option[Long] =
    toNominalRational flatMap (_.maybeLong)

  /**
    * Negates the value of the instance conditionally based on the input parameter.
    *
    * @param cond A boolean parameter that determines whether to negate the value.
    *             If true, the negation function `makeNegative` is applied.
    *             Otherwise, the current instance is returned unchanged.
    * @return The negated value as a `Number` if the condition is true,
    *         or the current instance if the condition is false.
    */
  def negateConditional(cond: Boolean): FuzzyNumber =
    if (cond) makeNegative else this

  /**
    * Subtract n from this Number
    *
    * @param n another Number.
    * @return the difference of this and n.
    */
  def doSubtract(n: FuzzyNumber): FuzzyNumber =
    doAdd(negate(n))

  /**
    * Perform an exact scalar multiplication of this `Number` by the scale factor `x`.
    * Implemented by `doMultiple(Rational)` where you should consult NOTE
    *
    * @param x an Int.
    * @return a new Number which is this Number scaled by z.
    */
  def doMultiple(x: Int): FuzzyNumber =
    doMultiple(Rational(x))

  /**
    * Perform an exact scalar multiplication of this `Number` by the scale factor `r`.
    *
    * NOTE that numbers with `Logarithmic` representations cannot be scaled exactly in this way.
    *
    * @param r a Rational.
    * @return a new Number which is this Number scaled by z.
    */
  def doMultiple(r: Rational): FuzzyNumber =
    GeneralNumber.times(this, r)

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
    * Multiplies the current instance by another Field and returns the result.
    * Handles special cases such as multiplication with zero, one, or specific constants.
    *
    * NOTE the fuzz of the two operands is combined as if they were independent: an eager value cannot
    * know that `x` is the same quantity as `this`. A fuzzy quantity that occurs more than once in a
    * product belongs in an Expression, which collects it into a power first (#971).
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
    // NOTE until #956 an infinite real product was +∞ whatever the signs, so ln 0 / ln 2 was +∞.
    case (a, b@RealField(_)) if a.isInfinite || b.isInfinite =>
      if (a.signum * b.signum < 0) Constants.negInfinity else Constants.infinity
    case (a, b) if a.isInfinite || b.isInfinite =>
      Constants.infinity
    case (FuzzyNumber.zero, _) | (_, Constants.zero) =>
      Constants.zero
    case (FuzzyNumber.one, _) =>
      x
    case (_, Constants.one) =>
      RealField(this)
    case (FuzzyNumber.i, Constants.pi) | (FuzzyNumber.pi, Constants.i) =>
      Constants.iPi
    case (n, Constants.i) =>
      n.asComplex.rotate
    case (a@FuzzyNumber(va, fa, None), RealField(b@FuzzyNumber(vb, fb, None))) =>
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

  def power(p: FuzzyNumber): FuzzyNumber = p match {
    case FuzzyNumber.zero =>
      FuzzyNumber.one
    case FuzzyNumber.one =>
      this
    case FuzzyNumber.negOne =>
      inverse(this)
    case FuzzyNumber.two =>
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
  lazy val square: FuzzyNumber = this `doMultiply` this

  /**
    * Raise this Number to the power p.
    *
    * @param p a Field.
    * @return this Number raised to power p.
    */
  def power(p: Field): Field = p match {
    case RealField(n) =>
      RealField(doPower(n))
    // NOTE a positive x to the power a + ib is x^a e^(ib ln x): modulus x^a, angle b ln x radians.
    // Until #941 this passed b itself as a PureNumber angle, which ComplexPolar rejects (and which
    // was the wrong angle). Any other base is raised as a complex number.
    case c: BaseComplex if signum > 0 =>
      (FuzzyNumber.ln(this), Complex.convertToCartesian(c)) match {
        case (RealField(l), ComplexCartesian(a, b)) =>
          ComplexPolar(doPower(a), (b `doMultiply` l).scale(Radian))
        case _ =>
          ComplexCartesian(this).power(p)
      }
    case c: BaseComplex =>
      ComplexCartesian(this).power(c)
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
  lazy val getInverse: FuzzyNumber =
    FuzzyNumber.inverse(convertToNumber(normalize))

  /**
    * Method to determine the tangent of this Number.
    * The result will be a Number with PureNumber representation.
    * NOTE that not all cases have been tested.
    *
    * @return the tangent
    */
  lazy val tan: FuzzyNumber = {
    val y = scale(Radian)
    // NOTE an exact rational multiple of π keeps its exact angles. Anything else is Math.tan of the value
    // in radians, one operation (#893, #897): sin / cos combined their fuzz as independent, and understated
    // tan's by up to 1 - 1/√2.
    lazy val pure = FuzzyNumber.trigOfPure(this)(MonadicOperationTanPure)
    if (FuzzyNumber.isExactRational(y))
      y.nominalValue match { // CONSIDER modulating first. (#240)
        case Left(Right(r)) if r == Rational(1, 3) =>
          FuzzyNumber.root3
        case Left(Right(r)) if r == Rational(3, 4) || r == Rational(7, 4) =>
          negate(FuzzyNumber.one)
        case Left(Right(r)) if r == Rational(1, 4) || r == Rational(5, 4) =>
          FuzzyNumber.one
        case Left(Right(r)) if r == Rational(1, 6) =>
          inverse(FuzzyNumber.root3)
        case _ =>
          // NOTE tan(0), tan(½π) and the like: an exact sine over an exact cosine.
          val (s, c) = (y.sin, y.cos)
          if (s.fuzz.isEmpty && c.fuzz.isEmpty) s `doDivide` c else pure
      }
    else
      pure
  }

  /**
    * @return Some(this).
    */
  def asNumber: Option[FuzzyNumber] = Some(this)

  /**
    * Method to return this Number as a Complex.
    *
    * @return Complex(this) as appropriate.
    */
  lazy val asComplex: Complex = if (isImaginary)
    ComplexCartesian.fromImaginary(this)
  else if (isZero)
    ComplexCartesian(FuzzyNumber.zero)
  else
    ComplexPolar(this)


  // NOTE what follows, down to isExact, was the abstract class GeneralNumber, whose only subclass this
  // became when #330 removed the class ExactNumber. Its members now live here (#251), and its companion,
  // object GeneralNumber, keeps the arithmetic that exact and fuzzy numbers share.

  /**
    * Method to determine if this is a valid Number.
    * An invalid number has a value of form Left(Left(Left(None)))
    *
    * @return true if this is a valid Number
    */
  lazy val isValid: Boolean =
    maybeNominalDouble.isDefined

  /**
    *
    * @return true if the value of this GeneralNumber is one.
    */
  lazy val isUnity: Boolean =
    doSubtract(FuzzyNumber.one).isZero

  /**
    * Method to apply a function to this Number.
    *
    * @param f      a function Double=>Double.
    * @param dfByDx the first derivative of rep.
    * @return a Try[Number] which is the result of applying rep to this Number.
    */
  def applyFunc(f: Double => Double, dfByDx: Double => Double): Try[FuzzyNumber] =
    GeneralNumber.applyFunc(f, dfByDx)(this)

  /**
    * Method to get the nominalValue of this Number as a Rational.
    * If this is actually a Double, it will be converted to a Rational according to the implicit conversion from Double to Rational.
    * See Rational.convertDouble(x).
    *
    * @return an Option of Rational.
    */
  lazy val toNominalRational: Option[Rational] = maybeNominalRational

  /**
    * Method to get the nominalValue of this Number as an Int.
    *
    * @return an Option of Int. If this Number cannot be converted to an Int, then None will be returned.
    */
  lazy val toInt: Option[Int] = maybeInt

  /**
    * Method to get the nominalValue of this Number as an (optional) BigInt.
    * This will return Some(x) only if this is an Int, or a Rational with unit denominator.
    *
    * @return an Option of BigInt.
    */
  lazy val toBigInt: Option[BigInt] = nominalValue match {
    case Right(x) =>
      Some(BigInt(x))
    case Left(Right(r)) if r.isWhole =>
      Some(r.n)
    case _ =>
      None
  }

  /**
    * Method to get the nominalValue of this Number as an (optional) BigDecimal.
    * This returns Some(x) for an Int, for a Rational whose decimal expansion terminates, and for a
    * Double; None for a Rational that repeats, such as 1/3, and for no value at all.
    *
    * NOTE this used to say "only if this is an Int, or a Rational with unit denominator", which
    * the code had stopped doing; GeneralNumberSpec tests what it does (#336).
    *
    * @return an Option of BigDecimal.
    */
  lazy val toBigDecimal: Option[BigDecimal] = nominalValue match {
    case Right(x) =>
      Some(BigDecimal(x))
    case Left(Right(r)) =>
      r.toBigDecimal
    case Left(Left(Some(x))) =>
      Some(BigDecimal(x))
    case _ =>
      None
  }

  /**
    * @return true if this Number is equal to zero.
    */
  lazy val isInfinite: Boolean =
    GeneralNumber.isInfinite(this)

  /**
    * Method to determine if this Number is positive.
    * Use case: does the String representation not start with a "-"?
    *
    * @return true if this Number is greater than or equal to 0.
    */
  lazy val isPositive: Boolean =
    signum >= 0

  /**
    * Method to determine if this Number is actually represented as an Integer.
    *
    * NOTE testing the shape of the `Value` is sufficient to decide exactness too, because
    * `FuzzyNumber.apply` guarantees that a `Number` carrying fuzz has a `Double` nominal value.
    * See the INVARIANT recorded there (#682).
    *
    * @return true if exact and integral.
    */
  lazy val isInteger: Boolean = nominalValue match {
    case Right(_) =>
      true
    case _ =>
      false
  }

  /**
    * Method to determine if this Number is actually represented as a Rational.
    *
    * NOTE as for `isInteger` above: an `Int` or `Rational` nominal value implies exactness,
    * because a fuzzy Number always carries a `Double` (#682).
    *
    * @return true if exact and rational.
    */
  lazy val isRational: Boolean = nominalValue match {
    case Left(Right(_)) =>
      true
    case _ =>
      false
  }

  /**
    * Method to determine if this is an imaginary Number,
    * that's to say a number with negative nominalValue and SquareRoot as its representation.
    *
    * @return true if imaginary.
    */
  lazy val isImaginary: Boolean = rep match {
    case SquareRoot if Value.signum(nominalValue) < 0 =>
      true
    case _ =>
      false
  }

  /**
    * Negative of this Number.
    */
  lazy val makeNegative: FuzzyNumber =
    negate(this) //doMultiply(Number(-1))

  /**
    * Divide this Number by n.
    *
    * @param n another Number.
    * @return this quotient of this and n, i.e. this/n.
    */
  infix def doDivide(n: FuzzyNumber): FuzzyNumber = n.rep match {
    case Radian =>
      doMultiply(FuzzyNumber.inverse(n.scale(PureNumber)))
    case _ =>
      doMultiply(FuzzyNumber.inverse(n))
  }

  /**
    * Yields the square root of this Number.
    * The result will be exact.
    */
  lazy val sqrt: FuzzyNumber =
    FuzzyNumber.sqrt(this)

  /**
    * Method to determine the sine of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the sine of this.
    */
  lazy val sin: FuzzyNumber =
    FuzzyNumber.sin(this)

  /**
    * Method to determine the cosine of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the cosine.
    */
  lazy val cos: FuzzyNumber = {
    val y = scale(Radian)
    // NOTE an exact rational multiple of π is cos(x) = sin(x + ½π), which finds the exact angles.
    // Anything else is Math.cos of the value in radians (#897): computing it as the sine of
    // (½ - x/π) π rounded twice, so cos(1E6) was wrong by 1.95E-11.
    if (FuzzyNumber.isExactRational(y))
      FuzzyNumber.negate(negate(y) `doAdd` FuzzyNumber(Rational.half, Radian).makeNegative).sin
    else
      FuzzyNumber.trigOfPure(this)(MonadicOperationCosPure)
  }

  /**
    * Calculate the angle whose opposite length is y and whose adjacent length is this.
    *
    * @param y the opposite length
    * @return the angle defined by x = this, y = y
    */
  def atan(y: FuzzyNumber): FuzzyNumber =
    FuzzyNumber.atan(this, y)

  /**
    * Calculates the logarithm of the current number to the given base.
    *
    * @param b the base of the logarithm
    * @return the logarithm of the current number to the given base, or NaN if the calculation fails
    *         or the base is not positive or is one
    */
  def log(b: FuzzyNumber): FuzzyNumber =
    // NOTE this threw for any base not above one, though a base between zero and one is valid:
    // the log of 8 to the base ½ is -3 (#935).
    if (b.signum <= 0 || b.compare(one) == 0)
      FuzzyNumber.NaN
    else
      (this, b) match {
        case (y@FuzzyNumber(_, _, None), z@FuzzyNumber(_, _, None)) =>
          NoFuzz.log(y, z) getOrElse doLog(b)
        case _ =>
          doLog(b)
      }

  /**
    * Method to determine the natural log of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the natural log of this.
    */
  lazy val ln: Field =
    FuzzyNumber.ln(this)

  /**
    * Method to raise NatLog to the power of this number.
    * The result will be a Number with NatLog representation.
    *
    * @return the e to the power of this.
    */
  lazy val exp: FuzzyNumber =
    FuzzyNumber.exp(this)

  lazy val sinh: FuzzyNumber =
    FuzzyNumber.sinh(this)

  lazy val cosh: FuzzyNumber =
    FuzzyNumber.cosh(this)

  lazy val tanh: FuzzyNumber =
    FuzzyNumber.tanh(this)

  /**
    * Method to yield the absolute value of this Number.
    *
    * @return this if its positive, else - this.
    */
  lazy val abs: FuzzyNumber =
    negateConditional(signum < 0)

  /**
    * Method to create a new version of this, but with representation rep.
    * NOTE: the result will have the same absolute magnitude as this.
    * In other words,  in the case where rep differs from representation, the numerical value of the result's value will be different
    * from this value.
    *
    * @param f the new representation for the result.
    * @return a Number based on this and representation.
    */
  def scale(f: Representation): FuzzyNumber =
    if (f == rep)
      this
    else
      FuzzyNumber.scale(this, f).specialize

  /**
    * Perform a fuzzy comparison where we only require p confidence to know that this and other are effectively the same.
    *
    * NOTE: This method is used, although it doesn't appear so.
    *
    * @param other the Number to be compared with.
    * @param confidence the confidence expressed as a fraction of 1 (oneSigma would be a typical value).
    * @return -1, 0, 1 as usual.
    */
  def fuzzyCompare(other: FuzzyNumber, confidence: Double = comparisonConfidence): Int =
    FuzzyNumber.fuzzyCompare(this, other, confidence)

  /**
    * Method to derive a fuzziness that covers the discrepancy between this and other.
    *
    * @param other another Number: the ideal or target value.
    * @return an optional relative Fuzziness.
    */
  def asComparedWith(other: FuzzyNumber): Option[Fuzziness[Double]] =
    for {
      q <- doSubtract(other).toNominalDouble
      r <- other.scale(PureNumber).toNominalDouble
      p <- AbsoluteFuzz(math.abs(q) / 2, Box).relative(r)
    } yield p

  /**
    * Evaluate a dyadic operator on this and other, using either plus, times, ... according to the value of op.
    * NOTE: this and other must have been aligned by type so that they have the same structure.
    *
    * @param other the other operand, a Number.
    * @param rep   the representation to apply to the result.
    * @param op    the appropriate DyadicOperation.
    * @return a new Number which is result of applying the appropriate function to the operands this and other.
    */
  def composeDyadic(other: FuzzyNumber, rep: Representation)(op: DyadicOperation): Option[FuzzyNumber] =
    doComposeDyadic(other, rep)(op.functions)

  /**
    * Evaluate a monadic operator on this.
    *
    * CONSIDER the exact cases don't change the fuzziness at all. (#337)
    * But, if there is already fuzziness, then the monadic function should change it.
    *
    * @param rep the representation to apply to the result.
    * @param op the appropriate MonadicOperation.
    * @return a new Number which is result of applying the appropriate function to the operand this.
    */
  def transformMonadic(rep: Representation)(op: MonadicOperation): Option[FuzzyNumber] =
    Operations.doTransformValueMonadic(nominalValue)(op.functions) flatMap {
      case v@Right(_) =>
        Some(make(v, rep))
      case v@Left(Right(_)) =>
        Some(make(v, rep))
      case v =>
        // NOTE an exact Rational that no Double holds is rounded on its way to the operation's Double
        // function, and that rounding is the input's fuzz (#897): half an ULP, a Box, as #898 records it
        // for arithmetic. Near a zero of the function it is most of the result's fuzz: 355/113 is
        // within 2.7E-7 of π, where sin's relative error is ten million times its argument's.
        val conversionRounding: Option[Fuzziness[Double]] = nominalValue match {
          case Left(Right(r)) if !Rational.createExact(r.toDouble).toOption.contains(r) =>
            Some(AbsoluteFuzz(math.ulp(r.toDouble) / 2, Box))
          case _ =>
            None
        }
        make(v, rep) match {
          // NOTE creates a fuzzy number
          case n: FuzzyNumber =>
            for (t <- toNominalDouble; x <- n.toNominalDouble) yield n.make(Fuzziness.monadicFuzziness(op, t, x, fuzz orElse conversionRounding))
        }
    }

  /**
    * Evaluate a query operator on this.
    *
    * @param op the appropriate QueryOperation.
    * @return a Boolean.
    */
  def query[T](op: QueryOperation[T], defaultVal: => T): T =
    Operations.doQuery(nominalValue, op.getFunctions).getOrElse(defaultVal)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the representation will change.
    * This method does not need to be followed by a call to specialize.
    *
    * @param rep the representation.
    * @return a Number.
    */
  def make(rep: Representation): FuzzyNumber =
    make(nominalValue, rep)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the nominalValue will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the nominalValue.
    * @return a Number.
    */
  def make(v: Value): FuzzyNumber =
    make(v, rep)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the nominalValue will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the nominalValue.
    * @param rep Representation.
    * @return a Number.
    */
  def make(v: Int, rep: Representation): FuzzyNumber =
    make(Value.fromInt(v), rep)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the value.
    * @return a Number.
    */
  def make(v: Int): FuzzyNumber =
    make(v, rep)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value and the representation will change.
    * This method should be followed by a call to specialize.
    *
    * NOTE that this method is primarily used by doComposeDyadic
    *
    * @param r a Rational.
    * @param rep Representation.
    * @return a Number.
    */
  def make(r: Rational, rep: Representation): FuzzyNumber =
    make(Value.fromRational(r), rep)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value will change.
    * This method should be followed by a call to specialize.
    *
    * @param r the value.
    * @return a Number.
    */
  def make(r: Rational): FuzzyNumber =
    make(r, rep)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value and representation will change.
    * This method should be followed by a call to specialize.
    *
    * @param x the value (a Double).
    * @param rep Representation.
    * @return a Number.
    */
  def make(x: Double, rep: Representation): FuzzyNumber =
    make(Value.fromDouble(Some(x)), rep)

  /**
    * Method to "normalize" a number, that's to say make it a PureNumber.
    *
    * NOTE until #680 this also forced any fuzziness to be absolute, which is what made
    * `multiply(Field)` -- which is `doMultiply(n).normalize` -- disagree with `doMultiply` on the
    * style of the very same product. A fuzz is now written in the space its operation was
    * performed in: relative for a multiplication, absolute for an addition, whichever route is
    * taken.
    *
    * @return a new Number with representation of PureNumber but with the same magnitude as this.
    */
  lazy val normalize: Field = {
    def maybeIntValue: Option[Int] = Value.maybeInt(nominalValue)

    val z: Field = rep match {
      case PureNumber =>
        RealField(this)
      case NthRoot(2) if maybeIntValue.isDefined =>
        val ro1 = maybeIntValue.filter(_ > 0).flatMap(Rational.squareRoots.get).map(RealField(_))
        val ro2 = maybeIntValue.filter(_ > 0).map(_ => RealField(this))
        val ro3 = maybeIntValue.filter(_ < 0).filter(x => math.abs(x) <= Rational.maxSquare).map(_ => RealField(this))
        ro1 orElse ro2 orElse ro3 getOrElse normalizeRoot(this)
      case NthRoot(_) =>
        normalizeRoot(this)
      case Radian =>
        RealField(this) // Number.modulate(this) NOTE: we do modulation at other times
      case _ =>
        RealField(scale(PureNumber))
    }
    z match {
      case r@RealField(_) =>
        r
      case x: Complex =>
        x
      case x =>
        throw CoreException(s"normalize problem: $x")
    }
  }

  /**
    * Method to ensure that the value is within some representation-specific range.
    * In particular, Radian=based numbers are modulated to the range 0..2
    *
    * @return this or an equivalent Number.
    */
  lazy val modulate: FuzzyNumber =
    FuzzyNumber.modulate(this)

  /**
    * Return a Number which uses the most restricted type possible.
    * A Number based on a Double will yield a Number based on a Rational (if the conversion is exact).
    * A Number based on a Rational will yield a Number based on a BigInt (if there is a unit denominator).
    * A Number based on a BigInt will yield a Number based on a Int (if it is sufficiently small).
    *
    * @return a Number with the same magnitude as this.
    */
  //protected
  lazy val specialize: FuzzyNumber = nominalValue match {
    // ASIDE Int case
    case Right(_) =>
      this
    // ASIDE Rational cases
    case Left(Right(Rational(x, Rational.bigOne))) =>
      make(x)
    case Left(Right(_)) =>
      this
    case Left(Left(Some(x))) if x.isNaN =>
      FuzzyNumber.NaN
    // NOTE until #956 a negative infinity became FuzzyNumber.Infinity, which is positive.
    case Left(Left(Some(x))) if x.isInfinity && x < 0 =>
      FuzzyNumber(Value.fromRational(Rational.infinity.negate), PureNumber, None)
    case Left(Left(Some(x))) if x.isInfinity =>
      FuzzyNumber.Infinity
    // ASIDE Double case
    case d@Left(Left(Some(x))) =>
      // NOTE: here we attempt to deal with Doubles.
      // If a double can be represented by a BigDecimal with scale 0, 1, or 2 then we treat it as exact.
      // Otherwise, we will give it appropriate fuzziness.
      // In general, if you wish to have more control over this, then define your input using a String.
      // CONSIDER will this handle numbers correctly which are not close to 1? (#339)
      createNumberFromDouble(d, x)
    // ASIDE Invalid case
    case _ =>
      this
  }

  private def createNumberFromDouble(d: Value, x: Double): FuzzyNumber =
    if (fuzz.isDefined) this // already has fuzz — don't add more
    else Fuzziness.fuzzForDouble(x) match {
      // NOTE None means the policy considers x exact, which it can only conclude by forming the
      // exact Rational, so createExact succeeds here. The Failure case is defensive (#618).
      case None =>
        Rational.createExact(x) match {
          case Success(r) =>
            make(r)
          case Failure(_) =>
            FuzzyNumber(d, rep, None).addFuzz(Fuzziness.doublePrecision)
        }
      case Some(f) =>
        FuzzyNumber(d, rep, None).addFuzz(f)
    }

  /**
    * Make a copy of this FuzzyNumber but with additional fuzz given by rep.
    *
    * @param f the additional fuzz.
    * @return this but with fuzziness which is the convolution of fuzz and rep.
    */
  def addFuzz(f: Fuzziness[Double]): FuzzyNumber =
    FuzzyNumber.addFuzz(this, f)

  /**
    * Method to align the representations of this and x such that the resulting Numbers (in the tuple) each have the same representation.
    *
    * @param x the Number to be aligned with this.
    * @return a tuple of two Numbers with the same representation.
    */
  //protected
  def alignRepresentations(x: FuzzyNumber): (FuzzyNumber, FuzzyNumber) = rep match {
    case PureNumber =>
      (this, x.scale(rep))
    case _ =>
      (scale(x.rep), x)
  }

  /**
    * Method to align the types of this and x such that the resulting Numbers (in the tuple) each have the same structure.
    *
    * NOTE named `alignTypes` until 1.13.0 (#340). It sits directly beside `alignRepresentations`,
    * and the two align different axes: that one moves both Numbers onto a common `Representation`,
    * this one onto a common `Value` shape (Invalid, Double, Rational, Int). "Types" did not say
    * which, and next to its neighbour it read as though it were the general case of it.
    *
    * @param q the Number to be aligned with this.
    * @return a tuple of two Numbers, the first of which will be the more general type:
    *         (Invalid vs. Double, Double vs. Rational, Rational vs. Int).
    */
  //protected
  def alignValueTypes(q: FuzzyNumber): (FuzzyNumber, FuzzyNumber) = q match {
    case x: FuzzyNumber =>
      nominalValue match {
        // ASIDE this is an invalid Number: return a pair of invalid numbers
        case Left(Left(None)) =>
          (this, this)
        // ASIDE this nominalValue is a real Number: convert x to a Number based on real.
        case Left(Left(Some(_))) =>
          x.nominalValue match {
            // ASIDE x's nominalValue is invalid: swap the order so the the first element is invalid
            case Left(Left(None)) =>
              x.alignValueTypes(this)
            // ASIDE otherwise: return this and x re-cast as a Double
            // NOTE `specialize` is load-bearing here, and not only for NaN and Infinity. It sends
            // the re-cast Double through `createNumberFromDouble`, which applies
            // `Fuzziness.fuzzForDouble`: a decimal of more than two places is taken to be uncertain
            // in its last digit. So `Number("3.142")`, an exact Rational while it stays one,
            // becomes 3.142 +- 0.0005 the moment it meets a Double -- which is what makes
            // `isProbablyZero` true for 3.142 - pi. Since #682 a fuzzy number always carries a
            // Double, so this branch is now taken for every exact Rational meeting a fuzzy number
            // rather than only for the ones already Double-backed, and that convention applies
            // more widely than it used to. See FuzzinessSpec's "be likely for 5.0040".
            case _ =>
              (this, FuzzyNumber.prepare(x.maybeNominalDouble.map(y => make(y, x.rep, x.fuzz).specialize)))
          }
        // ASIDE this nominalValue is a Rational:
        case Left(Right(_)) =>
          x.nominalValue match {
            // ASIDE x's nominalValue is a real Number:
            //  swap the order so that the first element is the real number
            case Left(Left(_)) =>
              x.alignValueTypes(this)
            // ASIDE otherwise: return this and x re-cast as a Rational
            case _ =>
              (this, x.make(x.maybeNominalRational.getOrElse(Rational.NaN)).specialize)
          }
        // ASIDE this nominalValue is an Int:
        case Right(_) =>
          x.nominalValue match {
            // ASIDE x's nominalValue is a BigInt, Rational or real Number:
            //  swap the order so that the first element is the BigInt/Rational/real number
            case Left(_) =>
              x.alignValueTypes(this)
            // ASIDE otherwise: return this and x re-cast as an Int
            case _ =>
              (this, x.make(x.maybeInt.getOrElse(0), x.rep).specialize)
          }
      }
  }

  /**
    * An optional Rational that corresponds to the nominalValue of this Number (but ignoring the representation).
    * A Double nominalValue is not converted to a Rational since, if it could be done exactly, it already would have been.
    */
  def maybeNominalRational: Option[Rational] = Value.maybeRational(nominalValue)

  /**
    * An optional Double that corresponds to the nominalValue of this Number (but ignoring the representation).
    * If
    *
    * @return Some(x) if nominalValue can be converted properly to a Double, otherwise None.
    */
  def maybeNominalDouble: Option[Double] =
    Value.maybeDouble(nominalValue)

  /**
    * Method to return this ExactNumber as a RealField.
    *
    * @return Some(RealField(this)).
    */
  def asReal: Option[RealField] = Some(RealField(this))

  /**
    * The one equality for every `GeneralNumber`, exact or fuzzy (#824).
    *
    * Two numbers are equal when they have the same representation, the same fuzz, and nominal values
    * that are numerically identical, whatever the shape of `Value` each is held in: `Right(1)`, a
    * `Rational` of one and a `Double` of `1.0` are all the same nominal value. The comparison is exact,
    * never a tolerance, so `hashCode` can follow it.
    *
    * NOTE before 1.14.0 an exact number was a separate class, `ExactNumber` (#330). Before #824, it had its own `equals`, which accepted
    * only another `ExactNumber` and compared values with `Value.isEqual`, while this one compared the
    * `Value`s structurally. So `ExactNumber(1) == FuzzyNumber(1, PureNumber, None)` was false the one
    * way round and true the other, and `ExactNumber(1)` and an `ExactNumber` holding `1.0` were equal
    * with different hash codes.
    *
    * NOTE a fuzzy equality, such as `compare(...) == 0`, cannot be `equals`: no hash code could agree
    * with it. Fuzzy comparison belongs to `compare` and `FuzzyEq` (#332).
    *
    * @param other the other Any.
    * @return true if this and other are the same number.
    */
  override def equals(other: Any): Boolean = other match {
    case that: FuzzyNumber =>
      (that `canEqual` this) &&
          rep == that.rep &&
          fuzz == that.fuzz &&
          GeneralNumber.sameNominalValue(nominalValue, that.nominalValue)
    case _ =>
      false
  }

  /**
    * @return a hash code consistent with `equals`: built from the representation, the fuzz, and
    *         the nominal value as a `Double`, which is the same for every shape that `equals` treats
    *         as the same value.
    */
  override def hashCode(): Int = {
    val state = Seq(GeneralNumber.nominalValueHash(nominalValue), rep.hashCode(), fuzz.hashCode())
    state.foldLeft(0)((a, b) => 31 * a + b)
  }

  /**
    * Evaluate a dyadic operator on this and other, using the various functions passed in.
    * NOTE: this and other must have been aligned by type so that they have the same structure.
    *
    * @param other     the other operand, a Number.
    * @param rep       the representation to apply to the result.
    * @param functions the tuple of four conversion functions.
    * @return a new Number which is result of applying the appropriate function to the operands this and other.
    */
  private def doComposeDyadic(other: FuzzyNumber, rep: Representation)(functions: DyadicFunctions): Option[FuzzyNumber] = {
    val vo: Option[Value] = Operations.doComposeValueDyadic(nominalValue, other.nominalValue)(functions)
    for (v <- vo) yield make(v, rep) // CONSIDER what about extra fuzz? (#341)
  }

  /**
    * Computes the logarithm of the current number to the specified base.
    *
    * @param b the base of the logarithm; must be a positive number not equal to 1
    */
  private def doLog(b: FuzzyNumber) =
    (FuzzyNumber.ln(this) `divide` FuzzyNumber.ln(b)).asNumber.getOrElse(FuzzyNumber.NaN)

  /**
    * An optional Int that corresponds to the nominalValue of this Number (but ignoring the representation).
    */
  private lazy val maybeInt: Option[Int] = Value.maybeInt(nominalValue)

  // NOTE what follows was FuzzyNumber's own.

  /**
    * Method to determine if this NumberLike object is exact.
    * For instance, Number.pi is exact, although if you converted it into a PureNumber, it would no longer be exact.
    *
    * @return true if this NumberLike object is exact in the context of No representation, else false.
    */
  lazy val isExact: Boolean =
    fuzz.isEmpty

  /**
    * Method to determine if this FuzzyNumber is equivalent to another Numerical (x).
    *
    * @param x the other numerical.
    * @return true if they are the same, otherwise false.
    */
  def isSame(x: Numerical, confidence: Double): Boolean =
    if (fuzz.isEmpty) NoFuzz.isSame(this, x, confidence)
    else x match {
      case RealField(n) =>
        isSame(n, confidence)
      case n: FuzzyNumber =>
        fuzzyCompare(n, confidence) == 0
      case c: Complex =>
        c.isSame(RealField(this), confidence)
    }

  /**
    * Method to force the fuzziness of this FuzzyNumber to be absolute.
    *
    * NOTE the CONSIDER that stood here asked why we make the fuzziness absolute, and #680's
    * answer is that `normalize` should not: a multiplication is performed in relative space and
    * an addition in absolute space, and the result is written in the space it was computed in,
    * by both routes alike. This method remains for a caller that wants the absolute form, but
    * `GeneralNumber.normalize` no longer calls it (#333).
    *
    * @return the same FuzzyNumber but with absolute fuzziness.
    */
  lazy val normalizeFuzz: FuzzyNumber = this match {
    case FuzzyNumber(value, representation, maybeFuzz) =>
      val relativeFuzz = for {
        x <- toNominalDouble
        fuzz <- maybeFuzz
        normalized <- fuzz.normalize(x, relative = false)
      } yield normalized
      FuzzyNumber(value, representation, relativeFuzz)
  }

  /**
    *
    * @return either this Number or a simplified Number.
    */
  lazy val simplify: FuzzyNumber = fuzz match {
    case None =>
      NoFuzz.simplify(this)
    case _ =>
      rep match {
        case NthRoot(_) => scale(PureNumber)
        case _ => this
      }
  }

  /**
    * Add a Number to this FuzzyNumber.
    *
    * @param x the addend.
    * @return the sum.
    */
  infix def doAdd(x: FuzzyNumber): FuzzyNumber =
    GeneralNumber.plus(this, x)

  /**
    * Multiply a Number by this FuzzyNumber.
    *
    * @param x the multiplicand.
    * @return the product.
    */
  infix def doMultiply(x: FuzzyNumber): FuzzyNumber =
    GeneralNumber.times(this, x)

  /**
    * Raise this Number to the power p.
    * NOTE this method can be eliminated but the unit tests will be a little off. Need to understand exactly why.
    *
    * @param p a Number.
    * @return this Number raised to power p.
    */
  def doPower(p: FuzzyNumber): FuzzyNumber =
    if (fuzz.isEmpty) GeneralNumber.power(this, p)
    else FuzzyNumber.power(this, p)

  /**
    * Method to compare this FuzzyNumber with another Number.
    *
    * NOTE it appears that this method can be eliminated but the unit tests would not work without it.
    * Presumably, this is because the implicit equality checks in ScalaTest invoke compare. (?)
    *
    * @param other the other Number.
    * @return -1, 0, or 1 according to whether x is <, =, or > y.
    */
  // NOTE an exact number and a fuzzy one share one path since #880, which gave the fuzzy path
  // the NaN and Euler checks it lacked.
  def compare(other: FuzzyNumber): Int =
    fuzzyCompare(other, comparisonConfidence)

  /**
    * NOTE this method can be eliminated but the compare query operation doesn't appear to take fuzziness into account.
    *
    * @return true if this Number is equivalent to zero with at least 50% confidence.
    */
  lazy val isZero: Boolean =
    isProbablyZero()

  /**
    * Method to determine the sense of this number: negative, zero, or positive.
    * If this FuzzyNumber cannot be distinguished from zero with better than evens confidence, then
    *
    * NOTE an exact number used to take the companion's signum(x), which is now folded in here (#355). For one, isProbablyZero is just
    * GeneralNumber.isZero, so signum() gives the same answer, which #330 measured on every representation.
    *
    * @return an Int which is negative, zero, or positive according to the magnitude of this.
    */
  lazy val signum: Int =
    signum()

  /**
    * Method to determine the sense of this number: negative, zero, or positive.
    * If this FuzzyNumber cannot be distinguished from zero with p confidence, then
    *
    * @param confidence the confidence desired.
    * @return an Int which is negative, zero, or positive according to the magnitude of this.
    */
  def signum(confidence: Double = comparisonConfidence): Int =
    if (isProbablyZero(confidence)) 0 else query(QueryOperationSignum, 0)

  /**
    * @param confidence the confidence desired. Ignored if isZero is true.
    * @return true if this Number is equivalent to zero with at least p confidence.
    */
  def isProbablyZero(confidence: Double = comparisonConfidence): Boolean =
    GeneralNumber.isZero(this) || (for (f <- fuzz; x <- toNominalDouble) yield withinWiggleRoom(confidence, f, x)).getOrElse(false)

  @deprecated("use thresholdConfidence, which is the same quantity (#886)", "1.14.0")
  def probabilityOfZero: Option[Double] =
    for {
      f <- fuzz
      x <- Value.maybeDouble(nominalValue)
    } yield f.thresholdConfidence(x)

  def thresholdConfidence: Option[Double] =
    for {
      f <- fuzz
      x <- Value.maybeDouble(nominalValue)
    } yield f.thresholdConfidence(x)

  /**
    * Evaluate a dyadic operator on this and other, using either plus, times, ... according to the value of op.
    * NOTE: this and other must have been aligned by type so that they have the same structure.
    *
    * @param other        the other operand, a Number.
    * @param rep          the representation to apply to the result.
    * @param op           the appropriate DyadicOperation.
    * @param independent  true if the fuzziness of the operands are independent.
    * @param coefficients an optional Tuple representing the coefficients to scale the fuzz values by.
    *                     For a power operation such as x to the power of y, these will be y/x and ln x respectively.
    *                     For addition or multiplication, they will be 1 and 1.
    * @return a new Number which is result of applying the appropriate function to the operands this and other.
    */
  def composeDyadicFuzzy(other: FuzzyNumber, rep: Representation)(op: DyadicOperation, independent: Boolean, coefficients: Option[(Double, Double)]): Option[FuzzyNumber] =
    for (n <- composeDyadic(other, rep)(op); t1 <- this.toNominalDouble; t2 <- other.toNominalDouble) yield {
      val zeroProduct = op == DyadicOperationTimes && (n.toNominalDouble contains 0.0)
      // NOTE a product of zero has no relative fuzz to state -- the ratio is infinite -- so
      // this one case propagates in absolute space instead, where d(xy) = y.dx (+) x.dy.
      // Before #680 it produced RelativeFuzz(Infinity), or, where the product underflowed to
      // zero, a relative fuzz asserting that the result was exactly zero.
      // NOTE an exponent of zero is the same problem: its relative fuzz is infinite, and the power
      // rule's y.ln(x).(dy/y) became 0 times infinity, so 2^(0 ± 0.01) had a NaN fuzz (#958). In
      // absolute space d(x^y) = y.x^(y-1).dx (+) x^y.ln|x|.dy, which at y = 0 is ln|x|.dy.
      val zeroExponent = op == DyadicOperationPower && t2 == 0.0 && t1 != 0.0
      val relative = if (zeroProduct || zeroExponent) false else !op.absolute
      val cs = if (zeroProduct) Some((t2, t1)) else if (zeroExponent) Some((0.0, math.log(math.abs(t1)))) else coefficients
      val q = Fuzziness.dyadicFuzziness(op, t1, t2, n.nominalValue, relative, independent, cs)(fuzz, other.fuzz)
      // NOTE with neither operand fuzzy there is no fuzz to carry, and the result is exact (#824).
      // NOTE 0^y is 0 for y > 0 and infinite for y < 0, so a zero base with an exponent whose
      // nominal value is zero and whose fuzz spans it has no value to state: x^y has no limit
      // at (0, 0). This is IEEE 754's powr(0, 0), NaN. Before #958 it was 1, to machine precision.
      if (op == DyadicOperationPower && t1 == 0.0 && t2 == 0.0 && other.fuzz.isDefined)
        FuzzyNumber.NaN
      else q match {
        case Some(_) =>
          FuzzyNumber(n.nominalValue, n.rep, q)
        case None =>
          FuzzyNumber(n.nominalValue, n.rep, None)
      }
    }

  /**
    * Render this FuzzyNumber as a String representation, as the strict-GUM setting says
    * (`Notation.strictGum`, #856).
    *
    * @return a String representation of this FuzzyNumber.
    */
  lazy val render: String =
    if (fuzz.isEmpty) NoFuzz.render(this)
    else renderWith(Notation.strictGum)

  /**
    * Render this FuzzyNumber, with the strict-GUM setting given rather than read (#856).
    *
    * Not strict, a Gaussian fuzz is stated and a Box or Trapezoid is marked with an asterisk, at the
    * places that never understate it (#874); a relative fuzz above 0.01% is a percentage. Strict,
    * every fuzz is stated, as the GUM does, and there is no asterisk.
    *
    * @param strict whether to state every fuzz rather than mark a Box (see `Notation.strictGum`).
    * @return a String representation of this FuzzyNumber.
    */
  private[number] def renderWith(strict: Boolean): String = {
    // NOTE the rendering of every number but a fuzzy power of e.
    def renderValue: String = {
    val sb = new mutable.StringBuilder()
    lazy val valueAsString = Value.valueToString(nominalValue, skipOne = false, exact = fuzz.isEmpty, strict)
    // A Box or Trapezoid marked with an asterisk: the value, to as many places as the fuzz allows.
    // An asterisk reads back as ±½ unit in the last place shown (Fuzziness.halfLastPlace), so the
    // places are the most whose half unit covers the fuzz's half-width, Fuzziness.markedPlaces: the
    // asterisk never understates the fuzz (#874). Notation.renderMarked writes them, in scientific
    // notation where a stated value would be (#857) or where the places are negative. The value is
    // the Double's shortest decimal, as AbsoluteFuzz.embed takes it for a stated value. None where
    // the fuzz has no absolute magnitude to read, or is too coarse to mark.
    //
    // NOTE until #874 the places came from Fuzziness.decimalPlaces, the nearest decade, so an
    // asterisk could claim up to √10 less fuzz than there was: 2.5 + 2.5 rendered
    // "5.000000000000000*" for a fuzz of 8E-16, where a half unit there is 5E-16. It is
    // "5.00000000000000*" now. The places come from the half-width, not the wiggle, which for a Box
    // is half of that (#870).
    //
    // NOTE until #591 the digits were the Double's shortest decimal form, whatever the fuzz, so the
    // asterisk claimed whatever the value's own length implied: 2.5 + 2.5 with a fuzz of 8E-16
    // rendered "5.0*", which parses as 5.0 ± 0.05; and e × 2 lost its last digit, as
    // "5.43656365691809*", which the #334 NOTE below complains of. From #591 until #874 they were
    // "5.000000000000000*" and "5.436563656918090*".
    //
    // NOTE a local def rather than a private method, so that the type diagram does not count it.
    def markedDigits(f: Fuzziness[Double]): Option[String] =
      for {
        x <- toNominalDouble
        if x.isFinite
        m <- f.normalize(x, relative = false) collect { case AbsoluteFuzz(m: Double, _) => m }
        places <- Fuzziness.markedPlaces(m)
        shortest = new java.math.BigDecimal(x.toString)
        // NOTE an asterisk needs at least a units digit, in the mantissa where the value is written in
        // scientific notation; a coarser fuzz is stated instead (#874). Marked, 1.* + 2.*, which is
        // 3 ± 1, would be "0.*E+01", and 50 ± 2 would be "5.*E+01". So would a mark that rounds the
        // value away altogether, as 0.3 ± 0.4 would be "0.*".
        if places >= (if Notation.useScientific(x) then shortest.scale - shortest.precision + 1 else 0)
        if x == 0 || shortest.setScale(places, java.math.RoundingMode.HALF_EVEN).signum != 0
        // NOTE where the places cut into the shortest decimal, the Double's exact value is rounded
        // instead, so that a tie in the shortest form is broken by the digits beyond it: e is
        // 2.718281828459045, which rounds half-even to 2.71828182845904 at fourteen places,
        // although e itself, and the Double, are 2.71828182845904509... (#874).
      } yield Notation.renderMarked(if places < shortest.stripTrailingZeros.scale then new java.math.BigDecimal(x) else shortest, places)

    // NOTE a Box or Trapezoid no wider than double-precision noise is marked "≈", which claims the
    // noise threshold, four unit roundoffs, and is written as the shortest decimal within it (#900).
    // A local def rather than a private method, as markedDigits is.
    def approximateDigits(f: Fuzziness[Double]): Option[String] =
      for {
        x <- toNominalDouble
        if x != 0.0 && x.isFinite
        m <- f.normalize(x, relative = false) collect { case AbsoluteFuzz(m: Double, _) => m }
        threshold = Fuzziness.minimumStatableFuzzAt(x).toDouble
        // NOTE a hair of tolerance, so that a fuzz set to the threshold itself, as "0.3≈" parses to,
        // is not lost to the rounding of converting it between relative and absolute.
        if m <= threshold * (1 + 1E-9)
      } yield Notation.renderApproximately(new java.math.BigDecimal(x), threshold)

    // NOTE a local def rather than a private method, as markedDigits is.
    def isPercentage(f: Fuzziness[Double]): Boolean = f match {
      case r: RelativeFuzz[Double] @unchecked => r.rendersAsPercentage
      case _ => false
    }

    val z = fuzz match {
      // NOTE the shape decides, not the size (#874): a Gaussian is always stated, as the GUM states
      // it, and a Box or Trapezoid is always marked. A relative fuzz above 0.01% keeps its
      // percentage, as getQualifiedString writes it. Until #874 every shape was marked at or below
      // Fuzziness.minimumStatableFuzzAt and stated above it; that threshold was a magnitude in the
      // value's own units, which was the answer to the CONSIDER of #334.
      //
      // NOTE strict, every fuzz is stated however fine it is, so 1 + π shows its rounding noise, as
      // 4.14159265358979300[52], rather than hiding it behind an asterisk (#856).
      case Some(f) if strict || f.shape == Gaussian || isPercentage(f) =>
        f.getQualifiedString(toNominalDouble.getOrElse(0.0))
      case Some(f) =>
        approximateDigits(f) orElse markedDigits(f) match {
          case Some(w) =>
            true -> w
          case None if toNominalDouble.exists(_.isFinite) =>
            f.getQualifiedString(toNominalDouble.getOrElse(0.0))
          case None =>
            true -> withAsterisk(valueAsString.replace(Ellipsis, ""))
        }
      case None =>
        true -> valueAsString
    }
    val ww = z match {
      case (true, s) =>
        s
      case (false, s) =>
        valueAsString + sPlusMinus + s
    }
    // TODO Improve this. (#335)
    //  Currently, this is a hack but other places essentially do this same thing but I'm having a hard time merging the appropriate code.
    // NOTE strict, a stated "0[5]" stays as it is: it is the asterisk this would make (#856).
    val w = if strict then ww else ww.replaceAll("""0\[5]""", Asterisk)

    rep match {
      case Logarithmic(_) =>
        sb.append(rep.render(w))
      case Scalar(_) =>
        sb.append(w)
        sb.append(rep.toString)
      case InversePower(_) =>
        sb.append(rep.render(w))
      case _ =>
        throw CoreException(s"representation is not matched: $rep")
    }
    sb.toString
    }

    // NOTE a power of e whose exponent is fuzzy renders as its value (#873): e∧(1 + ln 2), from e x 2,
    // rendered "𝜀∧1.693147180559945≈", which no reader takes for 2e. An exact exponent keeps 𝜀∧y.
    if (rep == NatLog && fuzz.nonEmpty) scale(PureNumber).renderWith(strict)
    else renderValue
  }

  /**
    * Show this FuzzyNumber in a human-friendly manner.
    * If render produces a `*`-style result (e.g. "9.81*"), that is already
    * human-friendly and is returned as-is.
    * Otherwise, computes a percentage form with the value rounded to appropriate
    * significant figures (e.g. "0.785±2%"). Returns whichever of render or
    * percentage form is shorter — this favours precise Gaussian notation
    * (e.g. "1836.15267343(11)") over a verbose percentage equivalent, while
    * still preferring percentage for values with excessive double-precision digits.
    * Falls back to render if percentage conversion is not possible.
    *
    * @return a String
    */
  override lazy val show: String = fuzz match
    // NOTE an exact number's render already writes a vulgar fraction, so the separate exact show, which
    // looked for one first, gave the same answer on every representation (#330).
    case None =>
      render
    case Some(f) =>
      val rendered = render
      if rendered.contains('*') then
        rendered
      else
        val v = toNominalDouble.getOrElse(0.0)
        f.normalize(v, relative = true) match
          case Some(relFuzz) =>
            val tolerance = relFuzz.wiggle()
            val valueStr = FuzzyNumber.roundToSigFigs(v, FuzzyNumber.sigFigsForTolerance(tolerance))
            val percentageForm = s"$valueStr$sPlusMinus${relFuzz.asPercentage}"
            if percentageForm.length < rendered.length then percentageForm
            else rendered
          case None =>
            rendered

  /**
    * An exact number in its own notation (`NoFuzz.toString`); a fuzzy one in the case-class form
    * it has always had.
    *
    * @return a String.
    */
  override lazy val toString: String =
    if (fuzz.isEmpty) NoFuzz.toString(this)
    else scala.runtime.ScalaRunTime._toString(this)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Both the nominalValue and the representation will be changed.
    *
    * NOTE this used to give a separate class, `ExactNumber`, when there was no fuzz (#824); since
    * #330 an exact number is a `FuzzyNumber` whose fuzz is `None`, so the copy simply keeps the fuzz.
    *
    * @param v the nominalValue.
    * @param rep the representation.
    * @return a FuzzyNumber with this fuzz.
    */
  def make(v: Value, rep: Representation): FuzzyNumber =
    FuzzyNumber(v, rep, fuzz)

  /**
    * Make a copy of this Number, with the same nominalValue and representation but with a different nominalValue of fuzziness.
    *
    * @param fo the (optional) fuzziness.
    * @return a Number.
    */
  def make(fo: Option[Fuzziness[Double]]): FuzzyNumber = fo match {
    case Some(_) =>
      FuzzyNumber(nominalValue, rep, fo)
    case None =>
      FuzzyNumber(nominalValue, rep, None)
  }

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the nominalValue and representation will change.
    * This method should be followed by a call to specialize.
    *
    * @param v  the nominalValue (a Double).
    * @param rep Representation.
    * @param fo optional fuzz.
    * @return a FuzzyNumber, or an ExactNumber if `fo` is `None` (#824).
    */
  def make(v: Double, rep: Representation, fo: Option[Fuzziness[Double]]): FuzzyNumber = fo match {
    case Some(_) =>
      FuzzyNumber(Value.fromDouble(Some(v)), rep, fo)
    case None =>
      FuzzyNumber(Value.fromDouble(Some(v)), rep, None)
  }
}

/**
  * The `FuzzyNumber` companion object provides operations and utilities for working with
  * fuzzy numbers, enabling probabilistic and inexact computations. It includes
  * methods for comparison, arithmetic, and adding fuzziness to numbers.
  */
object FuzzyNumber {

  /**
    * Constructs a new FuzzyNumber based on the provided nominal value, representation, and optional fuzziness.
    *
    * INVARIANT: a `FuzzyNumber` whose `fuzz` is defined always carries a `Double` nominal value.
    *
    * A fuzzy number is a measurement, not a point on the number line, so the `Int` and `Rational`
    * shapes of `Value` have no meaning for it: `Number("9.8*")` is 9.8 +- 0.05, which is just as
    * likely to be 9.80 as 49/5, and recording it as 49/5 asserts a precision that was never
    * measured. Keeping that invariant here is what lets `isExact`, `isRational` and `isInteger`
    * mean what their scaladoc says, and it is what makes the shape of a `Value` usable as evidence
    * of exactness elsewhere -- see `GeneralNumber.transformMonadic`, whose Rational branch used to
    * carry a fuzz across untransformed (#679).
    *
    * NOTE this generalises the conditional rule introduced in 1.10.1 (`exceedsPrecision`), which
    * converted a fuzzy Rational to a Double only when the Rational was finer than the fuzz
    * warranted. That left the ordinary case -- a coarse Rational such as 19/2 -- claiming to be
    * rational, which is #682. `Rational.exceedsPrecision` is left in place: it is public, tested,
    * and removing it would break binary compatibility for no gain.
    *
    * @param nominalValue   the central value of the FuzzyNumber, represented as a Value.
    * @param representation the Representation associated with the FuzzyNumber, which may influence its properties or behavior.
    * @param fuzz           an optional Fuzziness[Double] representing uncertainty or variability around the nominal value.
    *                       If defined, the nominal value is widened to a Double.
    * @return a new instance of FuzzyNumber that encapsulates the provided parameters and applies
    *         any necessary adjustments for fuzziness.
    */
  def apply(nominalValue: Value, representation: Representation, fuzz: Option[Fuzziness[Double]]): FuzzyNumber = fuzz match {
    case Some(f) =>
      val v = Value.fromDouble(Value.maybeDouble(nominalValue))
      new FuzzyNumber(v, representation, Some(atLeastHalfUlp(v, f)))
    case None =>
      new FuzzyNumber(nominalValue, representation, fuzz)
  }

  /**
    * Widen `f` so that it is never finer than half an ULP of `v`, which is the floor below which a
    * stated uncertainty is not merely optimistic but unrepresentable (#666).
    *
    * A `Double` says nothing about where in its own interval the true value lies, so a fuzz narrower
    * than half the spacing of the doubles at this magnitude claims to know something the
    * representation threw away. Before this, a `FuzzyNumber` kept the fuzz it was given at the
    * magnitude where it was created, and arithmetic that moved it to a much larger magnitude left
    * that fuzz untouched: adding two exact integers to a fuzzy double moved the value from about
    * -6.8 to about 740558 while the fuzz stayed at AbsoluteFuzz(1.7E-14), which at 740558 is 7000
    * times finer than one ULP. Additive associativity failed on the fuzz rather than the arithmetic,
    * since `(a + b) + c` and `a + (b + c)` round at different points and land on adjacent doubles --
    * a legitimate difference that a fuzz this narrow could not call the same number.
    *
    * This is a FLOOR, not a model of the error. Each operation's own error analysis -- the
    * generalized power rule, the convolutions in `Fuzziness.combine` -- sits on top of it and is
    * what gives an answer wider than this wherever the inputs justify one. The floor only forbids
    * the answer from being narrower than the `Double` it is written in.
    *
    * Style and shape are preserved, so a relative fuzz stays relative: raising it is the only
    * change. A zero, infinite or NaN value has no meaningful ULP floor and is left alone.
    *
    * @param v the Value, which is a Double by the invariant above.
    * @param f the fuzz as the caller computed it.
    * @return f, or a widened f of the same style and shape.
    */
  private def atLeastHalfUlp(v: Value, f: Fuzziness[Double]): Fuzziness[Double] =
    Value.maybeDouble(v) match {
      // NOTE not x.isNaN: since #823 merged object Number here, its implicit convertDouble is in lexical
      // scope and beats Predef's RichDouble, so x.isNaN made a Number of x, which recursed back here.
      case Some(x) if x != 0.0 && java.lang.Double.isFinite(x) =>
        val floor = math.ulp(x) / 2
        f match {
          case AbsoluteFuzz(m, shape) if m < floor =>
            AbsoluteFuzz(floor, shape)
          case RelativeFuzz(t, shape) if t * math.abs(x) < floor =>
            RelativeFuzz(floor / math.abs(x), shape)
          case _ =>
            f
        }
      case _ =>
        f
    }

  /**
    * Round a Double value to the given number of significant figures, returning a String.
    *
    * @param value   the value to round.
    * @param sigFigs the number of significant figures.
    * @return a String representation rounded to sigFigs significant figures.
    */
  def roundToSigFigs(value: Double, sigFigs: Int): String =
    if value == 0.0 then "0"
    else
      val magnitude = math.floor(math.log10(math.abs(value))).toInt
      val scale = math.pow(10, sigFigs - 1 - magnitude)
      val rounded = math.round(value * scale).toDouble / scale
      val decimals = math.max(0, sigFigs - 1 - magnitude)
      s"%.${decimals}f".format(rounded)

  /**
    * Calculate the appropriate number of significant figures to display given a relative tolerance.
    * We show enough figures so the last digit is uncertain — i.e. 1 extra sig fig beyond the uncertainty.
    *
    * @param tolerance the relative tolerance (e.g. 0.02 for 2%).
    * @return the number of significant figures to display (minimum 1).
    */
  def sigFigsForTolerance(tolerance: Double): Int =
    if tolerance <= 0 then 6 // fallback for zero or negative tolerance
    else math.max(1, -math.floor(math.log10(tolerance)).toInt + 1)

  /**
    * Definition of concrete (implicit) type class object for FuzzyNumber being Fuzzy.
    */
  implicit object NumberIsFuzzy extends Fuzzy[FuzzyNumber] {
    /**
      * Method to determine if x1 and x2 can be considered the same with a probability of p.
      *
      * @param confidence a probability between 0 and 1 -- 0 would always result in true; 1 will result in false unless x1 actually is x2.
      * @param x1 a value of X.
      * @param x2 a value of X.
      * @return true if x1 and x2 are considered equal with probability p.
      */
    def same(confidence: Double)(x1: FuzzyNumber, x2: FuzzyNumber): Boolean =
      x1.doAdd(x2.makeNegative).isProbablyZero(confidence)
  }

  /**
    * For fuzzy numbers, it's appropriate to use the the normal mechanism for compare, even for NatLog numbers.
    *
    * NOTE, we first invoke same(p)(x, y) to determine if the Numbers are the same in a canonical manner.
    * However, we could actually skip this step and always just invoke the else part of the expression.
    *
    * @param x the first number.
    * @param y the second number.
    * @param confidence the probability criterion.
    * @return an Int representing the order.
    */
  def fuzzyCompare(x: FuzzyNumber, y: FuzzyNumber, confidence: Double = comparisonConfidence): Int =
    NumberIsOrdering.compare(x, y, confidence)


  /**
    * The fuzzy half of addition: the sum of two Numbers, at least one of which has fuzz.
    *
    * NOTE (#885) there is one sum, GeneralNumber.plus, which doAdd calls. It deals with the exact cases (zero, the
    * representations, the rounding of #898) and sends a pair with fuzz here, where the fuzz is propagated.
    *
    * @param x a Number.
    * @param y a Number.
    * @return the sum of x and y.
    */
  def plus(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber =
    val (a0, b0) = x.alignRepresentations(y)
    // NOTE adding in a root or logarithmic representation adds the radicands or the exponents, so
    // such a pair is added as pure numbers, as GeneralNumber.plus does (#879).
    val (a, b) = a0.rep match {
      case Logarithmic(_) | NthRoot(_) => (a0.scale(PureNumber), b0.scale(PureNumber))
      case _ => (a0, b0)
    }
    val (p, q) = a.alignValueTypes(b)
    (p, q) match {
      // NOTE these tested the class, which meant "has fuzz" until #330 made every Number a FuzzyNumber.
      case (n, _) if n.fuzz.isDefined =>
        composeDyadic(n, q, p.rep, DyadicOperationPlus, independent = true, None)
      case (_, n) if n.fuzz.isDefined =>
        composeDyadic(n, p, q.rep, DyadicOperationPlus, independent = true, None)
      case (_, _) =>
        GeneralNumber.plus(p, q)
    }

  /**
    * Evaluate a dyadic operator, defined by op, on n and q.
    * Parameter independent relates to the calculation of the error bounds of the result.
    *
    * @param n            the first operand.
    * @param q            the second operand.
    * @param rep          the Representation to be used for the result.
    * @param op           the dyadic operation.
    * @param independent  true if the fuzziness of the inputs is independent..
    * @param coefficients an optional Tuple representing the coefficients to scale the fuzz values by.
    *                     For a power operation such as x to the power of y, these will be y/x and ln x respectively.
    *                     For addition or multiplication, they will be 1 and 1.
    * @return a new Number which is the result of operating on n and q as described above.
    */
  private def composeDyadic(n: FuzzyNumber, q: FuzzyNumber, rep: Representation, op: DyadicOperation, independent: Boolean, coefficients: Option[(Double, Double)]): FuzzyNumber = n match {
    case x: FuzzyNumber =>
      prepareWithSpecialize(x.composeDyadicFuzzy(q, rep)(op, independent, coefficients))
  }

  /**
    * The fuzzy half of multiplication: the product of two Numbers, at least one of which has fuzz.
    *
    * NOTE (#885) there is one product, GeneralNumber.times, which doMultiply calls. It deals with the exact cases
    * (zero, one, the representations) and sends a pair with fuzz here, where the fuzz is propagated.
    *
    * @param x a Number.
    * @param y a Number.
    * @return the product of x and y.
    */
  def times(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber =
    // NOTE the nominal values may be multiplied only where that multiplies the quantities: a scalar (pi, degrees, a
    // pure number) by a pure number, or two roots of the same order (the radicands multiply). Any other pair is
    // multiplied as pure numbers: before #885, alignRepresentations let a fuzzy root times pi give the root divided by
    // pi, and a fuzzy logarithm multiplied the exponents.
    val (a, b, rep) = (x.rep, y.rep) match {
      case (s: Scalar, PureNumber) => (x, y, s)
      case (PureNumber, s: Scalar) => (x, y, s)
      case (r@NthRoot(_), s) if r == s => (x, y, r)
      case _ => (x.scale(PureNumber), y.scale(PureNumber), PureNumber)
    }
    val (p, q) = a.alignValueTypes(b)
    (p, q) match {
      case (n, _) if n.fuzz.isDefined =>
        composeDyadic(n, q, rep, DyadicOperationTimes, independent = x != y, None)
      case (_, n) if n.fuzz.isDefined =>
        composeDyadic(n, p, rep, DyadicOperationTimes, independent = x != y, None)
      case (_, _) =>
        GeneralNumber.times(p, q)
    }

  /**
    * Method to add fuzz to a FuzzyNumber.
    *
    * @param n the Number to be fuzzied.
    * @param f the fuzziness to be added.
    * @return a fuzzied version of n.
    */
  def addFuzz(n: FuzzyNumber, f: Fuzziness[Double]): FuzzyNumber =
    (n.nominalValue, n.fuzz) match {
      case (v, fo) =>
        addFuzz(n, v, fo, f)
    }

  /**
    * Adds fuzziness to a given number.
    *
    * @param number      The input number to which fuzziness will be added.
    * @param v           The value component associated with the resulting fuzzy number.
    * @param fo          An optional initial fuzziness to combine with.
    * @param fAdditional Additional fuzziness to be applied.
    */
  private def addFuzz(number: FuzzyNumber, v: Value, fo: Option[Fuzziness[Double]], fAdditional: Fuzziness[Double]): FuzzyNumber = {
    val combinedFuzz: Option[Fuzziness[Double]] = for (
      f: Fuzziness[Double] <- fo.orElse(Some(AbsoluteFuzz(0.0, Box)));
      p <- number.toNominalDouble;
      g: Fuzziness[Double] <- Fuzziness.combine(p, 0.0, f.style, independent = false)((fo, fAdditional.normalize(p, f.style)))
    ) yield g
    FuzzyNumber(v, number.rep, combinedFuzz)
  }

  /**
    * Raises a FuzzyNumber to the power of a given number.
    *
    * @param number the FuzzyNumber to be raised to a power.
    * @param p      the exponent to which the FuzzyNumber is raised.
    * @return the result of raising the FuzzyNumber to the specified power.
    */
  private def power(number: FuzzyNumber, p: FuzzyNumber): FuzzyNumber =
    composeDyadic(number.scale(PureNumber), p, p.rep, DyadicOperationPower, independent = false, getPowerCoefficients(number, p))

  /**
    * Raise `x` to the power `y`, where `y` is held as a `Double`.
    *
    * Since #682, a fuzzy Number always holds a `Double`, so every inexact exponent arrives here --
    * `GeneralNumber.power` sends it here precisely because `toNominalRational` answered `None`.
    *
    * If `y` carries fuzziness then that fuzziness belongs in the result. By the generalized power rule
    * the exponent contributes `ln x` to the relative fuzz of `x ∧ y`, which is the second of the
    * coefficients that `getPowerCoefficients` already supplies for the case where the BASE is fuzzy.
    * Discarding it was #681: an exact base with an inexact exponent gave an answer that called itself
    * exact, or carried only the fuzz invented from the width of the resulting `Double`.
    *
    * The base is scaled to `PureNumber` first, so that a `Representation` such as `Radian` or `NthRoot`
    * contributes its own value, and its own fuzziness, rather than being read as its nominal value.
    *
    * @param x the base.
    * @param y the exponent, already scaled to `PureNumber`.
    * @return an optional Number: `None` if either operand has no `Double` value.
    */
  def powerWithDoubleExponent(x: FuzzyNumber, y: FuzzyNumber): Option[FuzzyNumber] = {
    val base = x.scale(PureNumber)
    y.fuzz match {
      case Some(_) =>
        for {
          p <- base.toNominalDouble
          f = FuzzyNumber(Value.fromDouble(Some(p)), PureNumber, base.fuzz)
          z <- f.composeDyadicFuzzy(y, PureNumber)(DyadicOperationPower, independent = false, getPowerCoefficients(f, y))
        } yield z
      case None =>
        for (p <- base.toNominalDouble; q <- y.toNominalDouble) yield FuzzyNumber(math.pow(p, q))
    }
  }

  /**
    * Get the fuzz coefficients for calculating the fuzz on a power operation.
    * According to the "Generalized Power Rule," these coefficients should be y and y ln x, respectively,
    * where x is the magnitude of n and y is the magnitude of p.
    *
    * @param n the number to be raised to power p.
    * @param p the power (exponent) with which to raise n.
    * @return the value of n to the power of p.
    */
  private def getPowerCoefficients(n: FuzzyNumber, p: FuzzyNumber): Option[(Double, Double)] =
    for (z <- n.toNominalDouble; q <- p.toNominalDouble) yield (q, q * math.log(math.abs(z)))

  /**
    *
    * @param confidence the confidence desired. Ignored if isZero is true.
    * @param f the fuzziness.
    * @param x the value to be tested (may be positive or negative).
    * @return true if x is within the tolerance range of f, given confidence level p. Otherwise, false
    */
  // NOTE the fuzz is made absolute at x before its wiggle is compared with |x|: a relative fuzz's
  // wiggle is a ratio, and comparing that with |x| made a small value look probably zero (#889).
  private def withinWiggleRoom(confidence: Double, f: Fuzziness[Double], x: Double) =
    f.normalize(x, relative = false).exists(_.normalizeShape.wiggle(confidence) > math.abs(x))

  // NOTE what follows was the companion object Number, merged here with its trait (#823). Its
  // unapply is gone: a case-class pattern, FuzzyNumber(value, rep, fuzz), matches every number.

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
  implicit def rationalToNumber(x: Rational): FuzzyNumber =
    FuzzyNumber(x)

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
  def apply(x: NumberLike): FuzzyNumber = x match {
    case n: FuzzyNumber => n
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
  lazy val zero: FuzzyNumber = 0
  /**
    * Exact value of -0
    */
  lazy val negZero: FuzzyNumber = Rational.negZero
  /**
    * Exact value of 1
    */
  lazy val one: FuzzyNumber = 1
  /**
    * Exact value of -1
    */
  lazy val negOne: FuzzyNumber = -1
  /**
    * Exact value of 2
    */
  lazy val two: FuzzyNumber = 2
  /**
    * A constant value representing the number three as a `Number` type.
    */
  lazy val three: FuzzyNumber = 3
  /**
    * Exact value of 1/2
    */
  lazy val half: FuzzyNumber = Rational.half
  /**
    * Exact value of 10
    */
  lazy val ten: FuzzyNumber = Rational.ten
  /**
    * Exact value of pi
    */
  lazy val pi: FuzzyNumber = FuzzyNumber(1, Radian)
  /**
    * Exact value of 𝛑
    */
  //noinspection NonAsciiCharacters
  lazy val `𝛑`: FuzzyNumber = pi
  /**
    * Exact value of 2 pi
    */
  lazy val twoPi: FuzzyNumber = FuzzyNumber(2, Radian)
  /**
    * Exact value of pi/2
    */
  lazy val piBy2: FuzzyNumber = FuzzyNumber(Rational.half, Radian)
  /**
    * Exact value of pi/4
    */
  lazy val piBy4: FuzzyNumber = FuzzyNumber(Rational(1, 4), Radian)
  /**
    * Represents the mathematical constant π/3.
    * It is defined as a `Number` with a rational value of 1/3
    * and a unit of measurement as `Radian`.
    */
  lazy val piBy3: FuzzyNumber = FuzzyNumber(Rational(1, 3), Radian)
  /**
    * Exact value of -pi
    */
  lazy val minusPi: FuzzyNumber = negate(pi)
  /**
    * Exact value of zero radians
    */
  lazy val zeroR: FuzzyNumber = FuzzyNumber(0, Radian)
  /**
    * Exact value of e
    */
  lazy val e: FuzzyNumber = FuzzyNumber(1, NatLog, None)
  /**
    * Exact value of i
    */
  lazy val i: FuzzyNumber = FuzzyNumber(-1, SquareRoot, None)

  /**
    * Represents the mathematical concept of infinity as a lazy value of type `Number`.
    * The value is constructed using an exact representation of infinity via the `ExactNumber` class.
    */
  lazy val `∞`: FuzzyNumber = FuzzyNumber(Value.fromRational(Rational.infinity), PureNumber, None)

  /**
    * Exact value of the Number √2 (not Complex)
    */
  lazy val root2: FuzzyNumber = FuzzyNumber(2, SquareRoot)
  /**
    * Exact value of √3
    */
  lazy val root3: FuzzyNumber = FuzzyNumber(3, SquareRoot)
  /**
    * Exact value of √5
    */
  lazy val root5: FuzzyNumber = FuzzyNumber(5, SquareRoot)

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
    @deprecated("write the stated uncertainty in the String instead, as \"1836.15267343(11)\": the parser gives the same number (#900)", "1.14.0")
    def ~(y: Int): FuzzyNumber =
      if (y >= 10 && y < 100)
        FuzzyNumber(x, PureNumber, Some(Fuzziness.lastPlaceDigits(y, BigDecimal(x).scale)))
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
    @deprecated("write the stated uncertainty in the String instead, as \"1836.15267343(11)\": the parser gives the same number (#900)", "1.14.0")
    def ~(n: Int): Try[FuzzyNumber] =
      for {
        x <- FuzzyNumber.parse(w)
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
    lazy val i: FuzzyNumber = FuzzyNumber().make(-x * x, SquareRoot)

    /**
      * Add this x (a Number) and yield a Number.
      *
      * @param y the addend, a Number.
      * @return a Number whose value is x + y.
      */
    def +(y: FuzzyNumber): FuzzyNumber =
      FuzzyNumber(x) `doAdd` y

    /**
      * Multiply x by y (a Number) and yield a Number.
      *
      * @param y the multiplicand, a Number.
      * @return a Number whose value is x * y.
      */
    def *(y: FuzzyNumber): FuzzyNumber =
      FuzzyNumber(x) `doMultiply` y

    /**
      * Divide x by y (a Number) and yield a Number.
      *
      * @param y the divisor, a Number.
      * @return a Number whose value is x / y.
      */
    def /(y: FuzzyNumber): FuzzyNumber =
      convertToNumber(FuzzyNumber(x) `multiply` y.invert)

    /**
      * Divide x by y (an Int) and yield a Number.
      * NOTE: the colon is necessary in order to coerce the left hand operand to be a Number.
      *
      * @param y the divisor, an Int.
      * @return a Number whose value is x / y.
      */
    def :/(y: Int): FuzzyNumber = /(y)
  }

  /**
    * Implicit converter from Int to Number.
    *
    * @param x the Int to be converted.
    * @return the equivalent Number.
    */
  implicit def convertInt(x: Int): FuzzyNumber = FuzzyNumber(x)

  /**
    * Implicit converter from Double to Number.
    *
    * @param x the Double to be converted.
    * @return the equivalent Number.
    */
  implicit def convertDouble(x: Double): FuzzyNumber = FuzzyNumber(x)

  /**
    * A pure number formed from x with standard double-precision fuzziness. Its one caller is Approximation; the
    * overload that took a Representation was used only by this method (#348).
    *
    * NOTE not all double values should be given fuzz.
    *
    * @param x a Double.
    * @return a Number formed from x using standard double precision fuzziness.
    */
  def createFromDouble(x: Double): FuzzyNumber =
    apply(x, PureNumber, Some(Fuzziness.doublePrecision))

  /**
    * Method to construct a Number from a Double.
    *
    * @param x      the Double value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Double, rep: Representation, fuzz: Option[Fuzziness[Double]]): FuzzyNumber =
    x match {
      case Double.NaN =>
        FuzzyNumber(None, rep, fuzz)
      case _ =>
        FuzzyNumber(Some(x), rep, fuzz)
    }

  /**
    * Method to construct a Number from an optional Double.
    *
    * @param xo     an optional Double.
    * @param representation the appropriate representation
    * @return a Number based on xo.
    */
  def apply(xo: Option[Double], rep: Representation, fuzz: Option[Fuzziness[Double]]): FuzzyNumber =
    create(fromDouble(xo), rep, fuzz)

  /**
    * Method to construct a new Number from value, representation and fuzz, according to whether there is any fuzziness.
    *
    * @param value      the value of the Number, expressed as a nested Either type.
    * @param actualFuzz the fuzziness of this Number.
    * @return a Number.
    */
  def create(value: Value, actualFuzz: Fuzziness[Double]): FuzzyNumber =
    create(value, PureNumber, Some(actualFuzz))

  /**
    * Method to construct a new Number from value, representation and fuzz, according to whether there is any fuzziness.
    *
    * @param value the value of the Number, expressed as a nested Either type.
    * @return a Number.
    */
  def create(value: Value): FuzzyNumber =
    create(value, PureNumber)

  /**
    * Method to construct a new Number from value, representation and fuzz, according to whether there is any fuzziness.
    *
    * @param value  the value of the Number, expressed as a nested Either type.
    * @param rep    the representation of the Number: valid representations are: PureNumber, Radian, and NatLog.
    * @return a Number.
    */
  def create(value: Value, rep: Representation): FuzzyNumber =
    create(value, rep, None)

  /**
    * Method to construct a Number from a String.
    * This is by far the best way of creating the number that you really want.
    *
    * @param x   the String rendering of the value.
    * @param rep the Representation of the value.
    * @return a Number based on x.
    */
  def apply(x: String, rep: Representation): FuzzyNumber =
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
  def apply(x: String): FuzzyNumber =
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
  def apply(rep: Representation): FuzzyNumber =
    FuzzyNumber(1, rep)

  /**
    * Method to construct a Number from an Int.
    *
    * @param x      the Int value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Int, rep: Representation): FuzzyNumber =
    FuzzyNumber(x, rep, None)

  /**
    * Method to construct a Number from an Int.
    *
    * @param x      the Int value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Int, rep: Representation, fuzz: Option[Fuzziness[Double]]): FuzzyNumber =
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
  def create(value: Value, rep: Representation, fuzz: Option[Fuzziness[Double]]): FuzzyNumber =
    (fuzz match {
      case None =>
        FuzzyNumber(value, rep, None)
      case _ =>
        FuzzyNumber(value, rep, fuzz)
    }).specialize

  /**
    * Method to construct a Number from an Int.
    *
    * @param x the Int value.
    * @return a Number based on x.
    */
  def apply(x: Int): FuzzyNumber =
    FuzzyNumber(x, PureNumber)

  /**
    * Method to construct a Number from a BigInt.
    *
    * @param x a BigInt value.
    * @return a Number based on x.
    */
  def apply(x: BigInt): FuzzyNumber =
    FuzzyNumber(x, PureNumber)

  /**
    * Method to construct a Number from a BigInt.
    *
    * @param x      the BigInt value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: BigInt, rep: Representation): FuzzyNumber =
    FuzzyNumber(x, rep, None)

  /**
    * Method to construct a Number from a BigInt.
    *
    * @param x      the BigInt value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: BigInt, rep: Representation, fuzz: Option[Fuzziness[Double]]): FuzzyNumber =
    apply(Rational(x), rep, fuzz)

  /**
    * Method to construct a Number from a Rational.
    *
    * @param x a Rational value.
    * @return a Number based on x.
    */
  def apply(x: Rational): FuzzyNumber =
    FuzzyNumber(x, PureNumber)

  /**
    * Method to construct a Number from a Rational.
    *
    * @param x      the BigInt value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Rational, rep: Representation): FuzzyNumber =
    FuzzyNumber(x, rep, None)

  /**
    * Applies the given representation to the specified long x and returns a Number result.
    *
    * @param x      the input value as a Long to be processed
    * @param rep    the Representation to be applied to the input value
    * @return a Number instance derived from the input value and representation
    */
  def apply(x: Long, rep: Representation): FuzzyNumber = FuzzyNumber(BigInt(x), rep)

  /**
    * Constructs a `Number` instance from the given long value.
    *
    * @param x the input long value
    * @return a `Number` instance representing the provided long value
    */
  def apply(x: Long): FuzzyNumber = FuzzyNumber(BigInt(x), PureNumber)

  /**
    * Method to construct a Number from a BigDecimal.
    *
    * @param x the BigDecimal value.
    * @return a Number based on x.
    */
  def apply(x: BigDecimal): FuzzyNumber =
    FuzzyNumber(x, PureNumber)

  /**
    * Method to construct a Number from a BigDecimal.
    *
    * @param x      the BigDecimal value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: BigDecimal, rep: Representation): FuzzyNumber =
    FuzzyNumber(x, rep, None)

  /**
    * Method to construct a Number from a BigDecimal.
    *
    * @param x      the BigDecimal value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: BigDecimal, rep: Representation, fuzz: Option[Fuzziness[Double]]): FuzzyNumber =
    FuzzyNumber(Rational(x), rep, fuzz)

  /**
    * Method to construct a Number from a Rational.
    * NOTE: this method is invoked indirectly by parse(String).
    *
    * @param x      the BigInt value.
    * @param rep    the appropriate representation
    * @return a Number based on x.
    */
  def apply(x: Rational, rep: Representation, fuzz: Option[Fuzziness[Double]]): FuzzyNumber =
    create(fromRational(x), rep, fuzz)

  /**
    * Method to construct a Number from an optional Double.
    *
    * @param xo an optional Double.
    * @return a Number based on xo.
    */
  def apply(xo: Option[Double]): FuzzyNumber =
    FuzzyNumber(xo, PureNumber)

  /**
    * Method to construct a Number from an optional Double.
    *
    * @param xo     an optional Double.
    * @param rep    the appropriate representation
    * @return a Number based on xo.
    */
  def apply(xo: Option[Double], rep: Representation): FuzzyNumber =
    FuzzyNumber(xo, rep, None)

  /**
    * Method to construct a Number from a Double.
    *
    * @param x the Double value.
    * @return a Number based on x.
    */
  def apply(x: Double): FuzzyNumber =
    FuzzyNumber(x, PureNumber)

  /**
    * Method to construct an invalid Number.
    *
    * @return a invalid Number.
    */
  def apply(): FuzzyNumber = NaN

  /**
    * Invalid number.
    */
  lazy val NaN: FuzzyNumber = FuzzyNumber(None)

  /**
    * Represents a constant value for positive infinity.
    * It is built directly: `FuzzyNumber(Double)` goes through `specialize`, which answers
    * `Infinity` for an infinite Double, so a lazy val defined that way waits on itself (#878).
    */
  lazy val Infinity: FuzzyNumber = FuzzyNumber(Value.fromDouble(Some(Double.PositiveInfinity)), PureNumber, None)

  private val numberParser = NumberParser

  /**
    * Method to parse a String and yield a Try[Number].
    *
    * NOTE: this method indirectly invokes apply(Rational, Representation, Option of Fuzz[Double] )
    *
    * @param w the String to be parsed.
    * @return a Number.
    */
  def parse(w: String): Try[FuzzyNumber] = {
    // #921: a parser action can throw (mismatched brackets, an exponent beyond Int), so catch it here.
    val ny: Try[FuzzyNumber] = Try(numberParser.parseNumber(w)).flatten map (_.specialize)
    ny flatMap (n => if (n.isValid) Success(n) else Failure(CoreException(s"parse: cannot parse $w as a Number")))
  }

  /**
    * Following are the definitions required by Ordering[Number]
    */
  trait NumberIsOrdering extends Ordering[FuzzyNumber] {
    /**
      * When we do a compare on NatLog numbers, they are in the same order as PureNumber numbers (i.e. monotonically increasing).
      * It's not necessary to convert exact numbers to fuzzy numbers for this purpose, we simply
      * pretend that the NatLog numbers are PureNumber numbers.
      *
      * @param x the first Number.
      * @param y the second Number.
      * @return an Int representing the order.
      */
    def compare(x: FuzzyNumber, y: FuzzyNumber): Int =
      compare(x, y, comparisonConfidence)

    /**
      * Compare two numbers, fuzzy or exact, deciding a fuzzy difference with the given confidence.
      *
      * NOTE a NaN is recognized by its value, so that a fuzzy NaN is one too (#880).
      *
      * @param x          the first Number.
      * @param y          the second Number.
      * @param confidence the probability criterion for a fuzzy difference to count as zero.
      * @return an Int representing the order.
      */
    def compare(x: FuzzyNumber, y: FuzzyNumber, confidence: Double): Int = {
      def isNaN(n: FuzzyNumber): Boolean = n.nominalValue == FuzzyNumber.NaN.nominalValue

      if (isNaN(x) && isNaN(y)) 0
      else if (isNaN(x) || isNaN(y)) throw CoreException("cannot compare NaN with non-NaN")
      // NOTE the NatLog shortcut is still taken only for an exact x, as before #880. For a fuzzy x
      // it would decide the difference in log space, and two fuzzy values of ln √2 one ulp apart
      // (NumberSpec, "work for Log2, NatLog") would stop comparing equal.
      else if (x.rep == NatLog && y.rep == NatLog && x.fuzz.isEmpty)
        compare(x.make(PureNumber), y.make(PureNumber), confidence)
      else if (x.rep == Euler && y.rep == Euler)
        compare(x.make(Radian), y.make(Radian), confidence)
      else
        GeneralNumber.plus(x, FuzzyNumber.negate(y)).signum(confidence)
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
  def apply(x: Double, rep: Representation): FuzzyNumber =
    FuzzyNumber(x, rep, None)

  /**
    * Prepares and specializes a given optional number.
    *
    * @param no An optional value of type Number to be prepared.
    * @return A specialized Number derived from the prepared input.
    */
  def prepareWithSpecialize(no: Option[FuzzyNumber]): FuzzyNumber =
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
  def scale(n: FuzzyNumber, rep: Representation): FuzzyNumber = {
    // NOTE a representation's toString is its symbol, which for PureNumber is empty (#883).
    def name(r: Representation): String = r match {
      case p: scala.Product => p.productPrefix
      case _ => r.toString
    }

    (n.rep, rep) match {
      case (a, b) if a == b =>
        n
      case (NatLog, PureNumber) =>
        prepare(n.transformMonadic(rep)(MonadicOperationExp))
      case (PureNumber, NatLog) =>
        prepare(n.transformMonadic(rep)(MonadicOperationLn))
      case (NthRoot(_), PureNumber) if Value.signum(n.nominalValue) < 0 =>
        // CONSIDER we should handle i, the imaginary number here (#352)
        FuzzyNumber.NaN
      case (SquareRoot, PureNumber) =>
        prepare(n.transformMonadic(rep)(MonadicOperationSqrt)) // CONSIDER use of convert (#353)
      // NOTE until 1.14.0 every root but the square root took the power path below, which copies the
      // radicand's fuzz unchanged, so ∛(2 ± 0.1) was 1.26 ± 0.1 (#917).
      case (InversePower(r), PureNumber) if Rational.toIntOption(r).exists(_ >= 2) =>
        prepare(n.transformMonadic(rep)(MonadicOperationRoot(r.toInt)))
      // CONSIDER a root of non-integral degree still copies the fuzz unchanged here (#917).
      case (InversePower(r), PureNumber) =>
        prepare(n.composeDyadic(r.invert, rep)(DyadicOperationPower))
      case (NatLog, Scalar(_)) | (Scalar(_), NatLog) | (Logarithmic(_), NthRoot(_)) =>
        scale(scale(n, PureNumber), rep)
      case (PureNumber, Logarithmic(_)) =>
        scale(scale(n, NatLog), rep)
      case (PureNumber, NthRoot(f)) =>
        convertScalarToRoot(n, rep, f)
      case (NthRoot(f), NatLog) =>
        convertRootToNatLog(n, rep, f)
      case (Scalar(f), Scalar(g)) =>
        // NOTE an absolute fuzz is in the units of its representation, so it scales with the value;
        // until #892 it was copied unchanged, and π ± 2.22E-16 became 1𝛑 ± 2.22E-16, π times too wide.
        // NOTE an exact number converted by an inexact factor (pi, for Radian and Degree) is rounded,
        // and the rounding is half an ULP of the result, a Box (IEEE 754). Until #895 an exact Double
        // came out with no fuzz, so specialize took a quotient of exactly 1.0 or 0.5 for an exact
        // multiple of pi/2: sin(3.141592653589793) was exactly 0, where it is 1.2246E-16.
        // NOTE (#897) and the factor is itself a rounded π, within half a unit roundoff of the true one:
        // that is a second error, proportional to the value, which the half ULP alone left out. sin of an
        // exact 0.9999 in Radian was wrong by 2.26E-16 and claimed 2.22E-16. A product that does not round,
        // such as 1 x π, owes only the factor's error, which the half-ULP floor (#666) then covers.
        def rounding(v: Value): Option[Fuzziness[Double]] = Value.maybeDouble(v) match {
          case Some(x) if x != 0.0 && java.lang.Double.isFinite(x) && !(n.rep.isExact && rep.isExact) =>
            def exactly(d: Double): Option[Rational] = Rational.createExact(d).toOption
            val exactResult: Option[Rational] =
              for (a <- Value.maybeRational(n.nominalValue) orElse Value.maybeDouble(n.nominalValue).flatMap(exactly); p <- exactly(f); q <- exactly(g)) yield a * p / q
            val operations = Seq(f, g).count(_ != 1.0) + (if (Value.maybeRational(n.nominalValue).exists(r => !exactly(r.toDouble).contains(r))) 1 else 0)
            val operationRounding = if (exactResult.exists(r => exactly(x).contains(r))) 0.0 else operations * math.ulp(x) / 2
            val factorError = Seq(n.rep, rep).count(!_.isExact) * math.abs(x) * IEEE754.UnitRoundoff.toDouble / 2
            Some(AbsoluteFuzz(operationRounding + factorError, Box))
          case _ =>
            None
        }
        val fuzz = n.fuzz map {
          case AbsoluteFuzz(m, shape) => AbsoluteFuzz(Value.scaleDouble(m, f, g), shape)
          case relative => relative
        }
        prepare(n.rep.convert(n.nominalValue, rep) map (v => FuzzyNumber(v, rep, fuzz orElse rounding(v))))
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
      // NOTE an exact whole angle is real, e∧ikπ = (-1)^k, so it scales to PureNumber (#883).
      // Any other Euler number is complex and cannot be held by a real representation.
      case (Euler, PureNumber) if n.fuzz.isEmpty && Value.maybeInt(n.nominalValue).isDefined =>
        FuzzyNumber(if (Value.maybeInt(n.nominalValue).exists(_ % 2 == 0)) 1 else -1)
      case (Euler, _) | (_, Euler) =>
        throw CoreException(s"Number.scale: scaling between ${name(n.rep)} and ${name(rep)} representations is not supported")
      case (Logarithmic(_), Scalar(_)) =>
        scale(scale(n, NatLog), rep)
      case (InversePower(_), Logarithmic(_)) =>
        scale(scale(n, NatLog), rep)
      // NOTE this used to be scale(n, rep), the same call again, which loops forever (#877).
      case (InversePower(_), Scalar(_)) =>
        scale(scale(n, PureNumber), rep)
      case _ =>
        throw CoreException(s"Number.scale: scaling between ${name(n.rep)} and ${name(rep)} representations is not supported")
    }
  }

  // CONSIDER some of the following should probably be moved to GeneralNumber (#354)

  /**
    * Method to change the sign of this Number.
    * The meaning of "change the sign" is in terms of pure numbers (PureNumber, Radian).
    * An Euler number e^(iπx) is negated by turning it half a circle, to e^(iπ(x+1)), modulated as an angle.
    * For any other representation, we convert <code>x</code> into PureNumber form (which will most likely introduce fuzziness).
    * Imaginary numbers cannot be negated--they must first be converted to Complex form and then negated.
    *
    * @param x a Number to be negated.
    * @return <code>-x</code> unless the negative cannot be represented, in which case a CoreException will be thrown.
    */
  @tailrec
  def negate(x: FuzzyNumber): FuzzyNumber =
    x.rep match {
      case p@Scalar(_) =>
        prepare(x.transformMonadic(p)(MonadicOperationNegate))
      case NthRoot(_) if Value.signum(x.nominalValue) < 0 =>
        throw CoreException(s"cannot negate imaginary number: $x")
      // NOTE until #938 an Euler number fell to the case below, and Euler cannot be scaled to PureNumber.
      case Euler =>
        modulate((x.make(PureNumber) `doAdd` one).make(Euler))
      case _ =>
        negate(x.scale(PureNumber))
    }

  /**
    * Computes the inverse of the given number based on its representation type.
    *
    * @param x the number to be inverted
    * @return the inverted number, processed according to its representation type
    */
  def inverse(x: FuzzyNumber): FuzzyNumber = x.rep match {
    case PureNumber =>
      prepare(x.transformMonadic(PureNumber)(MonadicOperationInvert))
    case f@NthRoot(_) =>
      f.invert(x.nominalValue) match {
        case Some((v, f, _)) =>
          FuzzyNumber(v, f, None)
        case None =>
          prepare(x.transformMonadic(f)(MonadicOperationInvert))
      }
    case Radian | Euler | Log2 | NatLog | Log10 => // NOTE that we consider inverse of Radians to be the negative of the corresponding value
      negate(x)
    case _ =>
      throw CoreException(s"Number.inverse: cannot invert $x")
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
  def sin(x: FuzzyNumber): FuzzyNumber = {
    // NOTE the sine of an exact rational multiple of π, where it has an exact value: Int and Rational only.
    // TODO much of the logic here is a repeat of what's in transformMonadic. { (#356)
    def exactSin(y: FuzzyNumber): Option[FuzzyNumber] =
      y.transformMonadic(Radian)(MonadicOperationModulate(-1, 1, inclusive = true, true)) flatMap {
        z =>
          if (z.signum >= 0) {
            val q = y.doMultiply(12)
            lazy val oneOverRoot2 = FuzzyNumber(Rational.half, SquareRoot)
            lazy val rootThreeQuarters = FuzzyNumber(Rational(3, 4), SquareRoot)
            lazy val rootSix = FuzzyNumber(6, SquareRoot)
            (if (q.rep == Radian) q.toInt else None) match {
              case Some(3) | Some(9) =>
                Some(oneOverRoot2) // pi/4 and 3pi/4
              case Some(4) | Some(8) =>
                Some(rootThreeQuarters) // pi/3 and 2pi/3
              case Some(1) | Some(11) =>
                Some(rootSix `doSubtract` root2 `doDivide` 4) // pi/12 and 11pi/12
              case Some(5) | Some(7) =>
                Some(rootSix `doAdd` root2 `doDivide` 4) // 5pi/12 and 7pi/12 ditto
              case _ =>
                // NOTE this takes proper care of 0, 2, 6, 10, 12; any other angle comes back fuzzy, and is declined.
                y.transformMonadic(PureNumber)(MonadicOperationSin) filter isExactRational map (r => prepareWithSpecialize(Some(r)))
            }
          }
          else exactSin(negate(y)) map negate
      }

    val y = x.scale(Radian)
    // NOTE anything else is Math.sin of the value in radians (#897), which is within one ULP. Until #897 it
    // was the sine of (x/π) π, whose division rounds: an exact Double in Radian claimed only the operation's
    // own 1.28E-15 relative, where the rounding of 0.9999 π alone is 2.2E-16 absolute, 700 times that.
    (if (isExactRational(y)) exactSin(y) else None) getOrElse trigOfPure(x)(MonadicOperationSinPure)
  }

  /**
    * The sine, cosine or tangent of x, as the operation `op` on x in radians, as a PureNumber (#897).
    *
    * @param x  the angle, in any scalar representation.
    * @param op one of MonadicOperationSinPure, MonadicOperationCosPure and MonadicOperationTanPure.
    * @return a PureNumber.
    */
  private[numerical] def trigOfPure(x: FuzzyNumber)(op: MonadicOperation): FuzzyNumber =
    prepareWithSpecialize(x.scale(PureNumber).transformMonadic(PureNumber)(op))

  /**
    * @return true if n is exact and its value is an Int or a Rational, not a Double.
    */
  private[numerical] def isExactRational(n: FuzzyNumber): Boolean =
    n.fuzz.isEmpty && (n.nominalValue match {
      case Left(Left(_)) => false
      case _ => true
    })

  /**
    * Calculates the arctangent of the angle specified by the ratio of y to x.
    * The result is an angle expressed in radians.
    * NOTE x being zero needs no check here: y/x is then ±∞, which MonadicOperationAtan maps exactly to ±½π (#357).
    *
    * @param x the horizontal coordinate of the point
    * @param y the vertical coordinate of the point
    * @return the arctangent of the angle, in radians
    */
  def atan(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber =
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
  def ln(x: FuzzyNumber): Field = x.rep match {
    case NatLog =>
      RealField(x.make(PureNumber).simplify)
    case Euler =>
      ComplexPolar(FuzzyNumber.one, x.make(Radian).simplify)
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
  def exp(x: FuzzyNumber): FuzzyNumber = x.rep match {
    case PureNumber =>
      x.make(NatLog).simplify
    case _ =>
      exp(x.scale(PureNumber))
  }

  def sinh(x: FuzzyNumber): FuzzyNumber =
    prepareWithSpecialize(x.scale(PureNumber).transformMonadic(PureNumber)(MonadicOperationSinh))

  def cosh(x: FuzzyNumber): FuzzyNumber =
    prepareWithSpecialize(x.scale(PureNumber).transformMonadic(PureNumber)(MonadicOperationCosh))

  def tanh(x: FuzzyNumber): FuzzyNumber =
    prepareWithSpecialize(x.scale(PureNumber).transformMonadic(PureNumber)(MonadicOperationTanh))

  /**
    * Method to yield the square root of a Number.
    *
    * @param x the Number whose square root we need.
    * @return the square root of x.
    */
  def sqrt(x: FuzzyNumber): FuzzyNumber = x.rep match {
    case PureNumber =>
      x.make(SquareRoot).simplify
    case _ =>
      x.power(FuzzyNumber.half)
  }

  /**
    * This method returns a Number equivalent to x but with the value in an explicit representation-dependent range.
    * Only Radian is currently fixed within a range (-1 -> 1).
    *
    * @param x the Number to operate on.
    * @return either x or a number equivalent to x with value in defined range.
    */
  def modulate(x: FuzzyNumber): FuzzyNumber = x.rep match {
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
  def prepare(no: Option[FuzzyNumber]): FuzzyNumber =
    no.getOrElse(FuzzyNumber())

  /**
    * Computes the square root of the given integer value.
    *
    * @param x The integer value for which the square root is to be computed.
    * @return A Number representing the square root of the input value.
    */
  def √(x: Int): FuzzyNumber = x.sqrt

  /**
    * Calculates the arctangent (atan) of the given number with a specified sign.
    * This method performs recursive computation based on the representation type of the input number.
    *
    * @param number The input number for which to calculate the arctangent.
    * @param sign   The sign modifier that affects the outcome of the arctangent calculation.
    * @return A `Number` representing the computed arctangent in radians. If the input number's representation is not supported or valid, the method may throw an exception.
    */
  @tailrec
  private def doAtan(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber = {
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
            FuzzyNumber(r, Radian)
          case None =>
            doAtan(ratio.scale(PureNumber), FuzzyNumber.one)
        }

      case _ =>
        throw CoreException(s"atan: representation not matched: ${ratio.rep}")
    }
  }

  /**
    * Following are the definitions required by Numeric[Number]
    */
  trait NumberIsNumeric extends Numeric[FuzzyNumber] with NumberIsOrdering {
    /**
      * Adds two `Number` instances and returns their sum.
      *
      * @param x the first `Number` to be added
      * @param y the second `Number` to be added
      * @return the result of adding `x` and `y` as a `Number`
      */
    def plus(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber =
      GeneralNumber.plus(x, y)

    /**
      * Subtracts the second number from the first number.
      *
      * @param x the number from which the second number will be subtracted
      * @param y the number to be subtracted from the first number
      * @return the result of subtracting y from x
      */
    def minus(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber =
      GeneralNumber.plus(x, negate(y))

    /**
      * Negates the given `Number` instance.
      *
      * @param x the `Number` to be negated
      * @return a new `Number` that is the negation of the input `Number`
      */
    def negate(x: FuzzyNumber): FuzzyNumber =
      FuzzyNumber.negate(x)

    /**
      * Multiplies two `Number` values and returns the result.
      *
      * @param x the first `Number` operand
      * @param y the second `Number` operand
      * @return the product of the two given `Number` values
      */
    def times(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber =
      GeneralNumber.times(x, y)

    /**
      * Creates a `Number` instance from the given integer value.
      *
      * @param x the integer value to be converted to a `Number`
      * @return a `Number` representing the given integer value
      */
    def fromInt(x: Int): FuzzyNumber = FuzzyNumber(x)

    /**
      * Parses the given string representation of a number and attempts to convert it into an Option of `Number`.
      *
      * @param str the string to be parsed as a potential representation of a `Number`
      * @return an `Option` containing the parsed `Number` if conversion is successful, or `None` if parsing fails
      */
    def parseString(str: String): Option[FuzzyNumber] =
      parse(str).toOption

    /**
      * Converts a given `Number` instance to an `Int`.
      *
      * @param x the `Number` to be converted to an `Int`
      * @return the integer representation of the given `Number`
      */
    def toInt(x: FuzzyNumber): Int =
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
    def toLong(x: FuzzyNumber): Long = x match {
      case z: FuzzyNumber =>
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
    def toDouble(x: FuzzyNumber): Double = x.maybeNominalDouble match {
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
    def toFloat(x: FuzzyNumber): Float = toDouble(x).toFloat
  }

  /**
    * Following are the definitions required by Fractional[Number]
    */
  trait NumberIsFractional extends Fractional[FuzzyNumber] with NumberIsNumeric {
    /**
      * Divides one Number by another Number.
      *
      * @param x the numerator, represented as a Number
      * @param y the denominator, represented as a Number, which must be invertible
      * @return the result of dividing x by y, represented as a Number
      */
    def div(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber =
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
  private def convertScalarToRoot(n: FuzzyNumber, rep: Representation, f: Double) =
    n.doPower(FuzzyNumber(Value.fromDouble(Some(f)), PureNumber, None)).make(rep)

  /**
    * Converts the root representation of a number into its natural logarithm, scaled by a given factor.
    *
    * @param n      the number to be converted, containing a possible double value
    * @param rep    a representation used during the conversion process
    * @param f      a scaling factor for adjusting the natural logarithm
    */
  private def convertRootToNatLog(n: FuzzyNumber, rep: Representation, f: Double) = {
    val yo = for (x <- n.maybeNominalDouble; z = math.log(x)) yield z / f
    n.make(Value.fromDouble(yo), rep).specialize
  }

}

/**
  * A specific type of exception that is thrown to indicate an error related to fuzzy number operations or validations.
  *
  * @param str The error message that provides details about the exception.
  */
