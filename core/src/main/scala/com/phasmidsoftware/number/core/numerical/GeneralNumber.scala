/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.inner.Operations.doTransformValueMonadic
import com.phasmidsoftware.number.core.inner.Rational.toInts
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core.numerical.GeneralNumber.normalizeRoot
import com.phasmidsoftware.number.core.numerical.Number.{negate, one, prepareWithSpecialize}

import scala.annotation.tailrec
import scala.util.*

/**
  * This class is designed to model a Numerical value of various possible different types and of various possible representations.
  * The types are: Int, BigInt, Rational, Double.
  * The representations are: Scalar, Logarithmic, and NthRoot (with various subtypes).
  *
  * TODO continue refactoring to merge similar methods, particularly in GeneralNumber and FuzzyNumber. (#251)
  *
  * @param nominalValue the nominalValue of the Number, expressed as a nested Either type.
  * @param rep          the representation of the Number: valid representations are: PureNumber, Radian, and NatLog.
  * @param fuzz         the (optional) fuzziness of this Number.
  */
abstract class GeneralNumber(val nominalValue: Value, val rep: Representation, val fuzz: Option[Fuzziness[Double]]) extends Number with Fuzz[Double] {

  self =>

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
    doSubtract(Number.one).isZero

  /**
    * Method to apply a function to this Number.
    *
    * @param f      a function Double=>Double.
    * @param dfByDx the first derivative of rep.
    * @return a Try[Number] which is the result of applying rep to this Number.
    */
  def applyFunc(f: Double => Double, dfByDx: Double => Double): Try[Number] =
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
  lazy val makeNegative: Number =
    negate(this) //doMultiply(Number(-1))

  /**
    * Divide this Number by n.
    *
    * @param n another Number.
    * @return this quotient of this and n, i.e. this/n.
    */
  def doDivide(n: Number): Number = n.rep match {
    case Radian =>
      doMultiply(Number.inverse(n.scale(PureNumber)))
    case _ =>
      doMultiply(Number.inverse(n))
  }

  /**
    * Yields the square root of this Number.
    * The result will be exact.
    */
  lazy val sqrt: Number =
    Number.sqrt(this)

  /**
    * Method to determine the sine of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the sine of this.
    */
  lazy val sin: Number =
    Number.sin(this)

  /**
    * Method to determine the cosine of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the cosine.
    */
  lazy val cos: Number =
    Number.negate(negate(scale(Radian)) `doAdd` Number(Rational.half, Radian).makeNegative).sin

  /**
    * Calculate the angle whose opposite length is y and whose adjacent length is this.
    *
    * @param y the opposite length
    * @return the angle defined by x = this, y = y
    */
  def atan(y: Number): Number =
    Number.atan(this, y)

  /**
    * Calculates the logarithm of the current number to the given base.
    *
    * @param b the base of the logarithm
    * @return the logarithm of the current number to the given base, or NaN if the calculation fails
    */
  def log(b: Number): Number =
    if (b > one)
      (this, b) match {
        case (y@ExactNumber(_, _), z@ExactNumber(_, _)) =>
          ExactNumber.log(y, z) getOrElse doLog(b)
        case _ =>
          doLog(b)
      } else
      throw CoreException(s"log(this, b) where b <= 1")

  /**
    * Method to determine the natural log of this Number.
    * The result will be a Number with PureNumber representation.
    *
    * @return the natural log of this.
    */
  lazy val ln: Field =
    Number.ln(this)

  /**
    * Method to raise NatLog to the power of this number.
    * The result will be a Number with NatLog representation.
    *
    * @return the e to the power of this.
    */
  lazy val exp: Number =
    Number.exp(this)

  lazy val sinh: Number =
    Number.sinh(this)

  lazy val cosh: Number =
    Number.cosh(this)

  lazy val tanh: Number =
    Number.tanh(this)

  /**
    * Method to yield the absolute value of this Number.
    *
    * @return this if its positive, else - this.
    */
  lazy val abs: Number =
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
  def scale(f: Representation): Number =
    if (f == rep)
      this
    else
      Number.scale(this, f).specialize

  /**
    * Perform a fuzzy comparison where we only require p confidence to know that this and other are effectively the same.
    *
    * NOTE: This method is used, although it doesn't appear so.
    *
    * @param other the Number to be compared with.
    * @param confidence the confidence expressed as a fraction of 1 (oneSigma would be a typical value).
    * @return -1, 0, 1 as usual.
    */
  def fuzzyCompare(other: Number, confidence: Double): Int =
    FuzzyNumber.fuzzyCompare(this, other, confidence)

  /**
    * Method to derive a fuzziness that covers the discrepancy between this and other.
    *
    * @param other another Number: the ideal or target value.
    * @return an optional relative Fuzziness.
    */
  def asComparedWith(other: Number): Option[Fuzziness[Double]] =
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
  def composeDyadic(other: Number, rep: Representation)(op: DyadicOperation): Option[Number] =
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
  def transformMonadic(rep: Representation)(op: MonadicOperation): Option[Number] =
    Operations.doTransformValueMonadic(nominalValue)(op.functions) flatMap {
      case v@Right(_) =>
        Some(make(v, rep))
      case v@Left(Right(_)) =>
        Some(make(v, rep))
      case v =>
        make(v, rep) match {
          // NOTE creates a fuzzy number
          case n: GeneralNumber =>
            for (t <- toNominalDouble; x <- n.toNominalDouble) yield n.make(Fuzziness.monadicFuzziness(op, t, x, fuzz))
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
  def make(rep: Representation): Number =
    make(nominalValue, rep)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the nominalValue will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the nominalValue.
    * @return a Number.
    */
  def make(v: Value): Number =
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
  def make(v: Int, rep: Representation): Number =
    make(Value.fromInt(v), rep)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value will change.
    * This method should be followed by a call to specialize.
    *
    * @param v the value.
    * @return a Number.
    */
  def make(v: Int): Number =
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
  def make(r: Rational, rep: Representation): Number =
    make(Value.fromRational(r), rep)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the value will change.
    * This method should be followed by a call to specialize.
    *
    * @param r the value.
    * @return a Number.
    */
  def make(r: Rational): Number =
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
  def make(x: Double, rep: Representation): Number =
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
  lazy val modulate: Number =
    Number.modulate(this)

  /**
    * Return a Number which uses the most restricted type possible.
    * A Number based on a Double will yield a Number based on a Rational (if the conversion is exact).
    * A Number based on a Rational will yield a Number based on a BigInt (if there is a unit denominator).
    * A Number based on a BigInt will yield a Number based on a Int (if it is sufficiently small).
    *
    * @return a Number with the same magnitude as this.
    */
  //protected
  lazy val specialize: Number = nominalValue match {
    // ASIDE Int case
    case Right(_) =>
      this
    // ASIDE Rational cases
    case Left(Right(Rational(x, Rational.bigOne))) =>
      make(x)
    case Left(Right(_)) =>
      this
    case Left(Left(Some(x))) if x.isNaN =>
      Number.NaN
    case Left(Left(Some(x))) if x.isInfinity =>
      Number.Infinity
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

  private def createNumberFromDouble(d: Value, x: Double): Number =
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
  def addFuzz(f: Fuzziness[Double]): Number =
    FuzzyNumber.addFuzz(this, f)

  /**
    * Method to align the representations of this and x such that the resulting Numbers (in the tuple) each have the same representation.
    *
    * @param x the Number to be aligned with this.
    * @return a tuple of two Numbers with the same representation.
    */
  //protected
  def alignRepresentations(x: Number): (Number, Number) = rep match {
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
  def alignValueTypes(q: Number): (Number, Number) = q match {
    case x: GeneralNumber =>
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
              (this, Number.prepare(x.maybeNominalDouble.map(y => make(y, x.rep, x.fuzz).specialize)))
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
    * NOTE an `ExactNumber` and a `FuzzyNumber` whose `fuzz` is `None` are therefore equal when their
    * values and representations are. Before #824, `ExactNumber` had its own `equals`, which accepted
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
    case that: GeneralNumber =>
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
  private def doComposeDyadic(other: Number, rep: Representation)(functions: DyadicFunctions): Option[Number] = {
    val vo: Option[Value] = Operations.doComposeValueDyadic(nominalValue, other.nominalValue)(functions)
    for (v <- vo) yield make(v, rep) // CONSIDER what about extra fuzz? (#341)
  }

  /**
    * Computes the logarithm of the current number to the specified base.
    *
    * @param b the base of the logarithm; must be a positive number not equal to 1
    */
  private def doLog(b: Number) =
    (Number.ln(this) `divide` Number.ln(b)).asNumber.getOrElse(Number.NaN)

  /**
    * An optional Int that corresponds to the nominalValue of this Number (but ignoring the representation).
    */
  private lazy val maybeInt: Option[Int] = Value.maybeInt(nominalValue)

  /**
    * CONSIDER do we really need this? (#342)
    */
  private def canEqual(other: Any): Boolean = other.isInstanceOf[GeneralNumber]
}

/**
  * The GeneralNumber object provides utility methods for performing various operations on
  * numbers with particular emphasis on exact, fuzzy, and generalized numeric types.
  * It aims to handle operations in a flexible way based on the types and representations
  * associated with numbers.
  */
object GeneralNumber {

  /**
    * Whether two nominal values are numerically identical, whatever shape of `Value` each is held in
    * (#824). Exact: two Rationals are compared as Rationals, a Rational and a Double are equal only if
    * the Double is exactly that Rational, and two Doubles are compared as Doubles, with `0.0` equal to
    * `-0.0` and NaN equal to NaN so that the relation stays an equivalence.
    *
    * @param v1 one nominal value.
    * @param v2 the other.
    * @return true if they are the same number.
    */
  private[numerical] def sameNominalValue(v1: Value, v2: Value): Boolean =
    v1 == v2 || ((Value.maybeRational(v1), Value.maybeRational(v2)) match {
      case (Some(r1), Some(r2)) =>
        r1 == r2
      case (Some(r), None) =>
        Value.maybeDouble(v2) exists (rationalEqualsDouble(r, _))
      case (None, Some(r)) =>
        Value.maybeDouble(v1) exists (rationalEqualsDouble(r, _))
      case (None, None) =>
        (Value.maybeDouble(v1), Value.maybeDouble(v2)) match {
          case (Some(x), Some(y)) =>
            x == y || (x.isNaN && y.isNaN)
          case (None, None) =>
            true
          case _ =>
            false
        }
    })

  /**
    * A hash of a nominal value that agrees with `sameNominalValue`: values it calls the same have the
    * same `Double`, and `+ 0.0` folds `-0.0` onto `0.0`.
    *
    * @param v a nominal value.
    * @return its hash.
    */
  private[numerical] def nominalValueHash(v: Value): Int =
    Value.maybeDouble(v).map(x => java.lang.Double.hashCode(x + 0.0)).getOrElse(0)

  /**
    * @return true if `x` is exactly the number `r`.
    */
  private def rationalEqualsDouble(r: Rational, x: Double): Boolean =
    if (x.isNaN) false
    else if (x.isInfinite) r.toDouble == x
    else r.toDouble == x && Try(Rational(BigDecimal(new java.math.BigDecimal(x)))).toOption.contains(r)

  /**
    * Applies a given mathematical function along with its derivative to the specified number.
    *
    * @param f      A function mapping a Double to a Double, representing the main operation to be applied.
    * @param dfByDx The derivative of the function `rep`, mapping a Double to a Double.
    * @param x      The input number on which the function `rep` and its derivative are to be applied.
    * @return A Try containing the resulting Number if the operation succeeds, or a failure if an error occurs.
    */
  def applyFunc(f: Double => Double, dfByDx: Double => Double)(x: Number): Try[Number] = {
    val op: MonadicOperation = MonadicOperationFunc(f, dfByDx)
    val no: Option[Number] = Operations.doTransformValueMonadic(x.nominalValue)(op.functions) flatMap {
      v =>
        x.make(v, PureNumber) match {
          case n: GeneralNumber =>
            for (t <- x.toNominalDouble; z <- n.toNominalDouble) yield n.make(Fuzziness.monadicFuzziness(op, t, z, x.fuzz))
        }
    }
    FP.toTry(no)(Failure(CoreException("applyFunc: logic error")))
  }

  /**
    * Determines if the given number is equivalent to zero.
    *
    * @param x the number to check.
    * @return true if the number is zero, otherwise false.
    */
  def isZero(x: Number): Boolean = x.query(QueryOperationIsZero, false)

  /**
    * Checks if the given number is infinite.
    *
    * @param x the number to be checked for infinity.
    * @return true if the number is infinite, otherwise false.
    */
  def isInfinite(x: Number): Boolean = x.query(QueryOperationIsInfinite, false)

  /**
    * Performs the addition operation between two numbers, combining them
    * into a single resultant number as per the mathematical rules defined
    * by their specific types and representations.
    *
    * @param x the first number to be added
    * @param y the second number to be added
    * @return the result of adding the two given numbers
    */
  def plus(x: Number, y: Number): Number = x match {
    case ExactNumber(Right(0), PureNumber) =>
      y
    case z: GeneralNumber =>
      if (y == ExactNumber(Right(0), PureNumber)) x
      else {
        val (a, b) = z.alignRepresentations(y)
        a.rep match {
          case Logarithmic(_) =>
            plusAligned(a.scale(PureNumber), b.scale(PureNumber))
          case NthRoot(_) =>
            plusAligned(a.scale(PureNumber), b.scale(PureNumber))
          case _ =>
            plusAligned(a, b)
        }
      }
  }

  /**
    * Computes the product of two Number instances recursively.
    *
    * @param x the first operand, represented as a Number instance
    * @param y the second operand, represented as a Number instance
    * @return the result of multiplying x and y, represented as a Number instance
    */
  @tailrec
  def times(x: Number, y: Number): Number = x match {
    case Number.zero =>
      Number.zero
    case Number.one =>
      y
    case a: GeneralNumber =>
      y match {
        case Number.zero =>
          Number.zero
        case Number.one =>
          x
        // NOTE this tested the class, which meant "has fuzz" until #330.
        case n@FuzzyNumber(_, _, Some(_)) =>
          n `doMultiply` x
        case z: GeneralNumber =>
          val (p, q) = a.alignValueTypes(z)
          (p.rep, q.rep) match {
            case (Scalar(_), PureNumber) =>
              doTimes(p, q, p.rep)
            case (PureNumber, Scalar(_)) =>
              doTimes(p, q, q.rep)
            case (f: Logarithmic, g: Logarithmic) if f == g =>
              prepareWithSpecialize(p.composeDyadic(q, f)(DyadicOperationPlus))
            case (f: Logarithmic, PureNumber) if q.signum > 0 =>
              prepareWithSpecialize(p.composeDyadic(q.scale(f), f)(DyadicOperationPlus))
            case (_: Logarithmic, PureNumber) =>
              times(p.scale(PureNumber), q)
            case (NthRoot(m), NthRoot(n)) if m == 2 && n == 2 =>
              doTimes(p, q, p.rep)
            case (NthRoot(_), NthRoot(_)) if p == q =>
              p.make(PureNumber)
            // NOTE see RQRSpec for discussion of this code.
            case (r@NthRoot(_), g) =>
              product4(r, p, q, g)
            case (g, r@NthRoot(_)) =>
              product4(g, p, q, r)
            case _ =>
              times(p.scale(PureNumber), q.scale(PureNumber))
          }
      }
  }

  /**
    * Method to raise an (exact) Number to a power.
    * NOTE: This method is invoked only by doPower (in ExactNumber).
    *
    * TODO: move this into ExactNumber but CAREFULLY! (#250)
    *
    * NOTE since 1.12.1, a fuzzy Number always holds a Double (#682), so `toNominalRational` answers
    * `None` for every inexact exponent. The `Some(r)` branch is therefore reached only by an exact
    * exponent, and the `None` branch is where an inexact one arrives -- which is why the fuzziness of
    * the exponent is dealt with there and not here. That also settles #603, whose TODO said the `None`
    * branch was unused: it was, before the invariant; now it is the branch that matters.
    *
    * @param x the base Number (always exact).
    * @param y the power (may not be exact).
    * @return x raised to the power of y.
    */
  def power(x: Number, y: Number): Number = {
    val z = y.scale(PureNumber)
    z.toNominalRational match {
      case Some(r) =>
        power(x, r).specialize
      case None =>
        // ASIDE z is inexact, or is exact but held as a Double; either way the result is a Double.
        prepareWithSpecialize(FuzzyNumber.powerWithDoubleExponent(x, z))
    }
  }

  /**
    * A higher-order function that creates a new `Number` instance
    * based on a provided prototype `ProtoNumber` and a `Number` instance.
    *
    * @return A new `Number` instance created by the `make` method of the provided `Number`,
    *         using elements of the given `ProtoNumber`.
    */
  val protoNumberFunction: Number => ProtoNumber => Number = number => protoNumber => number.make(protoNumber._1, protoNumber._2)

  /**
    * Computes the product of two `Number` instances, taking into account scaling and multiplication 
    * representations provided as the parameters `f1` and `f2`. It applies the specified representations to map the
    * multiplication process and returns a new `Number` instance that encapsulates the result.
    *
    * @param rep1    the first representation to be applied to the multiplication operation
    * @param p  the first operand, represented as a `Number` instance
    * @param q  the second operand, represented as a `Number` instance
    * @param rep2    the second representation to be applied to the multiplication operation
    */
  private def product4(rep1: Representation, p: Number, q: Number, rep2: Representation) =
    rep1.multiply(p.nominalValue, q.nominalValue, rep2) match {
      case Some((v, f, _)) =>
        p.make(v, f)
      case None =>
        times(p.scale(PureNumber), q.scale(PureNumber))
    }

  /**
    * Method to raise an (exact) Number to a Rational power.
    * CONSIDER shouldn't this be in ExactNumber? Be careful! (#250)
    *
    * @param x the base Number.
    * @param r the power.
    * @return an exact Number (CHECK is that correct?)
    */
  private def power(x: Number, r: Rational): Number =
    if (r.isZero) Number.one
    else if (r.isUnity || x == Number.one) x
    else {
      x.rep.raise(x.nominalValue, Value.fromRational(r), PureNumber) map protoNumberFunction(x) getOrElse {
        x.rep match {
          case Logarithmic(_) =>
            doTransformValueMonadic(x.nominalValue)(MonadicOperationScale(r).functions) match {
              case Some(v) =>
                x.make(v)
              case None =>
                throw CoreException("power: logic error")
            }
          case Radian =>
            power(x.scale(PureNumber), r)
          case PureNumber =>
            toInts(r) match {
              case Some((n, d)) =>
                root(power(x, n), d) match {
                  case Some(q) =>
                    q.simplify
                  case None =>
                    Number(r.toDouble)
                }
              case _ =>
                throw CoreException("rational power cannot be represented as two Ints")
            }
          // TODO we should also handle some situations where r.d is not 1. (#343)
          case NthRoot(n) if r.n == n && r.d == 1 =>
            x.make(PureNumber)
          case _ =>
            power(x.scale(PureNumber), r)
        }
      }
    }

  /**
    * Method to take the ith root of n.
    *
    * @param n the Number whose root is required.
    * @param i the ordinal of the root (2: square root, etc.).
    * @return the root.
    */
  private def root(n: Number, i: Int): Option[Number] = i match {
    case 0 =>
      throw CoreException(s"root: logic error: cannot take ${i}th root")
    case 1 =>
      Some(n)
    case 2 =>
      Some(n.make(SquareRoot))
    case 3 =>
      Some(n.make(CubeRoot))
    case _ =>
      None
  }

  /**
    * Computes the power of a given number raised to an integer exponent.
    * Positive exponents result in repeated multiplications, while negative
    * exponents compute the result as the inverse of repeated multiplications.
    *
    * @param n the base number to be raised to the power.
    * @param i the integer exponent.
    *          A positive value raises the base to the
    *          power of i, while a negative value computes the inverse of
    *          raising the base to the absolute value of i.
    * @return the computed result as a Number.
    */
  private def power(n: Number, i: Int) = i match {
    case x if x > 0 =>
      LazyList.continually(n).take(x).product
    case x =>
      LazyList.continually(Number.inverse(n)).take(-x).product
  }

  /**
    * Performs the multiplication operation between two numbers using a given representation.
    *
    * @param p      the first number to be multiplied
    * @param q      the second number to be multiplied
    * @param rep    an instance of Representation representing specific configuration or scaling rules for the operation
    * @return the result of multiplying the two numbers, represented as a Number
    */
  def doTimes(p: Number, q: Number, rep: Representation): Number = {

    p.rep.multiply(p.nominalValue, q.nominalValue, q.rep).map(protoNumberFunction(p)) getOrElse
      prepareWithSpecialize(p.composeDyadic(q, rep)(DyadicOperationTimes))
  }

  /**
    * Aligns two numbers in terms of their types and representations, and performs addition on them.
    * If one of the numbers is a FuzzyNumber, a specialized addition is delegated to it.
    * Otherwise, their types are aligned for consistent mathematical operations.
    *
    * @param x the first number to be aligned and added
    * @param y the second number to be aligned and added
    * @return the result of adding the two aligned numbers
    */
  private def plusAligned(x: Number, y: Number): Number = (x, y) match {
    case (a: GeneralNumber, b: GeneralNumber) =>
      (x, y) match {
        // NOTE these tested the class, which meant "has fuzz" until #330.
        case (n@FuzzyNumber(_, _, Some(_)), _) =>
          n `doAdd` y
        case (_, n@FuzzyNumber(_, _, Some(_))) =>
          n `doAdd` x
        case _ =>
          val (p, q) = a.alignValueTypes(b)
          prepareWithSpecialize(p.composeDyadic(q, p.rep)(DyadicOperationPlus))
      }
    case _ =>
      throw CoreException(s"plusAligned: logic error: cannot add $x and $y")
  }

  private def normalizeRoot(x: Number): Field = {
    val result: Number = x.scale(PureNumber)
    RealField(result)
  }
}