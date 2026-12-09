/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.inner.Fuzziness.oneSigma
import com.phasmidsoftware.number.core.inner.Notation.{sELatin, sI, sPi, sPower}

import java.util.Objects

/**
  * This class is designed to model an exact Numeral.
  * See GeneralNumber for more details on the actual representation.
  *
  * TODO implement scientific notation by having representations such os 10∧3, 10∧6, etc. (alternatively, add a separate parameter) (#316)
  *
  * @param nominalValue the nominalValue of the Number, expressed as a nested Either type.
  * @param rep          the representation of the Number: valid representations are: PureNumber, Radian, and NatLog.
  */
case class ExactNumber(override val nominalValue: Value, override val rep: Representation) extends GeneralNumber(nominalValue, rep, None) {
  /**
    * Method to determine if this NumberLike object is exact.
    * For instance, Number.pi is exact, although if you converted it into a PureNumber, it would no longer be exact.
    *
    * @return true if this NumberLike object is exact in the context of No representation, else false.
    */
  lazy val isExact: Boolean = true

  /**
    * Determines if this ExactNumber is equivalent to another Numerical object (x).
    *
    * @param x the other Numerical object to compare against. It could be of type RealField, FuzzyNumber, ExactNumber, or Complex.
    * @return true if the two Numerical objects are considered the same, otherwise false.
    */
  def isSame(x: Numerical, confidence: Double): Boolean = x match {
    case RealField(n) =>
      isSame(n, confidence)
    case n: FuzzyNumber =>
      n.isSame(this, confidence)
    case n@ExactNumber(v, f) =>
      Value.isEqual(nominalValue, v) && rep == f || doSubtract(n).isZero
    case c: Complex =>
      c.isSame(RealField(this), confidence)
  }

  /**
    * Compares this instance with another object to determine equality.
    * Equality is determined based on specific conditions for the `ExactNumber` type.
    * NOTE that there may be a few rare situations where we return false for two "equal" numbers.
    * However, generally speaking, numbers should be normalized before equality testing.
    *
    * @param obj the object to be compared with this instance
    * @return true if the specified object is equal to this instance; false otherwise
    */
  override def equals(obj: Any): Boolean = (this, obj) match {
    case (ExactNumber(v1, f1), ExactNumber(v2, f2)) if f1 == f2 =>
      Value.isEqual(v1, v2)
    case _ =>
      false
  }

  /**
    * Generates a hash code for this `ExactNumber` object.
    * The hash code is computed based on the `nominalValue` and `representation` fields
    * and is therefore consistent with `equals`.
    *
    * @return an integer hash code value for this object.
    */
  override def hashCode(): Int = Objects.hash(nominalValue, rep)

  /**
    * @return true if this Number is equal to zero.
    */
  lazy val isZero: Boolean = GeneralNumber.isZero(this)

  /**
    * Method to make some trivial simplifications of this ExactNumber.
    *
    * @return either this Number or a simplified Number.
    */
  lazy val simplify: Number = (rep, nominalValue) match {
    case (Logarithmic(_), Right(0)) =>
      Number.one
    case (Logarithmic(_), Left(Right(Rational.negInfinity))) =>
      Number.zero
    case (Logarithmic(_), Left(Right(Rational.infinity))) =>
      ExactNumber(Value.fromRational(Rational.infinity), PureNumber)
    case (Euler, Right(1)) => // this is `e∧i𝛑`, which equals `-1` by Euler's Identity
      Number(-1)
    case (Euler, Left(Right(Rational.half))) => // this is `e∧i𝛑/2`, which equals `i` by Euler's Identity
      Number.i
    // NOTE this handles all roots (of which there are currently only SquareRoot and CubeRoot)
    case (NthRoot(n), v) =>
      v match {
        case Right(x) =>
          (Rational.squareRoots.get(x) map (make(_, PureNumber))).getOrElse(this)
        case Left(Right(r)) =>
          r.root(n) match {
            case Some(x) =>
              ExactNumber(Value.fromRational(x), PureNumber)
            case _ =>
              this
          }
        case Left(Left(Some(_))) =>
          scale(PureNumber)
        case _ =>
          this
      }
    case _ =>
      this
  }

  /**
    * Add this Number to n.
    *
    * NOTE: there is currently a significant difference between GeneralNumber.plus and FuzzyNumber.plus
    *
    * @param n another Number.
    * @return the sum of this and n.
    */
  def doAdd(n: Number): Number = this match {
    case x: GeneralNumber =>
      GeneralNumber.plus(x, n)
  }

  /**
    * Multiply this Number by n.
    *
    * NOTE: there is currently a significant difference between GeneralNumber.plus and FuzzyNumber.plus
    *
    * @param n another Number.
    * @return the product of this and n.
    */
  def doMultiply(n: Number): Number =
    GeneralNumber.times(this, n)

  /**
    * Raise this Number to the power p.
    *
    * @param p a Number.
    * @return this Number raised to the power of p.
    */
  def doPower(p: Number): Number =
    GeneralNumber.power(this, p)

  /**
    * Method to compare this Number with another.
    *
    * @param other the other Number.
    * @return -1, 0, or 1 according to the relative magnitudes.
    */
  def compare(other: Number): Int =
    Number.doCompare(this, other)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Both the value and the representation will be changed.
    *
    * CONSIDER should be invoke simplify from other make methods? (#317)
    *
    * @param v the value.
    * @param rep the representation.
    * @return an ExactNumber.
    */
  def make(v: Value, rep: Representation): Number =
    ExactNumber(v, rep)

  /**
    * We cannot add fuzziness to an Exact number, so we return the equivalent FuzzyNumber.
    *
    * @param fo the (optional) fuzziness.
    * @return a Number.
    */
  def make(fo: Option[Fuzziness[Double]]): Number =
    FuzzyNumber(nominalValue, rep, fo)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Only the nominalValue and representation will change.
    * This method should be followed by a call to specialize.
    *
    * @param v  the nominalValue (a Double).
    * @param rep Representation.
    * @param fo optional fuzz.
    * @return either a Number.
    */
  def make(v: Double, rep: Representation, fo: Option[Fuzziness[Double]]): Number = fo match {
    case None =>
      ExactNumber(Value.fromDouble(Some(v)), rep)
    case Some(_) =>
      FuzzyNumber(Value.fromDouble(Some(v)), rep, fo)
  }

  /**
    * Method to determine the sense of this number: negative, zero, or positive.
    *
    * @return an Int which is negative, zero, or positive according to the magnitude of this.
    */
  lazy val signum: Int =
    Number.signum(this)

  /**
    * Method to determine the sense of this number: negative, zero, or positive.
    * If this `FuzzyNumber` cannot be distinguished from zero with `p` confidence, then
    * the result will be zero.
    *
    * @param confidence the confidence desired (ignored).
    * @return an `Int` which is negative, zero, or positive, according to the magnitude of this.
    */
  def signum(confidence: Double): Int = signum

  /**
    * Method to determine if this Number is probably zero.
    * It is used particularly when comparing two Numbers to see if they are the same.
    *
    * @param confidence the confidence desired. Ignored.
    * @return true if this Number is actually zero.
    */
  def isProbablyZero(confidence: Double = oneSigma): Boolean = isZero

  /**
    * Computes the probability that this number is exactly zero.
    * The calculation depends on the specific implementation details or state of the instance.
    *
    * @return an Option containing a Double representing the probability that the number is zero,
    *         or None if the probability cannot be determined.
    */
  def probabilityOfZero: Option[Double] = None

  /**
    * Retrieves the threshold confidence value associated with this `ExactNumber`.
    * The threshold confidence represents an optional value that might be
    * used to determine the confidence level for certain computations
    * or evaluations involving this number.
    *
    * @return an `Option` containing a `Double` that represents the threshold confidence,
    *         or `None` if the threshold confidence is not set or applicable.
    */
  def thresholdConfidence: Option[Double] = None

  /**
    * Render this ExactNumber as a String representation.
    *
    * @return the String representation of this ExactNumber.
    */
  lazy val render: String = rep match {
    case SquareRoot =>
      val sb = new StringBuilder()
      sb.append(SquareRoot.render(nominalValue))
      sb.toString
    case _ =>
      toString
  }

  /**
    * Show this ExactNumber in a human-friendly manner.
    * Uses Unicode vulgar fraction characters for common rationals (½, ⅓, ¼, etc.),
    * and falls back to render for everything else.
    *
    * @return a String
    */
  override lazy val show: String = rep match {
    case PureNumber =>
      Value.maybeRational(nominalValue) match {
        case Some(VulgarFraction(s)) => s
        case _ => render
      }
    case _ =>
      render
  }

  /**
    * Render this ExactNumber in String form, including the representation.
    *
    * @return a String
    */
  override lazy val toString: String = modulate match {
    case Number.pi =>
      Radian.toString
    case ExactNumber(Right(-1), Radian) =>
      "-" + Radian.toString
    case _ =>
      val sb = new StringBuilder()
      rep match {
        case Euler =>
          sb.append(s"$sELatin$sPower$sI${Value.valueToString(nominalValue, skipOne = true)}$sPi")
        case Logarithmic(_) =>
          sb.append(rep.render(nominalValue))
        case Scalar(_) =>
          sb.append(Value.valueToString(nominalValue, skipOne = false))
          sb.append(rep.toString)
        case InversePower(_) =>
          sb.append(rep.render(nominalValue))
        case _ =>
          throw CoreException(s"representation is not matched: $rep")
      }
      sb.toString
  }
}

/**
  * Companion object for the `ExactNumber` class.
  *
  * Provides factory methods for creating instances of `ExactNumber`. These methods allow
  * creation with a given `Representation` or default to the `PureNumber` representation. This object encapsulates
  * logic to initialize `ExactNumber` instances with consistent internal representations and initializes
  * the required values.
  */
object ExactNumber {

  /**
    * Creates a new instance of `ExactNumber` from a given integer value and a specified representation.
    *
    * @param x      the integer value to be encapsulated by the `ExactNumber`.
    * @param rep    the representation associated with the `ExactNumber` instance.
    * @return a new `ExactNumber` instance with the specified value and representation.
    */
  def apply(x: Int, rep: Representation): ExactNumber =
    new ExactNumber(Value.fromInt(x), rep)

  /**
    * Creates an instance of `ExactNumber` with the value `x` and a default representation of `PureNumber`.
    *
    * @param x an integer representing the value of the `ExactNumber`.
    * @return an instance of `ExactNumber` with the specified value and the `PureNumber` representation.
    */
  def apply(x: Int): ExactNumber =
    apply(x, PureNumber)

  def apply(x: Rational): ExactNumber =
    apply(Value.fromRational(x), PureNumber)

  /**
    * Calculates the logarithm of a given `ExactNumber` `x` with base `b`.
    * The method searches for an integer value `i` in the range -10 to 10 such that
    * raising `b` to the power of `i` equals `x`. If such an `i` is found, it is
    * returned wrapped in an `Option` as a `Number`. Otherwise, returns `None`.
    *
    * @param x the number for which the logarithm is to be calculated.
    * @param b the base of the logarithm.
    * @return an `Option` containing the logarithm result as a `Number` if
    *         an integer solution exists within the searched range, or `None` otherwise.
    */
  def log(x: ExactNumber, b: ExactNumber): Option[Number] =
    (for {
      i <- -10 to 10
      z <- Option.when((b `power` i) == x)(i)
    } yield z).headOption.map(Number(_)) // TODO we can improve on this, I think (#318)

}
