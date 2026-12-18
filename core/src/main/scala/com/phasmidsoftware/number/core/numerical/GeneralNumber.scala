/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.inner.Operations.doTransformValueMonadic
import com.phasmidsoftware.number.core.inner.Rational.toInts
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.prepareWithSpecialize

import scala.annotation.tailrec
import scala.util.*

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
  def applyFunc(f: Double => Double, dfByDx: Double => Double)(x: FuzzyNumber): Try[FuzzyNumber] = {
    val op: MonadicOperation = MonadicOperationFunc(f, dfByDx)
    val no: Option[FuzzyNumber] = Operations.doTransformValueMonadic(x.nominalValue)(op.functions) flatMap {
      v =>
        x.make(v, PureNumber) match {
          case n: FuzzyNumber =>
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
  def isZero(x: FuzzyNumber): Boolean = x.query(QueryOperationIsZero, false)

  /**
    * Checks if the given number is infinite.
    *
    * @param x the number to be checked for infinity.
    * @return true if the number is infinite, otherwise false.
    */
  def isInfinite(x: FuzzyNumber): Boolean = x.query(QueryOperationIsInfinite, false)

  /**
    * Performs the addition operation between two numbers, combining them
    * into a single resultant number as per the mathematical rules defined
    * by their specific types and representations.
    *
    * @param x the first number to be added
    * @param y the second number to be added
    * @return the result of adding the two given numbers
    */
  def plus(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber = x match {
    case FuzzyNumber(Right(0), PureNumber, None) =>
      y
    case z: FuzzyNumber =>
      if (y == FuzzyNumber(Right(0), PureNumber, None)) x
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
  def times(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber = x match {
    case FuzzyNumber.zero =>
      FuzzyNumber.zero
    case FuzzyNumber.one =>
      y
    case a: FuzzyNumber =>
      y match {
        case FuzzyNumber.zero =>
          FuzzyNumber.zero
        case FuzzyNumber.one =>
          x
        // NOTE (#885) a fuzzy operand on either side takes the fuzzy product: before, only y was tested, and a
        // fuzzy x took the cases below, which multiply the nominal values but not the fuzz.
        case _ if a.fuzz.isDefined || y.fuzz.isDefined =>
          FuzzyNumber.times(a, y)
        case z: FuzzyNumber =>
          val (p, q) = a.alignValueTypes(z)
          (p.rep, q.rep) match {
            case (Scalar(_), PureNumber) =>
              doTimes(p, q, p.rep)
            case (PureNumber, Scalar(_)) =>
              doTimes(p, q, q.rep)
            case (f: Logarithmic, g: Logarithmic) if f == g =>
              prepareWithSpecialize(p.composeDyadic(q, f)(DyadicOperationPlus))
            // NOTE (#873) only where the logarithm of q is exact, as for 1, or 8 in Log2: otherwise the sum of
            // the exponents is fuzzy, and e x 2 was e∧(1 + ln 2), rendered "𝜀∧1.693147180559945≈", where 2 x e
            // was the decimal 5.43656365691809. Both now take the case below, and give the same decimal.
            case (f: Logarithmic, PureNumber) if q.signum > 0 && q.scale(f).fuzz.isEmpty =>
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
    * NOTE: This method is invoked only by `FuzzyNumber.doPower`, for a number with no fuzz.
    *
    * NOTE a TODO here asked for this to move into ExactNumber, "CAREFULLY", because the exponent may be
    * inexact (#250). Since #330 there is no ExactNumber class to move it to: it is the exact branch of
    * `FuzzyNumber.doPower`, and an inexact exponent is handled by the `None` branch below.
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
  def power(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber = {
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
  val protoNumberFunction: FuzzyNumber => ProtoNumber => FuzzyNumber = number => protoNumber => number.make(protoNumber._1, protoNumber._2)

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
  private def product4(rep1: Representation, p: FuzzyNumber, q: FuzzyNumber, rep2: Representation) =
    rep1.multiply(p.nominalValue, q.nominalValue, rep2) match {
      case Some((v, f, _)) =>
        p.make(v, f)
      case None =>
        times(p.scale(PureNumber), q.scale(PureNumber))
    }

  /**
    * Method to raise an (exact) Number to a Rational power.
    * NOTE a CONSIDER asked whether this belonged in ExactNumber (#250). It serves the exact branch of
    * `FuzzyNumber.doPower`, through `power` above; since #330 that is where it belongs.
    *
    * @param x the base Number.
    * @param r the power.
    * @return an exact Number (CHECK is that correct?)
    */
  private def power(x: FuzzyNumber, r: Rational): FuzzyNumber =
    if (r.isZero) FuzzyNumber.one
    else if (r.isUnity || x == FuzzyNumber.one) x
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
                    FuzzyNumber(r.toDouble)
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
  private def root(n: FuzzyNumber, i: Int): Option[FuzzyNumber] = i match {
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
  private def power(n: FuzzyNumber, i: Int) = i match {
    case x if x > 0 =>
      LazyList.continually(n).take(x).product
    case x =>
      LazyList.continually(FuzzyNumber.inverse(n)).take(-x).product
  }

  /**
    * Performs the multiplication operation between two numbers using a given representation.
    *
    * @param p      the first number to be multiplied
    * @param q      the second number to be multiplied
    * @param rep    an instance of Representation representing specific configuration or scaling rules for the operation
    * @return the result of multiplying the two numbers, represented as a Number
    */
  def doTimes(p: FuzzyNumber, q: FuzzyNumber, rep: Representation): FuzzyNumber = {
    // NOTE the rounding is recorded before specialize, which would take a whole Double for exact (#898).
    p.rep.multiply(p.nominalValue, q.nominalValue, q.rep).map(protoNumberFunction(p)).map(withRounding(p, q, _)(_ * _)) getOrElse
      prepareWithSpecialize(p.composeDyadic(q, rep)(DyadicOperationTimes).map(withRounding(p, q, _)(_ * _)))
  }

  /**
    * Gives an exact result of exact scalar operands the rounding of the Double it is held in, when
    * the exact result is not that Double: half an ULP, a Box (IEEE 754).
    *
    * NOTE until #898 an exact product or sum was exact whatever it was held in, so 0.1 x 3.0, both
    * exact Doubles, gave an exact 0.30000000000000004, where the true product is
    * 0.30000000000000001665. A quotient already recorded its rounding, through the inverse.
    *
    * @param p      the first operand.
    * @param q      the second operand.
    * @param result the result as computed.
    * @param f      the operation, in exact Rational arithmetic.
    * @return result, with the fuzz of its rounding where it was rounded.
    */
  private[numerical] def withRounding(p: FuzzyNumber, q: FuzzyNumber, result: FuzzyNumber)(f: (Rational, Rational) => Rational): FuzzyNumber = {
    def exact(v: Value): Option[Rational] = v match {
      case Right(i) => Some(Rational(i))
      case Left(Right(r)) => Some(r)
      case Left(Left(Some(x))) if java.lang.Double.isFinite(x) => Rational.createExact(x).toOption
      case _ => None
    }

    def isScalar(n: FuzzyNumber): Boolean = n.rep match {
      case Scalar(_) => true
      case _ => false
    }

    (result.nominalValue, result.fuzz) match {
      case (Left(Left(Some(x))), None) if x != 0.0 && java.lang.Double.isFinite(x) && p.fuzz.isEmpty && q.fuzz.isEmpty && isScalar(p) && isScalar(q) && isScalar(result) && p.rep == q.rep =>
        val rounded = for (a <- exact(p.nominalValue); b <- exact(q.nominalValue); z <- exact(result.nominalValue)) yield f(a, b) != z
        if (rounded.contains(true)) result.make(Some(AbsoluteFuzz(math.ulp(x) / 2, Box))) else result
      case _ =>
        result
    }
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
  private def plusAligned(x: FuzzyNumber, y: FuzzyNumber): FuzzyNumber = (x, y) match {
    // NOTE these tested the class, which meant "has fuzz" until #330.
    case (FuzzyNumber(_, _, Some(_)), _) | (_, FuzzyNumber(_, _, Some(_))) =>
      FuzzyNumber.plus(x, y)
    case _ =>
      val (p, q) = x.alignValueTypes(y)
      // NOTE the rounding is recorded before specialize, which would take a whole Double for exact (#898).
      prepareWithSpecialize(p.composeDyadic(q, p.rep)(DyadicOperationPlus).map(withRounding(p, q, _)(_ + _)))
  }

  private[numerical] def normalizeRoot(x: FuzzyNumber): Field = {
    val result: FuzzyNumber = x.scale(PureNumber)
    RealField(result)
  }
}