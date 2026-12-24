/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.inner.Notation.{sELatin, sI, sPi, sPower}

/**
  * The behaviour that the class `ExactNumber` used to give, which `FuzzyNumber` calls on when it has no
  * fuzz. Each of these is to be unified with its fuzzy counterpart, one at a time (#330).
  *
  * TODO implement scientific notation by having representations such os 10∧3, 10∧6, etc. (alternatively, add a separate parameter) (#316)
  */
private[numerical] object NoFuzz {

  /**
    * Calculates the logarithm of a given exact number `x` with base `b`.
    * The method searches for an integer value `i` in the range -10 to 10 such that
    * raising `b` to the power of `i` equals `x`. If such an `i` is found, it is
    * returned wrapped in an `Option` as a `Number`. Otherwise, returns `None`.
    *
    * @param x the number for which the logarithm is to be calculated.
    * @param b the base of the logarithm.
    * @return an `Option` containing the logarithm result as a `Number` if
    *         an integer solution exists within the searched range, or `None` otherwise.
    */
  def log(x: FuzzyNumber, b: FuzzyNumber): Option[FuzzyNumber] =
    (for {
      i <- -10 to 10
      z <- Option.when((b `power` i) == x)(i)
    } yield z).headOption.map(FuzzyNumber(_)) // TODO we can improve on this, I think (#318)

  /**
    * Whether an exact number is equivalent to another `Numerical`.
    *
    * @param n          an exact number.
    * @param x          the other `Numerical`.
    * @param confidence the confidence, which matters only where `x` is fuzzy.
    * @return true if the two are considered the same.
    */
  private[numerical] def isSame(n: FuzzyNumber, x: Numerical, confidence: Double): Boolean = x match {
    case RealField(m) =>
      n.isSame(m, confidence)
    case m: FuzzyNumber if m.fuzz.isDefined =>
      m.isSame(n, confidence)
    case m@FuzzyNumber(v, f, None) =>
      Value.isEqual(n.nominalValue, v) && n.rep == f || n.doSubtract(m).isZero
    case c: Complex =>
      c.isSame(RealField(n), confidence)
    case _ =>
      false
  }

  /**
    * Some trivial simplifications of an exact number.
    *
    * @param n an exact number.
    * @return either n or a simplified Number.
    */
  private[numerical] def simplify(n: FuzzyNumber): FuzzyNumber = (n.rep, n.nominalValue) match {
    case (Logarithmic(_), Right(0)) =>
      FuzzyNumber.one
    case (Logarithmic(_), Left(Right(Rational.negInfinity))) =>
      FuzzyNumber.zero
    case (Logarithmic(_), Left(Right(Rational.infinity))) =>
      FuzzyNumber(Value.fromRational(Rational.infinity), PureNumber, None)
    case (Euler, Right(1)) => // this is `e∧i𝛑`, which equals `-1` by Euler's Identity
      FuzzyNumber(-1)
    case (Euler, Left(Right(Rational.half))) => // this is `e∧i𝛑/2`, which equals `i` by Euler's Identity
      FuzzyNumber.i
    // NOTE this handles all roots (of which there are currently only SquareRoot and CubeRoot)
    case (NthRoot(k), v) =>
      v match {
        case Right(x) =>
          (Rational.squareRoots.get(x) map (n.make(_, PureNumber))).getOrElse(n)
        case Left(Right(r)) =>
          r.root(k) match {
            case Some(x) =>
              FuzzyNumber(Value.fromRational(x), PureNumber, None)
            case _ =>
              n
          }
        case Left(Left(Some(_))) =>
          n.scale(PureNumber)
        case _ =>
          n
      }
    case _ =>
      n
  }

  /**
    * Render an exact number.
    *
    * @param n an exact number.
    * @return its rendering.
    */
  private[numerical] def render(n: FuzzyNumber): String = n.rep match {
    case SquareRoot =>
      SquareRoot.render(n.nominalValue)
    case _ =>
      n.toString
  }

  /**
    * An exact number in String form, including the representation.
    *
    * @param n an exact number.
    * @return a String.
    */
  private[numerical] def toString(n: FuzzyNumber): String = n.modulate match {
    case FuzzyNumber.pi =>
      Radian.toString
    case FuzzyNumber(Right(-1), Radian, None) =>
      "-" + Radian.toString
    case _ =>
      val sb = new StringBuilder()
      n.rep match {
        case Euler =>
          sb.append(s"$sELatin$sPower$sI${Value.valueToString(n.nominalValue, skipOne = true)}$sPi")
        case Logarithmic(_) =>
          sb.append(n.rep.render(n.nominalValue))
        case Scalar(_) =>
          sb.append(Value.valueToString(n.nominalValue, skipOne = false))
          sb.append(n.rep.toString)
        case InversePower(_) =>
          sb.append(n.rep.render(n.nominalValue))
        case _ =>
          throw CoreException(s"representation is not matched: ${n.rep}")
      }
      sb.toString
  }
}
