/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.core.inner.{Fuzziness, PureNumber, Rational, Representation, Value}
import com.phasmidsoftware.number.core.numerical.FuzzyNumber

import scala.util.{Success, Try}

/**
  * A `Number` held as a `Rational` value with an optional fuzz: the common base of `Real` and
  * `RationalNumber` (#949).
  *
  * Since #689 a `Real` holds a `Rational`, so the two hold the same thing and differ only in their
  * domain (R or Q) and in whether they may carry fuzz: a `RationalNumber` never does, as it takes
  * its `fuzz` from `Exact`. What depends only on the value and the fuzz is defined here once.
  *
  * NOTE a trait rather than an abstract class, so that `RationalNumber` can take `fuzz` from `Exact`
  * as a `lazy val`, which a constructor parameter could not be overridden by.
  *
  * NOTE what still differs is left to each class: the typeclass instances (`Real` is a ring,
  * `RationalNumber` a field), the operators typed to each, `zero` and `one`, `normalize`,
  * `convert`, and the rendering, where an exact `Real` and a `RationalNumber` of the same value
  * render differently (0.5 and ½). `isExact`, `isZero`, `isUnity` and `asDouble` stay where they
  * are, since `ExactNumber` already defines them for `RationalNumber` and `WholeNumber`.
  */
trait RationalValued extends Number with MaybeFuzzy {

  /**
    * The value, held exactly.
    */
  def value: Rational

  /**
    * The fuzz, if any: `None` for an exact value, and always `None` for a `RationalNumber`.
    */
  def fuzz: Option[Fuzziness[Double]]

  /**
    * The fuzz, as `MaybeFuzzy` names it.
    */
  lazy val maybeFuzz: Option[Fuzziness[Double]] = fuzz

  /**
    * The value as a `Double`, without regard to the fuzz.
    */
  lazy val nominalValue: Double = value.toDouble

  /**
    * The value as a `Double`, if it is exact.
    * NOTE: do NOT implement this to return a `Double` for a fuzzy value -- only for an exact one.
    */
  override lazy val maybeDouble: Option[Double] =
    Option.when(isExact)(value.toDouble)

  /**
    * The value as a `Double`, fuzzy or not.
    */
  override lazy val toDouble: Double = value.toDouble

  /**
    * The value as a `Rational`, if it is exact: `Some` for a `RationalNumber` and for an exact `Real`.
    *
    * NOTE this was `Real.toRational` until #949, which clashed with `Q.toRational: Rational`.
    */
  lazy val maybeRational: Option[Rational] = Option.when(isExact)(value)

  /**
    * Compare this with another `Structure` exactly, if both are exact.
    *
    * NOTE exact, now that both hold a `Rational` (#689). Before #949 `Real` and `RationalNumber`
    * each had a version of this.
    *
    * NOTE another exact `Structure` is compared through its `Real` only if that `Real` is exact
    * too. `Angle.pi` is exact, but its `Real` is an approximation, and comparing its value as if
    * exact gave an answer `Real.compareExact` had no right to (#949).
    *
    * @param that the `Structure` to compare with.
    * @return `Some` of the comparison if both are exact and comparable, else `None`.
    */
  def compareExact(that: Structure): Option[Int] =
    if isExact && that.isExact then
      that match {
        case x: RationalValued =>
          Some(value.compare(x.value))
        case WholeNumber(x) =>
          Some(value.compare(Rational(x)))
        case n =>
          n.convert(Real.zero) filter (_.isExact) map (x => value.compare(x.value))
      }
    else
      None

  /**
    * Two values held as `Rational`s are equivalent if their values are equal and they are equally
    * well known: an exact value is never equivalent to a fuzzy one, however narrow its fuzz.
    *
    * NOTE no normalization is needed, and a percentage is the same quantity as the number it marks.
    * `==` still compares the representation (#704).
    *
    * @param that the `Eager` to compare with.
    * @return `Success` of whether the two are equivalent.
    */
  override def eqv(that: Eager): Try[Boolean] = that match {
    case b: RationalValued =>
      Success(value == b.value && sameFuzziness(b))
    case _ =>
      super.eqv(that)
  }

  /**
    * This value as a core `FuzzyNumber` in the given representation.
    *
    * NOTE `.toDouble`, because a fuzzy `FuzzyNumber` always carries a `Double` (#682). This called
    * `new FuzzyNumber` until #666 and so bypassed the companion's half-ULP floor.
    *
    * @param rep the representation.
    * @return a `FuzzyNumber` with this value and fuzz.
    */
  def toFuzzyNumber(rep: Representation): FuzzyNumber =
    FuzzyNumber(Value.fromDouble(Some(value.toDouble)), rep, fuzz)

  /**
    * This value as a core `FuzzyNumber` in the `PureNumber` representation.
    */
  lazy val toOldFuzzyNumber: FuzzyNumber = toFuzzyNumber(PureNumber)

  /**
    * Determine whether this and another value of equal value are equally well known (#704).
    *
    * NOTE an exact value is NOT equal to a fuzzy one, however narrow its fuzz: `isExact` is
    * `fuzz.isEmpty`. `Fuzziness.sameQuantity` asks whether two fuzzes say the same thing about the
    * same value, which comparing them by constructor did not.
    *
    * @param that the other value.
    * @return true if both are exact, or both are fuzzy with the same quantity of fuzz.
    */
  private def sameFuzziness(that: RationalValued): Boolean = (fuzz, that.fuzz) match {
    case (None, None) =>
      true
    case (Some(f), Some(g)) =>
      Fuzziness.sameQuantity(value.toDouble, f, g)
    case _ =>
      false
  }
}
