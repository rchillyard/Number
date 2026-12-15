/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{Fuzz, Fuzziness}
import scala.language.implicitConversions


/**
  * Represents a numeric value with an optional level of fuzziness or uncertainty.
  * Fuzziness quantifies the margin of error or uncertainty associated with the value.
  * NOTE that this class has no obvious "raison d'etre."
  * It is structurally the same as `RealField` in the algebra module, but missing a lot of functionality.
  * CONSIDER eliminating this class. (#326)
  *
  * @param x    The numeric value represented by this instance.
  * @param fuzz An optional fuzziness object that describes the level and type of uncertainty.
  */
case class FuzzyDouble(x: Double, fuzz: Option[Fuzziness[Double]]) extends Fuzz[Double] {
  /**
    * Adds the provided fuzziness to the current `Fuzz[T]` and returns the resulting value.
    * This method may utilize the fuzziness parameter for calculations where applicable.
    *
    * @param f the fuzziness to add, represented as a Fuzziness[T].
    * @return a Number that represents the result of adding the provided fuzziness.
    */
  def addFuzz(f: Fuzziness[Double]): Fuzz[Double] =
    copy(fuzz = Fuzziness.combine(x, 0.0, f.style, independent = false)(fuzz, Some(f)))
}

object FuzzyDouble {
  def apply(x: Double): FuzzyDouble = FuzzyDouble(x, None)

  implicit def double2FuzzyDouble(x: Double): FuzzyDouble = FuzzyDouble(x)

  implicit def int2FuzzyDouble(x: Int): FuzzyDouble = FuzzyDouble(x)

  trait FuzzyDoubleIsNumeric extends Numeric[FuzzyDouble] {
    // NOTE each passes the RESULT's magnitude, which is the value the combined fuzz describes and
    // what Rule 1's floor is scaled by (#750). Both default to `doublePrecision`, a relative fuzz,
    // so today neither reaches the side that reads it -- but a fuzz supplied by the caller may be
    // absolute, and then it does.
    def plus(x: FuzzyDouble, y: FuzzyDouble): FuzzyDouble = {
      val z = x.x + y.x
      new FuzzyDouble(z, Some(x.fuzz.getOrElse(Fuzziness.doublePrecision).*(y.fuzz.getOrElse(Fuzziness.doublePrecision), independent = true, z)))
    }

    def times(x: FuzzyDouble, y: FuzzyDouble): FuzzyDouble = {
      val z = x.x * y.x
      new FuzzyDouble(z, Some(x.fuzz.getOrElse(Fuzziness.doublePrecision).*(y.fuzz.getOrElse(Fuzziness.doublePrecision), independent = true, z)))
    }

    def negate(x: FuzzyDouble): FuzzyDouble = FuzzyDouble(-x.x, x.fuzz)

    def fromInt(x: Int): FuzzyDouble = FuzzyDouble(x)

    def toInt(x: FuzzyDouble): Int = x.x.toInt

    def toLong(x: FuzzyDouble): Long = x.x.toLong

    def toFloat(x: FuzzyDouble): Float = x.x.toFloat

    def toDouble(x: FuzzyDouble): Double = x.x

    /**
      * Compares two `FuzzyDouble`s: 0 when their difference lies within one sigma of the two fuzzes
      * combined in quadrature, as `FuzzyNumber.compare` decides it, otherwise the sign of the
      * difference. Two exact values are compared exactly.
      *
      * NOTE until #328 this tested `diff.x < math.abs(diff.x)`, which holds exactly when the
      * difference is negative, so every x < y compared EQUAL while x > y gave 1. The fuzz was
      * computed and never read.
      *
      * NOTE the difference is taken directly rather than through `minus`, which goes through `plus`,
      * and `plus` throws when one operand's fuzz is absolute and the other's relative (#847).
      */
    def compare(x: FuzzyDouble, y: FuzzyDouble): Int =
      def sigma(f: FuzzyDouble): Double =
        f.fuzz.flatMap(_.normalize(f.x, relative = false)).map(_.wiggle(Fuzziness.oneSigma)).getOrElse(0.0)
      val diff = x.x - y.x
      if (math.abs(diff) <= math.hypot(sigma(x), sigma(y))) 0 else diff.sign.toInt

    def minus(x: FuzzyDouble, y: FuzzyDouble): FuzzyDouble =
      plus(x, negate(y))

    def parseString(str: String): Option[FuzzyDouble] = // CONSIDER adding double-precision fuzziness (#329)
      str.toDoubleOption map (x => FuzzyDouble(x, None))
  }

  implicit object FuzzyDoubleIsNumeric extends FuzzyDoubleIsNumeric
}