/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{Fuzz, Fuzziness}
import scala.language.implicitConversions


/**
  * Represents a numeric value with an optional level of fuzziness or uncertainty.
  * Fuzziness quantifies the margin of error or uncertainty associated with the value.
  * NOTE this was in the library until 1.14.0, where its one use was a single fuzz combination in
  * algebra's `Structure.toReal` (#326). It now lives in the tests, as a simple `Fuzz[Double]` with a
  * `Numeric` instance for the series specs.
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
    // NOTE both go through Fuzziness.combine, which first puts the two fuzzes in one style: absolute
    // for a sum, relative for a product, as GUM 5.1.2 composes them. Until #847 each called
    // Fuzziness.* on the two fuzzes as they came, so an absolute fuzz beside a relative one (the
    // doublePrecision default for an operand without fuzz) threw "incompatible styles", and two
    // relative fuzzes were added as if relative uncertainties of a sum composed.
    def plus(x: FuzzyDouble, y: FuzzyDouble): FuzzyDouble =
      FuzzyDouble(x.x + y.x, combineFuzz(x, y, relative = false))

    def times(x: FuzzyDouble, y: FuzzyDouble): FuzzyDouble =
      FuzzyDouble(x.x * y.x, combineFuzz(x, y, relative = true))

    private def combineFuzz(x: FuzzyDouble, y: FuzzyDouble, relative: Boolean): Option[Fuzziness[Double]] =
      Fuzziness.combine(x.x, y.x, relative, independent = true)(
        (x.fuzz orElse Some(Fuzziness.doublePrecision), y.fuzz orElse Some(Fuzziness.doublePrecision)))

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
      * NOTE the difference is taken directly rather than through `minus`: compare needs only each
      * operand's one-sigma width, not a combined fuzz. (Until #847, `plus` also threw when one
      * operand's fuzz was absolute and the other's relative.)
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