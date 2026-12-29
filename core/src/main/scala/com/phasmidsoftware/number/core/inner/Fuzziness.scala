/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.misc.FuzzyNumberException
import com.phasmidsoftware.number.core.misc.Variance.{convolution, rootSumSquares}
import com.phasmidsoftware.number.core.inner.Fuzziness.{oneSigma, toDecimalPower}
import com.phasmidsoftware.number.core.inner.HasValue.DoubleHasValue
import org.apache.commons.math3.special.Erf.{erf, erfInv}

import scala.annotation.unused
import scala.math.Numeric.DoubleIsFractional
import scala.util.Try

/**
  * This trait models the behavior of fuzziness.
  *
  * See also related trait Fuzzy[X].
  *
  * @tparam T the underlying type of the fuzziness. Usually Double for fuzzy numerics.
  */
sealed trait Fuzziness[T] {
  /**
    * The fuzz exactly as it was stated, where it was written rather than computed (#1088): the magnitude of
    * an `AbsoluteFuzz` (0.005 is 1/200), the tolerance of a `RelativeFuzz` (0.61% is 61/10000). Rendering uses
    * it in place of the `Double`, which is not exact. Every operation that computes a new fuzz drops it, since
    * propagation is not closed over the rationals; it takes no part in equality or hashing.
    *
    * NOTE this stands beside the `Double` until `Fuzziness` can hold a `Rational` itself (#1102).
    */
  def stated: Option[Rational]

  /**
    * One of two shapes for the probability density function:
    * Gaussian (normal distribution);
    * Box (uniform distribution).
    */
  val shape: Shape

  /**
    * True if this is relative Fuzziness as opposed to absolute fuzz.
    */
  val style: Boolean

  /**
    * Transform this Fuzziness[T] according to func.
    * Typically, func will be the relative fuzz function arising from a monadic operation.
    *
    * @param func the function to apply to this Fuzziness[T].
    * @return an (optional) transformed version of Fuzziness[T].
    */
  def transform[U: HasValue, V: HasValue](func: T => V)(t: T): Fuzziness[U]

  /**
    * Perform a convolution on this Fuzziness[T] with the given addend.
    * There are two different Fuzziness[T] shapes, and they clearly have different effects.
    * When the shapes are absolute, this operation is suitable for the addition of Numbers.
    * When the shapes are relative, this operation is suitable for multiplication of Numbers.
    *
    * Whether or not this is a true convolution, I'm not sure.
    * But, it is an operation to combine two probability density functions and, as such, f * g = g * f.
    *
    * @param convolute   the convolute, which must have the same shape as this.
    * @param independent true if the fuzz distributions are independent.
    * @param value       the magnitude the COMBINED fuzz will describe, which is what Rule 1's
    *                    floor is scaled by (#750). An implementation stated in relative terms
    *                    ignores it, because a ratio carries no units; an absolute one cannot,
    *                    because a half-width means nothing without the value it is a width of.
    *                    Added here rather than taken from a constant because `Fuzziness` by
    *                    design does not know what it is an uncertainty ABOUT, so the value has to
    *                    come from the caller that does.
    * @return the convolution of this and the convolute.
    */
  def *(convolute: Fuzziness[T], independent: Boolean, value: Double): Fuzziness[T]

  /**
    * Method to possibly change the style of this `Fuzziness[T]`.
    *
    * @param t        the magnitude of the relevant `Number`.
    * @param relative if true then change to Relative (if Absolute).
    * @return the (optional) `Fuzziness` as a Relative or Absolute `Fuzziness`, according to relative.
    */
  def normalize(t: T, relative: Boolean): Option[Fuzziness[T]]

  /**
    * Method to convert this Fuzziness[T] into a Fuzziness[T] with Gaussian shape.
    *
    * @return the equivalent Fuzziness[T] with Gaussian shape.
    */
  def normalizeShape: Fuzziness[T]

  /**
    * Method to yield a String to render the given T value.
    * The result is qualified by a Boolean indicating if the value is embedded in the result.
    *
    * @param t               a T value.
    * @param forceScientific if true, always use scientific notation regardless of value magnitude.
    * @return a tuple of a Boolean and a String that is the textual rendering of t with this Fuzziness applied.
    */
  def getQualifiedString(t: T, forceScientific: Boolean = false): (Boolean, String)

  /**
    * A variation on toString where we render this Fuzziness as a percentage.
    *
    * @return a String which ends with the '%' character (provided that this Fuzziness is relative).
    */
  def asPercentage: String

  /**
    * Determine the half-width δ such that the cumulative probability P(-δ, δ) = 1 - confidence.
    * In other words, get the wiggle room: the range within which a random point will fall
    * with probability (1 - confidence).
    * NOTE that the greater the value of confidence, the smaller the resulting wiggle room.
    *
    * @param confidence the tail probability: the probability of a random point falling
    *                   *outside* the range [-δ, δ]. Typical value: oneSigma.
    * @return δ, the half-width of the symmetric interval around the mean.
    */
  def wiggle(confidence: Double = oneSigma): T

  /**
    * This fuzz's wiggle room expressed as a dimensionless RATIO at the given value (#744).
    *
    * `wiggle` erases the dimension: on a `RelativeFuzz` it is already a ratio and on an
    * `AbsoluteFuzz` it is a half-width in the units of the value, and the two are the same type.
    * That is how `NumberLike.asJavaNumber` came to compare a wiggle of unknown style against a
    * relative tolerance under a TODO for years (#361). These two methods are the way to make the
    * comparison in a stated dimension: each normalizes FIRST, at the value that carries the
    * units, and only then reads the wiggle off the form that proves what it is.
    *
    * @param t          the value this fuzz belongs to, which is what carries the units.
    * @param confidence the tail probability. Typical value: oneSigma.
    * @return the wiggle as a ratio, or `None` if no relative form exists (a zero value).
    */
  def relativeWiggleAt(t: T, confidence: Double = oneSigma): Option[RelativeTolerance] =
    normalize(t, relative = true) match {
      case Some(RelativeFuzz(tolerance, s)) =>
        Some(RelativeTolerance(s.wiggle(tolerance, confidence)))
      case _ =>
        None
    }

  /**
    * This fuzz's wiggle room expressed as a HALF-WIDTH in the units of the given value (#744).
    * The counterpart of `relativeWiggleAt`, which carries the whole explanation.
    *
    * @param t          the value this fuzz belongs to.
    * @param confidence the tail probability. Typical value: oneSigma.
    * @return the wiggle as a magnitude, or `None` if no absolute form exists.
    */
  def absoluteWiggleAt(t: T, confidence: Double = oneSigma)(using hv: HasValue[T]): Option[AbsoluteMagnitude] =
    normalize(t, relative = false) match {
      case Some(a@AbsoluteFuzz(_, _)) =>
        Some(AbsoluteMagnitude(hv.toDouble(a.wiggle(confidence))))
      case _ =>
        None
    }

  /**
    * Returns the tail of the error beyond |x|: the largest confidence c at which a number with this
    * fuzz and nominal value `x` is still probably zero, so that `wiggle(c) == |x|` (#887; see
    * `Shape` for the terms). In statistics, it is the p-value of the hypothesis that the true value
    * is zero. A Box or Trapezoid is treated as the Gaussian of the same standard deviation, as the
    * zero tests have always done (see `normalizeShape`).
    *
    * @param x the nominal value of the number.
    * @return the threshold confidence in [0, 1].
    */
  def thresholdConfidence(x: Double): Double

  /**
    * Creates a Fuzziness instance with an absolute fuzz value of zero,
    * using a Gaussian distribution. This can be used to represent the
    * absence of fuzziness or uncertainty in a value.
    *
    * @return a Fuzziness[U] instance with zero fuzziness and Gaussian shape.
    */
  def noFuzz[U >: T : HasValue]: Fuzziness[U] =
    AbsoluteFuzz(summon[HasValue[U]].fromDouble(0), Gaussian)

  /**
    * Creates a fuzziness value using the given input magnitude and applies a Gaussian distribution.
    * This is intended for the situation where we evaluate a series of terms until the remaining terms are
    * smaller than some threshold (the magnitude).
    * CONSIDER in general, we may want to apply a safety factor of 2 or 3 here. (#258)
    *
    * @param u the magnitude of the input value used to compute fuzziness.
    * @return a Fuzziness[Double] instance representing the absolute fuzziness with Gaussian distribution.
    */
  def uncertainty[U >: T : HasValue](u: U): Fuzziness[U] =
    AbsoluteFuzz(u, Gaussian)
}

/**
  * Relative fuzziness.
  *
  * NOTE `stated` takes no part in equality, hashing, `toString` or the extractor, which match on
  * the tolerance and shape as before (#1088).
  *
  * @param tolerance the error bound.
  * @param shape     the shape (Uniform, Gaussian, etc.)
  * @param stated    the tolerance exactly as it was written, if it was (#1088).
  * @tparam T the underlying type of the fuzziness. Usually Double for fuzzy numerics [must have HasValue].
  */
case class RelativeFuzz[T: HasValue](tolerance: Double, shape: Shape, stated: Option[Rational] = None) extends Fuzziness[T] {

  override def equals(other: Any): Boolean = other match {
    case that: RelativeFuzz[?] => tolerance == that.tolerance && shape == that.shape
    case _ => false
  }

  override def hashCode: Int = (tolerance, shape).##

  override def toString: String = s"RelativeFuzz($tolerance,$shape)"

  private val tv: HasValue[T] = summon[HasValue[T]]

  /**
    * Transform this Fuzziness[T] according to func.
    * Typically, func will be the derivative of the relevant Number function.
    *
    * @param func the function to apply to this Fuzziness[T].
    * @param t    the value of t (i.e., the input value) which will be passed into func.
    * @tparam U the underlying type of the result.
    * @tparam V the type of the quotient of T/U.
    * @return a transformed version of Fuzziness[U].
    */
  def transform[U: HasValue, V: HasValue](func: T => V)(t: T): Fuzziness[U] = {
    val duByDt: V = func(t)
    val dU: U = summon[HasValue[U]].multiply(summon[HasValue[T]].fromDouble(tolerance), duByDt)
    RelativeFuzz[U](summon[HasValue[U]].toDouble(dU), shape)
  }

  /**
    * This method takes a value of T on which to base a relative fuzz value.
    *
    * @param t the nominal value of the fuzzy number.
    * @return an optional RelativeFuzz[T]
    */
  def absolute(t: T): Option[AbsoluteFuzz[T]] = {
    // CONSIDER using multiply, scale, etc. (#323)
    Try(AbsoluteFuzz(tv.normalize(tv.times(tv.fromDouble(tolerance), t)), shape)).toOption
  }

  /**
    * Return either an AbsoluteFuzz equivalent or this, according to relative.
    *
    * @param t        the magnitude of the relevant Number.
    * @param relative if true then convert to RelativeFuzz otherwise wrap this in Some().
    * @return the (optional) Fuzziness as a Relative or Absolute Fuzziness, according to relative.
    */
  def normalize(t: T, relative: Boolean): Option[Fuzziness[T]] =
    if (relative)
      Some(this)
    else
      absolute(t) match {
        case Some(AbsoluteFuzz(mag, _)) if {
          val magDouble = summon[HasValue[T]].toDouble(mag)
          !magDouble.isInfinite && !magDouble.isNaN
        } =>
          absolute(t)
        case _ =>
          Some(this)
      }
  /**
    * Perform a convolution on this Fuzziness[T] with the given addend.
    * This operation is suitable for multiplication of Numbers.
    *
    * @param convolute   the convolute, which must have the same shape as this.
    * @param independent true if the distributions are independent.
    * @param value       unused on this side, and that is the statement rather than an oversight:
    *                    a relative tolerance is a ratio, so its noise floor is the same four unit
    *                    roundoffs whatever the value is (#750). `AbsoluteFuzz.*` is the override
    *                    that needs it.
    * @return the convolution of this and the convolute.
    */
  def *(convolute: Fuzziness[T], independent: Boolean, @unused value: Double): Fuzziness[T] = convolute match {
    case RelativeFuzz(t, Box) if this.shape == Box =>
      // Box ⊗ Box → Trapezoid, subject to the three-tier rules.
      Fuzziness.applyRules(RelativeTolerance(tolerance), RelativeTolerance(t), Fuzziness.relativePrecisionFloor, linear = true) {
        val (a, b) = (math.min(tolerance, t), math.max(tolerance, t))
        RelativeFuzz(a + b, Trapezoid.ofHalfWidths(a, b))
      } match {
        case Left(m) => RelativeFuzz(m.toDouble, Box)
        case Right(r) => r
      }
    case RelativeFuzz(t, thatShape) =>
      // All other combinations → Gaussian via sigmas, subject to the three-tier rules.
      // NOTE each sigma is taken at its OWN magnitude, which is what makes a scale-free shape work:
      // `this`'s scale is `tolerance` and the convolute's is `t` (#712).
      val sigma1 = this.shape match {
        case tr: Trapezoid => tr.sigma(tolerance)
        case Box => Box.toGaussianRelative(tolerance)
        case Gaussian => tolerance
      }
      val sigma2 = thatShape match {
        case tr: Trapezoid => tr.sigma(t)
        case Box => Box.toGaussianRelative(t)
        case Gaussian => t
      }
      Fuzziness.applyRules(RelativeTolerance(sigma1), RelativeTolerance(sigma2), Fuzziness.relativePrecisionFloor) {
        RelativeFuzz(Gaussian.convolutionProduct(sigma1, sigma2, independent), Gaussian)
      } match {
        // NOTE where one term was dropped, the other is returned as it was, shape and all: a term
        // that changes nothing must change nothing (#680, #971).
        case Left(m) if m.toDouble == sigma1 => this
        case Left(m) if m.toDouble == sigma2 => convolute
        case Left(m) => RelativeFuzz(m.toDouble, Gaussian)
        case Right(r) => r
      }
    case _ =>
      throw FuzzyNumberException(s"* operation on incompatible styles: $this, $convolute, shapes: ($shape, ${convolute.shape})")
  }

  /**
    * Yield a Fuzziness[T] that is Gaussian (either this or derivative of this).
    */
  lazy val normalizeShape: Fuzziness[T] = shape match {
    case Gaussian =>
      this
    case Box =>
      RelativeFuzz(Box.toGaussianRelative(tolerance), Gaussian)
    case t: Trapezoid =>
      RelativeFuzz(t.sigma(tolerance), Gaussian)
  }

  /**
    * Render this Fuzziness as with a given T value.
    *
    * @param t the T value.
    * @return a String which is the textual rendering of t with this Fuzziness applied.
    */
  def getQualifiedString(t: T, forceScientific: Boolean = false): (Boolean, String) =
  {
    lazy val absoluteFuzz = absolute(t)
    lazy val tuple = false -> asPercentage
    lazy val maybeAbsTuple = absoluteFuzz.map(_.getQualifiedString(t, forceScientific))
    (Option.when(rendersAsPercentage)(tuple) orElse maybeAbsTuple).getOrElse(tuple)
  }

  /**
    * Whether this relative fuzz is rendered as a percentage, "4.0±3.5%", rather than in absolute
    * terms: above `Notation.percentageAbove`, 0.01% by default (#927). `FuzzyNumber.render` asks this too, so that a Box this coarse keeps its
    * percentage rather than an asterisk (#874).
    *
    * NOTE not a Gaussian: a ± states an interval, and is read back as a Box (#1072), which bounds a Box or a
    * Trapezoid of the same half-width. A Gaussian is a standard uncertainty, which is stated in brackets,
    * 67.65(41), as the GUM asks (JCGM 100:2008 §7.2.2) (#1081).
    */
  lazy val rendersAsPercentage: Boolean = tolerance > Notation.percentageAbove && shape != Gaussian

  /**
    * A variation on toString where we render this relative Fuzziness as a percentage.
    * Trailing zeros are stripped (e.g. "0.5%" not "0.50%", "2%" not "2.0%").
    *
    * @return a String which ends with the '%' character.
    */
  def asPercentage: String = {
    val percentage = tolerance * 100

    // NOTE a stated tolerance is written as it was stated: 0.61% is 0.61%, which needs no rounding (#1088).
    val exact = stated.flatMap(_.toBigDecimal).map(_.underlying.movePointRight(2).stripTrailingZeros)
    if (exact.isDefined) return exact.get.toPlainString + Percent

    if (percentage == 0.0) return s"0$Percent"

    val absPercentage = math.abs(percentage)

    // Calculate decimals to show ~2 significant figures
    val decimals = if (absPercentage >= 1) 1
    else math.max(1, -math.floor(math.log10(absPercentage)).toInt + 1)

    BigDecimal(percentage)
      .setScale(decimals, BigDecimal.RoundingMode.HALF_UP)
      .underlying
      .stripTrailingZeros
      .toPlainString + Percent
  }

  /**
    * Determine the range +- t such that the probability of a random point being within that range is `p`,
    * and where tolerance signifies the extent of the PDF.
    * In other words get the wiggle room.
    * NOTE that the greater the value of p, the smaller the result
    *
    * @param confidence the confidence we wish to have in the result: typical value: oneSigma
    * @return the value of t at which the probability density is exactly transitions from likely to not likely.
    */
  def wiggle(confidence: Double = oneSigma): T =
    tv.fromDouble(shape.wiggle(tolerance, confidence))

  /**
    * The tail of the error beyond |x|, as the trait describes. A relative fuzz is an absolute one of
    * size tolerance · |x| at the value x, so the answer depends only on the tolerance.
    *
    * NOTE this used to compare |x| with the tolerance itself, a ratio, so a small value with a
    * relative fuzz looked probably zero (#889).
    *
    * @param x the nominal value of the number.
    * @return the threshold confidence in [0, 1].
    */
  def thresholdConfidence(x: Double): Double = normalizeShape match {
    case _ if x == 0 =>
      1.0
    case RelativeFuzz(t, s) =>
      s.thresholdConfidence(math.abs(x), t * math.abs(x))
    case AbsoluteFuzz(_, _) =>
      throw FuzzyNumberException(s"RelativeFuzz.thresholdConfidence: normalizeShape changed the style of $this")
  }

  /**
    * True.
    */
  val style: Boolean = true
}

object RelativeFuzz {
  /**
    * The extractor matches the tolerance and shape, as it did before `stated` was added (#1088).
    */
  def unapply[T](f: RelativeFuzz[T]): (Double, Shape) = (f.tolerance, f.shape)
}

/**
  * Absolute Fuzziness.
  *
  * @param magnitude the magnitude of the fuzz.
  * @param shape     the shape of the fuzz.
  * @tparam T the underlying type of the fuzziness. Usually Double for fuzzy numerics.
  */
case class AbsoluteFuzz[T: HasValue](magnitude: T, shape: Shape, stated: Option[Rational] = None) extends Fuzziness[T] {
  private val tv = summon[HasValue[T]]

  override def equals(other: Any): Boolean = other match {
    case that: AbsoluteFuzz[?] => magnitude == that.magnitude && shape == that.shape
    case _ => false
  }

  override def hashCode: Int = (magnitude, shape).##

  override def toString: String = s"AbsoluteFuzz($magnitude,$shape)"

  /**
    * The magnitude as an exact decimal, where it was stated as one (#1088). `None` for a computed fuzz,
    * whose magnitude is only a `Double`.
    */
  lazy val statedDecimal: Option[java.math.BigDecimal] =
    stated.flatMap(_.toBigDecimal).map(_.underlying)

  /**
    * This method takes a value of T on which to base a relative fuzz value.
    * NOTE: if t is zero, we will return None, which means the conversion to relative form failed.
    * The caller should keep the original absolute fuzz rather than treating this as an exact number.
    *
    * @param t the nominal value of the fuzzy number.
    * @return an optional RelativeFuzz[T]
    */
  def relative(t: T): Option[RelativeFuzz[T]] = {
    val value = RelativeFuzz(tv.toDouble(tv.normalize(tv.div(magnitude, t))), shape)
    Try(value).toOption
  }

  /**
    * Transform this Fuzziness[T] according to func.
    * Typically, func will be the derivative of the relevant Number function.
    *
    * @param func the function to apply to this Fuzziness[T].
    * @return an (optional) transformed version of Fuzziness[T].
    */
  def transform[U: HasValue, V: HasValue](func: T => V)(t: T): Fuzziness[U] = {
    val duByDt: V = func(t)
    val dU: U = summon[HasValue[U]].multiply(magnitude, duByDt)
    AbsoluteFuzz(dU, shape)
  }

  /**
    * Return either a RelativeFuzz equivalent or this, according to relativeStyle.
    *
    * @param t             the magnitude of the relevant Number.
    * @param relativeStyle if true then convert to Absolute otherwise wrap this in Some().
    * @return the (optional) Fuzziness as a Relative or Absolute Fuzziness, according to relative.
    */
  def normalize(t: T, relativeStyle: Boolean): Option[Fuzziness[T]] =
    if (relativeStyle)
      relative(t) match {
        case Some(RelativeFuzz(tol, _)) if !tol.isInfinite && !tol.isNaN =>
          relative(t)
        case _ =>
          Some(this) // Fallback to original absolute fuzz
      }
    else
      Some(this)

  /**
    * Convolves the current instance of `Fuzziness[T]` with another `Fuzziness[T]`
    * instance based on the specified parameters, producing a new `Fuzziness[T]`
    * instance. The behavior of the convolution depends on the shape and magnitude
    * of the `Fuzziness[T]` instances involved.
    *
    * @param convolute   The `Fuzziness[T]` instance to convolve with the current instance.
    * @param independent A boolean indicating whether the two fuzzy distributions are independent.
    * @param value       the magnitude the combined fuzz will describe. Rule 1's floor is a RATIO,
    *                    and this is what converts it into the half-width this side compares
    *                    against (#750): without it the gate was a fixed 4.44E-16, which is
    *                    double-precision noise only where the value is about 1.
    * @return A new `Fuzziness[T]` instance as the result of the convolution operation.
    * @throws com.phasmidsoftware.number.core.misc.FuzzyNumberException If the operation involves incompatible styles of fuzzy distributions.
    */
  def *(convolute: Fuzziness[T], independent: Boolean, value: Double): Fuzziness[T] = convolute match {
    case AbsoluteFuzz(m, Box) if this.shape == Box =>
      // Box ⊗ Box → Trapezoid, subject to the three-tier rules.
      val mA = tv.toDouble(magnitude)
      val mB = tv.toDouble(m)
      Fuzziness.applyRules(AbsoluteMagnitude(mA), AbsoluteMagnitude(mB), Fuzziness.precisionFloorAt(value), linear = true) {
        val (a, b) = (math.min(mA, mB), math.max(mA, mB))
        AbsoluteFuzz(tv.fromDouble(a + b), Trapezoid.ofHalfWidths(a, b))
      } match {
        case Left(m) => AbsoluteFuzz(tv.fromDouble(m.toDouble), Box)
        case Right(r) => r
      }
    case AbsoluteFuzz(m, _) =>
      // All other combinations → Gaussian via sigmas, subject to the three-tier rules.
      // NOTE each sigma is taken at its OWN magnitude (#712); see the same NOTE in RelativeFuzz.*.
      val sigma1 = this.shape match {
        case tr: Trapezoid => tr.sigma(tv.toDouble(magnitude))
        case Box => Box.toGaussianRelative(tv.toDouble(magnitude))
        case Gaussian => tv.toDouble(magnitude)
      }
      val sigma2 = convolute.shape match {
        case tr: Trapezoid => tr.sigma(tv.toDouble(m))
        case Box =>
          Box.toGaussianRelative(tv.toDouble(m))
        case Gaussian =>
          tv.toDouble(m)
      }
      Fuzziness.applyRules(AbsoluteMagnitude(sigma1), AbsoluteMagnitude(sigma2), Fuzziness.precisionFloorAt(value)) {
        AbsoluteFuzz(tv.fromDouble(Gaussian.convolutionSum(sigma1, sigma2)), Gaussian)
      } match {
        // NOTE where one term was dropped, the other is returned as it was, shape and all (#680, #971).
        case Left(m) if m.toDouble == sigma1 =>
          this
        case Left(m) if m.toDouble == sigma2 =>
          convolute
        case Left(m) =>
          AbsoluteFuzz(tv.fromDouble(m.toDouble), Gaussian)
        case Right(r) =>
          r
      }
    case _ =>
      throw FuzzyNumberException(s"* operation on incompatible styles: $this, $convolute")
  }

  /**
    * This method normalizes the shape of the current Fuzziness[T].
    * If the shape is Gaussian, it returns the current instance.
    * If the shape is Box, it converts the shape to a Gaussian with the same magnitude.
    *
    * @return a Fuzziness[T] object with a normalized Gaussian shape.
    */
  lazy val normalizeShape: Fuzziness[T] = shape match {
    case Gaussian =>
      this
    case Box =>
      AbsoluteFuzz(Box.toGaussianAbsolute(magnitude), Gaussian)
    case t: Trapezoid =>
      // NOTE this now reads the magnitude, as the Box case above it always did. It used to take
      // the shape's own sigma and ignore the magnitude entirely, which was correct only while the
      // shape's parameters were guaranteed to be in the magnitude's space -- and #712 is that they
      // were not, after any conversion between relative and absolute.
      AbsoluteFuzz(t.toGaussianAbsolute[T](tv.toDouble(magnitude)), Gaussian)
  }

  /**
    * Method to do accurate rounding of Double.
    *
    * @param x the double value to be rounded.
    * @param n the number of places to be rounded to.
    * @return the rounded value of x.
    */
  def round(x: Double, n: Int): Double =
    BigDecimal(BigDecimal(math.round(toDecimalPower(x, n)).toInt).bigDecimal.movePointLeft(n)).toDouble

  /**
    * Method to render this Fuzziness according to the nominal value t.
    * NOTE that we are actually embedding the fuzziness into the nominal value and returning that.
    * The digits and the rounding are decided by `AbsoluteFuzz.embed`: a Box shows one digit of its half-width
    * in `[]`, rounded up; any other shape shows its standard uncertainty in `()`, in the fewest digits that state
    * it exactly, else two (`Fuzziness.statedUncertainty`, #1082). The nominal value
    * is rounded to match. This used to truncate the value and to choose the number of fuzz digits by a mask (#203).
    *
    * @param t               a T value.
    * @param forceScientific if true, always use scientific notation regardless of value magnitude.
    * @return a tuple of a Boolean (indicating if the value is embedded in the result) and a String which is the textual rendering of t with this Fuzziness applied.
    */
  def getQualifiedString(t: T, forceScientific: Boolean = false): (Boolean, String) = {
    val tDouble = tv.toDouble(t)

    // Use scientific notation for values outside [0.001, 10000), OR when the
    // magnitude of the fuzz is >= 1 (uncertainty at or above the units position),
    // OR when forceScientific is explicitly requested (e.g. for asAbsolute).
    //    val magnitudeDouble = tv.toDouble(magnitude)
    val effectiveMagnitudeDouble = shape.effectiveMagnitude(tv.toDouble(magnitude))
    val magnitudeExp = if (effectiveMagnitudeDouble > 0) math.floor(math.log10(effectiveMagnitudeDouble)).toInt else 0
    val useScientific = forceScientific || Notation.useScientific(tDouble) || magnitudeExp >= 0
    val scientificFormat = f"$tDouble%.20E"
    val eString = scientificFormat match {
      case AbsoluteFuzz.numberR(e) => e
      case _ => noExponent
    }

    val exponent = Integer.parseInt(eString)

    // Only scale when using scientific notation (and never by E+00); otherwise work in natural decimal
    val effectiveExponent = if (useScientific && eString != noExponent) exponent else 0

    // NOTE the stated magnitude is the effective one except for a Trapezoid, which is never stated (#1088).
    val exact = statedDecimal.filter(_ => !shape.isInstanceOf[Trapezoid])
    true -> AbsoluteFuzz.embed(tDouble, effectiveMagnitudeDouble, effectiveExponent, shape, exact)
  }

  lazy val asPercentage: String = "absolute fuzz cannot be shown as percentage"

  /**
    * Determine the range +- t such that the probability of a random point being within that range is `p`,
    * and where magnitude signifies the extent of the PDF.
    * In other words get the wiggle room.
    * NOTE that the greater the value of p, the smaller the result
    */
  def wiggle(confidence: Double = oneSigma): T =
    tv.fromDouble(shape.wiggle(tv.toDouble(magnitude), confidence))

  /**
    * The tail of the error beyond |x|, as the trait describes.
    *
    * NOTE this used to assert a Gaussian shape and pass the original magnitude, which for a Box is
    * not the size of its Gaussian equivalent. It now reads both from `normalizeShape`.
    *
    * @param x the nominal value of the number.
    * @return the threshold confidence in [0, 1].
    */
  def thresholdConfidence(x: Double): Double = normalizeShape match {
    case AbsoluteFuzz(m, s) =>
      s.thresholdConfidence(math.abs(x), tv.toDouble(m))
    case RelativeFuzz(_, _) =>
      throw FuzzyNumberException(s"AbsoluteFuzz.thresholdConfidence: normalizeShape changed the style of $this")
  }

  /**
    * False.
    */
  val style: Boolean = false

  private val noExponent = "+00"
}

/**
  * The `AbsoluteFuzz` companion object provides utility methods and values related to absolute fuzziness.
  *
  * This object includes a private regular expression pattern, `numberR`, which is used for
  * identifying and matching numbers in scientific notation (e.g., "-1.23E+3").
  *
  * The `AbsoluteFuzz` object serves as a utility companion to the `AbsoluteFuzz` class,
  * enabling various operations involving fuzziness and numerical representation, typically
  * in the context of scientific computation and numerical analysis.
  */
object AbsoluteFuzz {
  /**
    * The extractor matches the magnitude and shape, as it did before `stated` was added (#1088).
    */
  def unapply[T](f: AbsoluteFuzz[T]): (T, Shape) = (f.magnitude, f.shape)

  /**
    * A private regular expression pattern used to match numbers in scientific notation.
    *
    * The pattern captures floating-point numbers in the form of "-1.23E+3" or "4.56E-2",
    * including optional signs for the exponent. This is primarily used for operations
    * involving parsing or validating numerical inputs in scientific notation.
    */
  private val numberR = """-?\d+\.\d+E([\-+]?\d+)""".r

  /**
    * Render a nominal value with its fuzz embedded in brackets, after the GUM (JCGM 100:2008, §7.2.2 and §7.2.6)
    * for a standard uncertainty, and after the same notation for a bound (#203).
    *
    * A `Box` fuzz is a bound: its half-width is shown in `[]` as up to two digits, rounded up, since a bound must
    * never shrink; a trailing zero is dropped, so 0.5 is `[5]` and 0.299 is `[3]`, while 0.35 stays `[35]` and a value
    * written as "9.80665[35]" renders as it was written. Every other shape shows its standard uncertainty (its `effectiveMagnitude`) in `()`,
    * in the fewest digits that state it exactly, else two, rounded to nearest, as in the GUM's own example
    * `100,021 47(35) g` (`Fuzziness.statedUncertainty`, #1082): so 9.810(5) renders as it was written, where it
    * rendered 9.8100(50) from #203 until then. The nominal value is then rounded (never truncated), half up, to
    * the place of the fuzz's last digit.
    *
    * NOTE a stated fuzz is used exactly (#1088). Otherwise the fuzz is first rounded to 12 significant digits,
    * so that floating-point noise (0.01 is really 0.01000000000000000020816...) cannot push a ceiling up a whole digit.
    *
    * @param x        the nominal value.
    * @param m        the magnitude of the fuzz: a half-width for a Box, otherwise a standard uncertainty.
    * @param exponent the power of ten by which both are scaled down (zero unless scientific notation is in use).
    * @param shape    the shape of the fuzz.
    * @param exact    the magnitude as an exact decimal, where it was stated as one (#1088).
    * @return the rendering, such as "3.1416(12)", "2.718[82]" or "6.77[14]E+01".
    */
  private[inner] def embed(x: Double, m: Double, exponent: Int, shape: Shape, exact: Option[java.math.BigDecimal] = None): String = {
    import java.math.{MathContext, RoundingMode, BigDecimal as JBigDecimal}
    val bound = shape == Box
    val (open, close) = if bound then ('[', ']') else ('(', ')')
    val clean = exact.getOrElse(new JBigDecimal(m).round(new MathContext(12, RoundingMode.HALF_EVEN))).movePointLeft(exponent)
    // NOTE a bound is rounded up, so that it never shrinks, to `Notation.statedDigits`; a standard uncertainty
    // is stated to the digits of `Fuzziness.statedUncertainty`, as Real.renderToStatedPrecision is (#1082).
    val fuzz =
      if bound then
        val digits = Notation.statedDigits
        // NOTE setScale, not round: round never adds digits, so 0.5 would stay one digit where two are wanted.
        val rounded = clean.setScale(digits - clean.precision + clean.scale, RoundingMode.CEILING)
        // A carry (0.0996 → 0.100) gives one digit too many; drop it, which is exact because it is a zero.
        val carried = if rounded.signum != 0 && rounded.precision > digits then rounded.setScale(rounded.scale - 1) else rounded
        // A bound states no more than it must: [30] says no more than [3].
        if carried.signum != 0 && carried.unscaledValue.mod(java.math.BigInteger.TEN).signum == 0 then carried.setScale(carried.scale - 1) else carried
      else Fuzziness.statedUncertainty(clean)
    // NOTE until #970 the exponent was the value's alone, so a fuzz much larger than the value overflowed its digits:
    // 3.0E-13 with an uncertainty of 6.5E-11 rendered as "3(650)E-13". A negative scale means the fuzz's last
    // stated digit is left of the units place, so raise the exponent until it is there: "0(65)E-12".
    if fuzz.signum != 0 && fuzz.scale < 0 then
      embed(x, m, exponent - fuzz.scale, shape, exact)
    else {
      // NOTE the value is the shortest decimal that reads back as x (Double.toString), not its binary expansion:
      // 3.141592653589793 is what was meant, and its binary tail (...7931159...) is not a digit anyone stated.
      val decimal = new JBigDecimal(x.toString).movePointLeft(exponent)
      val places = math.max(fuzz.scale, 0)
      val value = if fuzz.signum == 0 then decimal else decimal.setScale(places, RoundingMode.HALF_UP)
      if exponent != 0 && value.abs.compareTo(JBigDecimal.TEN) >= 0 then
        embed(x, m, exponent + 1, shape, exact) // the rounding carried the mantissa into a new decade, as 9.996 does to 10.00
      else {
        val suffix = Notation.exponentSuffix(exponent)
        s"${value.toPlainString}$open${fuzz.movePointRight(places).toBigInteger}$close$suffix"
      }
    }
  }
}

/**
  * A companion object to `Fuzziness` providing methods to manage and manipulate fuzziness in calculations and numeric operations.
  * Fuzziness represents a level of uncertainty or imprecision associated with a value.
  */
object Fuzziness {

  /**
    * A standard uncertainty rounded to the digits it is stated with: the fewest, one or two, that state it
    * exactly, or else two, as the GUM asks (JCGM 100:2008 §7.2.6) (#1081, #1082). So an uncertainty given with
    * one or two digits renders as it was written, 9.810(5), 1.2345(67) and 1836.15267343(11), where a one-digit
    * one used to gain a digit, 9.8100(50); and a computed one, the pendulum's 0.4127, is stated as 67.65(41).
    *
    * NOTE the uncertainty is first rounded to 12 significant digits, as `embed` does, so that floating-point
    * noise does not make 0.005 (really 0.005000000000000000104...) need more than one digit. A stated uncertainty
    * is passed exactly (#1088), and the rounding leaves it as it is.
    * NOTE `Notation.statedDigits`, the setting `number.render.stated-digits`, is the most digits stated.
    *
    * @param m    the uncertainty, not negative.
    * @param most the most digits to state.
    * @return the uncertainty rounded, its scale the place of its last stated digit.
    */
  def statedUncertainty(m: java.math.BigDecimal, most: Int = Notation.statedDigits): java.math.BigDecimal = {
    import java.math.{MathContext, RoundingMode}
    val clean = m.round(new MathContext(12, RoundingMode.HALF_EVEN)).stripTrailingZeros
    if clean.signum == 0 then m
    else {
      val digits = math.max(1, math.min(if clean.precision <= 1 then 1 else 2, most))
      val e = clean.precision - clean.scale - 1 // the exponent of its leading digit
      val rounded = clean.setScale(digits - 1 - e, RoundingMode.HALF_EVEN)
      // A carry (0.0996 → 0.100) gives one digit too many; drop it, which is exact because it is a zero.
      if rounded.precision > digits then rounded.setScale(rounded.scale - 1) else rounded
    }
  }


  /**
    * Method to yield a transformation (i.e. a Fuzziness[T] => Fuzziness[T]) based on a scale constant k.
    *
    * @param k the scale constant.
    * @tparam T the underlying type.
    * @return a function which will transform a Fuzziness[T] into a Fuzziness[T].
    */
  def scaleTransform[T: HasValue](k: Double): Fuzziness[T] => Fuzziness[T] =
    tf => tf.transform(_ => summon[HasValue[T]].fromDouble(k))(summon[HasValue[T]].fromInt(1))

  /**
    * Method to represent an optional Fuzziness as a String.
    *
    * @param fo the fuzziness.
    * @return a String which either shows a percentage (ending in '%') or "<exact>".
    */
  def showPercentage(fo: Option[Fuzziness[Double]]): String =
    fo map (_.asPercentage) getOrElse "<exact>"

  /**
    * Scale the fuzz values by the two given coefficients.
    *
    * @param fuzz         the fuzz values (a Tuple), deltaX/X and deltaY/Y.
    * @param coefficients the coefficients (a Tuple): the coefficients of deltaX/X and deltaY/Y respectively.
    * @return the scaled fuzz values (a Tuple).
    */
  def applyCoefficients[T: HasValue](fuzz: (Option[Fuzziness[T]], Option[Fuzziness[T]]), coefficients: Option[(T, T)]): (Option[Fuzziness[T]], Option[Fuzziness[T]]) =
    coefficients match {
      case Some((a, b)) =>
        val f1o = sanitize(fuzz._1 map scaleTransform(summon[HasValue[T]].toDouble(a)))
        val f2o = sanitize(fuzz._2 map scaleTransform(summon[HasValue[T]].toDouble(b)))
        (f1o, f2o)
      case _ => fuzz
    }

  /**
    * Combine the fuzz values using a convolution.
    * The order of fuzz1 and fuzz2 is not significant.
    * Note that we normalize the style of each fuzz according to the value of `relative`.
    * When both shapes are Box, we convolve them directly to produce a Trapezoid (or Box if one is negligible).
    * When either shape is Trapezoid, we pass directly to `*` which handles all Trapezoid combinations.
    * For all other shape combinations, we normalise to Gaussian before convolving.
    *
    * @param t1          the magnitude of the first operand.
    * @param t2          the magnitude of the second operand.
    * @param relative    true if we are multiplying, false if we are adding.
    * @param independent true if the fuzz distributions are independent.
    * @param fuzz        a Tuple of the two optional Fuzziness values.
    * @tparam T the underlying type of the Fuzziness.
    * @return an Option of Fuzziness[T].
    */
  def combine[T: HasValue](t1: T, t2: T, relative: Boolean, independent: Boolean)(fuzz: (Option[Fuzziness[T]], Option[Fuzziness[T]])): Option[Fuzziness[T]] = {
    val hv = summon[HasValue[T]]
    val f1o = doNormalize(fuzz._1, t1, relative)
    val f2o = doNormalize(fuzz._2, t2, relative)
    composeFuzz(independent, f1o, f2o, scaleOf(hv.toDouble(t1), hv.toDouble(t2)))
  }

  /**
    * The magnitude that Rule 1's floor is scaled by when combining fuzz for two operands: the
    * LARGER of the two, in absolute value (#750).
    *
    * The larger is right because the floor asks what the RESULT can state, and the result of an
    * addition sits on the scale of the larger operand. A fuzz below the larger operand's own ULP
    * cannot appear in the sum whichever operand it came from, so it is noise for this purpose even
    * if it is a coarse proportion of its own small value.
    *
    * NOTE this only ever decides cases where the two FUZZ magnitudes are within a factor of ten
    * of each other, because Rule 2 is asked first and keeps the larger outright beyond that. So
    * the pairs reaching Rule 1 are comparable in fuzz while their values may still differ wildly
    * -- a tiny value with a coarse relative fuzz beside a huge one with a fine one -- and that is
    * exactly the case the larger value settles correctly and the smaller would not.
    *
    * @param x1 the first operand's magnitude.
    * @param x2 the second operand's magnitude.
    * @return the magnitude to scale the floor by.
    */
  private def scaleOf(x1: Double, x2: Double): Double =
    math.max(math.abs(x1), math.abs(x2))

  /**
    * Combines two potential fuzziness values for a given type `T` using a monadic approach.
    *
    * @param t    The input value of type `T` that will be used during the combination.
    * @param fuzz A tuple containing two optional fuzziness values of type `T` to be combined.
    * @tparam T The type of the input value and fuzziness values, which must have an implicit
    *           `HasValue` type class instance available.
    *
    * @return An optional fuzziness of type `T` resulting from the monadic combination of
    *         the provided fuzziness values.
    */
  def monadicCombine[T: HasValue](t: T)(fuzz: (Option[Fuzziness[T]], Option[Fuzziness[T]])): Option[Fuzziness[T]] =
    combine(t, t, true, independent = true)(fuzz)

  /**
    * Map the fuzz value with a function (typically the derivative of the function being applied to the Fuzzy quantity).
    * Note that we normalize the style of each fuzz according to the value of `relative`.
    * Note also that we normalize the shape of each fuzz to ensure Gaussian, since we cannot combine Box shapes into Box
    * (we could combine Box shapes into trapezoids but who needs that?).
    *
    * @param t        the magnitude of the input Number.
    * @param u        the magnitude of the output Number.
    * @param relative true if we are multiplying, false if we are adding.
    * @param g        the function with which to transform the given Fuzziness value
    * @param fuzz     one of the (optional) Fuzziness values.
    * @tparam T the underlying type of the incoming Fuzziness.
    * @tparam U the underlying type of the resulting Fuzziness.
    * @tparam V the underlying type of the result divided by the input.
    * @return an Option of Fuzziness[T].
    */
  def map[T, U: HasValue, V: HasValue](t: T, u: U, relative: Boolean, g: T => V, fuzz: Option[Fuzziness[T]]): Option[Fuzziness[U]] = {
    val q: Option[Fuzziness[U]] = fuzz match {
      case Some(f1) =>
        Some(f1.transform(g)(t))
      case _ =>
        None
    }
    doNormalize(q, u, relative)
  }

  /**
    * This method creates fuzz based on the practical limitations of representations and functions in double-precision arithmetic.
    * See also the method doublePrecision.
    *
    * @param relativePrecision the approximate number of bits of additional imprecision caused by evaluating a function.
    * @return the approximate precision for a floating point operation, expressed in terms of RelativeFuzz.
    */
  def createFuzz(relativePrecision: Option[Int]): Option[Fuzziness[Double]] =
    relativePrecision map (f => RelativeFuzz[Double]((AssumedRelativeUlp * (1 << f)).toDouble, Box))

  /**
    * Creates an absolute fuzziness value with the given magnitude.
    *
    * @param magnitude The magnitude of the fuzziness to be created.
    *                  This specifies the degree to which a value's precision is uncertain.
    * @return An `Option` containing the created `Fuzziness[Double]`
    *         with the specified magnitude, or `None` if the fuzziness could not be created.
    */
  /**
    * The fuzz a correctly rounded floating-point operation contributes for its own rounding,
    * expressed in unit roundoffs (#702).
    *
    * `Box` is the shape, for the reason `halfLastPlace` gives: a rounding is not a measurement.
    * The true value lies somewhere in the interval the rounding could have come from and nowhere
    * else, with no reason to prefer the middle.
    *
    * NOTE this is the dyadic counterpart of `createFuzz` and the two have different bases.
    * `createFuzz` counts doublings of `AssumedRelativeUlp` (1.6E-16, one whole relative
    * ULP); this one counts doublings of `IEEE754.UnitRoundoff` (2^-53), which is what IEEE 754 actually
    * guarantees for a correctly rounded operation. See `IEEE754.UnitRoundoff` for why they differ.
    *
    * @param roundoffs the number of bits of imprecision beyond the one unit roundoff that a
    *                  correctly rounded operation costs. `None` means the operation is exact.
    * @return the precision of the operation, expressed as a relative `Box` fuzz.
    */
  def createRoundingFuzz(roundoffs: Option[Int]): Option[Fuzziness[Double]] =
    roundoffs map (f => RelativeFuzz[Double]((IEEE754.UnitRoundoff * (1 << f)).toDouble, Box))

  def createAbsFuzz(magnitude: Double): Option[Fuzziness[Double]] =
    Some(AbsoluteFuzz(magnitude, Box))

  /**
    * The relative error this library assumes for a `Double` of unknown provenance: 1.6E-16.
    *
    * This is a CHOICE, not a fact, which is what its old name `AssumedRelativeUlp` did not
    * say (#744). It is one whole relative ULP **of pi**, derived from pi's last bit: in IEEE 754
    * binary, pi is `400921fb54442d18` = 3.141592653589793, against a true value of
    * 3.1415926535897932384626433...; moving the lowest-order bit down gives 3.1415926535897927 and
    * up gives 3.1415926535897936, so the absolute tolerance for pi is ±5E-16 and the relative one
    * ±1.6E-16.
    *
    * The relative ULP of a `Double` is not a constant: it runs from `IEEE754.UnitRoundoff`
    * (1.11E-16) at the top of a binade to `IEEE754.MachineEpsilon` (2.22E-16) at the bottom, and
    * this value sits inside that band at the point pi happens to occupy. Picking one number out of
    * a band is the policy; which number is the choice.
    *
    * It is the right basis for the MONADIC operations, which count doublings of it in
    * `createFuzz`: a transcendental function is not correctly rounded and its error bound is an
    * estimate to begin with. The DYADIC ones are correctly rounded and say exactly what they cost,
    * in `IEEE754.UnitRoundoff`, through `createRoundingFuzz` (#702).
    *
    * RELATIVE: a dimensionless ratio. See the NOTE on `minimumStatableFuzzAt` for why that
    * matters and `IEEE754` for what cannot be chosen.
    *
    * References for the format itself:
    * (1) https://en.wikipedia.org/wiki/IEEE_754
    * (2) http://cs.boisestate.edu/~alark/cs354/lectures/ieee754.pdf
    * (3) https://babbage.cs.qc.cuny.edu/IEEE-754.old/64bit.html
    */
  val AssumedRelativeUlp: RelativeTolerance = RelativeTolerance(1.6E-16)

  /**
    * The fuzz below which a `FuzzyNumber` (or a `Real`) stops stating its uncertainty and simply
    * marks the value with an asterisk, as a half-width in the units of the given value. A fuzz is
    * stated when it EXCEEDS this and marked when it does not.
    *
    * It is Rule 1's floor, `precisionFloorAt`: a fuzz no larger than double-precision noise has
    * nothing to state, so the value is marked; anything coarser is a real uncertainty and is stated.
    *
    * NOTE ABSOLUTE: the result is a magnitude in the units of the value, compared against
    * `AbsoluteFuzz.absoluteWiggleAt`, whereas `AssumedRelativeUlp` and `IEEE754.UnitRoundoff` are
    * RELATIVE, dimensionless ratios. Since #744's step 3 the types say so: this returns an
    * `AbsoluteMagnitude`, and a `RelativeTolerance` does not compare with it (#361 was the live
    * instance of the confusion). Converting between the two needs the value, which is why this is
    * a function of the value and not a constant.
    *
    * NOTE until #591 this was an absolute constant, `MinimumStatableAbsoluteFuzz` (deprecated in
    * 1.13.5, removed in 1.14.0 by #866), 1E-16 whatever the value, so a small value was judged as
    * if it were near 1: the vacuum permittivity 8.8541878128(13)E-12,
    * whose relative uncertainty of 1.5E-10 is a million times a Double's precision, was marked
    * because 1.3E-21 is below 1E-16. And at the other end, noise was stated: since #666 a fuzz is
    * floored at half an ULP, a relative 1.1E-16 to 2.2E-16, which straddles 1E-16, so whether pure
    * rounding noise was marked or stated to seventeen places (1 + π as 4.14159265358979300[68])
    * depended on where the value fell. A relative 1E-16 would have straddled the floor the same way;
    * Rule 1's 4.44E-16 clears it.
    *
    * @param value the value whose fuzz is to be rendered.
    * @return the threshold, in that value's units.
    */
  def minimumStatableFuzzAt(value: Double): AbsoluteMagnitude =
    precisionFloorAt(value)

  /**
    * This is the (approximate) fuzziness caused in general by trying to represent numbers in double precision.
    * Of course, many numbers can be represented exactly by double-precision. But not all.
    *
    * @return a Fuzziness[Double].
    */
  lazy val doublePrecision: Fuzziness[Double] = RelativeFuzz[Double](AssumedRelativeUlp.toDouble, Box)

  /**
    * The canonical fuzziness of a value known only to a given written precision: half of its last
    * place, as a `Box` distribution.
    *
    * `Box` is the right shape here because this is not a measurement uncertainty but a statement
    * about what was written. A value given as 1.125 lies somewhere in [1.1245, 1.1255] and nowhere
    * else, with no reason to prefer the middle. Contrast `lastPlaceDigits`, where the author
    * states an uncertainty explicitly and `Gaussian` is appropriate.
    *
    * The Gaussian counterpart is `lastPlaceDigits`, below.
    *
    * NOTE computed in exact `Rational` arithmetic rather than via `toDecimalPower`, whose use of
    * `math.pow` is not exact: that gives 5.0000000000000005E-22 where this gives 5.0E-22 (#258).
    *
    * @param decimalPlaces the number of places to which the value is known.
    * @param exponent      an exponent applied to the value, where it was written in scientific
    *                      notation; zero otherwise.
    * @return the Box fuzziness of half the last place.
    */
  def halfLastPlace(decimalPlaces: Int, exponent: Int = 0): Fuzziness[Double] = {
    val r = Rational(5).applyExponent(exponent - decimalPlaces - 1)
    AbsoluteFuzz(r.toDouble, Box, Some(r))
  }

  /**
    * The inverse of `halfLastPlace`: how many decimal places a half-last-place fuzz of the given
    * magnitude says the value was written to.
    *
    * `halfLastPlace` is 5 * 10^(-places-1), so this is -log10(magnitude / 5) - 1, rounded. The
    * two are tested as a round trip rather than against a table, because that is the property
    * that matters: `decimalPlaces(halfLastPlace(n)) == n`.
    *
    * NOTE this reads a magnitude only, so it describes a `Box` -- a value written to so many
    * places. A `Gaussian` fuzz is written as a standard uncertainty rather than a count of digits,
    * and `getQualifiedString` is what renders that. The shape alone decides which: rendering never
    * asks where a fuzz came from, so a `Gaussian` is not "measured" in any sense the code checks.
    *
    * NOTE the renderer does not use this to place an asterisk any more: it uses `markedPlaces`,
    * which never understates the fuzz (#874). This rounds to the nearest decade, which is right for
    * reading a written value back and is what the strict `Real` render still uses.
    *
    * @param magnitude the magnitude of an `AbsoluteFuzz`.
    * @return `Some(places)`, or `None` where the magnitude is not a positive finite number.
    */
  def decimalPlaces(magnitude: Double): Option[Int] =
    if (magnitude > 0 && magnitude.isFinite)
      Some(math.round(-math.log10(magnitude / 5) - 1).toInt)
    else
      None

  /**
    * The places to which a value with a `Box` (or `Trapezoid`) fuzz of the given half-width is
    * written before an asterisk: the most places whose half unit, `halfLastPlace`, is at least the
    * half-width (#874). The asterisk then never understates the fuzz, and overstates it by less
    * than a factor of ten. A half-width of 0.00035 gives three places, so 9.80665 is written
    * "9.807*", which reads back as ±0.0005.
    *
    * The value's own rounding is not added to the half-width, so the interval written may miss an
    * edge of the true one by up to half a unit: 9.8063 lies outside "9.807*". The strict-GUM
    * setting states the fuzz exactly where that matters (#856).
    *
    * The result may be negative: a half-width of 30 gives -2, the hundreds.
    *
    * NOTE the logarithm only proposes a place; the exact half unit decides it, so that the boundary is
    * exact: a half-width of exactly 0.0005 gives three places, as "1.234*" parses back to.
    *
    * @param halfWidth the magnitude of an absolute `Box` fuzz.
    * @return `Some(places)`, or `None` where the half-width is not a positive finite number.
    */
  def markedPlaces(halfWidth: Double): Option[Int] =
    if (halfWidth > 0 && halfWidth.isFinite) {
      val guess = math.floor(math.log10(0.5 / halfWidth)).toInt
      // NOTE the same Rational as halfLastPlace, without the Fuzziness around it.
      (guess + 1 to guess - 2 by -1).find(p => Rational(5).applyExponent(-p - 1).toDouble >= halfWidth)
    }
    else
      None

  /**
    * The canonical fuzziness of a value whose uncertainty is stated rather than implied: the given
    * digits standing in its last places, as a `Gaussian` distribution.
    *
    * This is the counterpart of `halfLastPlace`, and the two are the same computation with a
    * different digit and a different shape. `halfLastPlace` says "this is how much was written, so
    * the value lies somewhere in the last place", which is a `Box`. This one says "the author
    * measured it and reports this uncertainty", which is a `Gaussian`.
    *
    * NOTE computed in exact `Rational` arithmetic, as `halfLastPlace` is, rather than through
    * `math.pow` (#258).
    *
    * @param digits        the stated uncertainty, as written: one or two digits in the last places.
    * @param decimalPlaces the number of places to which the value is written.
    * @param exponent      an exponent applied to the value, where it was written in scientific
    *                      notation; zero otherwise.
    * @return the Gaussian fuzziness of that uncertainty.
    */
  def lastPlaceDigits(digits: Int, decimalPlaces: Int, exponent: Int = 0): Fuzziness[Double] = {
    val r = Rational(digits).applyExponent(exponent - decimalPlaces)
    AbsoluteFuzz(r.toDouble, Gaussian, Some(r))
  }

  /**
    * The fuzziness implied by a bare `Double`, i.e. by one that did not come from a String and so
    * carries no record of how many digits were actually written.
    *
    * A `Double` whose exact `Rational` has a `BigDecimal` scale of 0, 1 or 2 is treated as exact:
    * such a value is exactly representable and is taken to mean what it says. Beyond that we assume
    * the written precision and allow `halfLastPlace`. Where no exact
    * `Rational` can be formed at all, including for a non-finite value, we fall back to
    * `doublePrecision`.
    *
    * NOTE this is the single definition of that policy. `GeneralNumber.createNumberFromDouble` and
    * `RealField.apply(Double)` both call it, having previously disagreed: `RealField(4.0)` was fuzzy in one
    * and exact in the other (#618).
    *
    * NOTE a `Double` parsed from a String does NOT come through here. There the digits written are
    * known, so `NumberParser.calculateFuzz` is used instead, which derives the same quantity from
    * the string and does so in exact `Rational` arithmetic.
    *
    * @param x a Double.
    * @return `None` if the value should be treated as exact, else the fuzziness to give it.
    */
  def fuzzForDouble(x: Double): Option[Fuzziness[Double]] =
    Rational.createExact(x).toOption.flatMap(_.toBigDecimal).map(_.scale) match {
      case Some(0) | Some(1) | Some(2) =>
        None
      case Some(n) =>
        Some(halfLastPlace(n))
      case None =>
        Some(doublePrecision)
    }

  /**
    * Rule 2's threshold: where the larger of two fuzz magnitudes is more than this many times the
    * smaller, the smaller is dropped. It is justified by quadrature: a term one tenth the size adds
    * under 0.5% to a root sum of squares. Two Box fuzzes do not combine in quadrature: their
    * half-widths add, so they use `linearNegligibleRatio` instead (#971).
    *
    * It is the setting `number.fuzzy.negligible-ratio`, 10 in core's `reference.conf` (#971).
    */
  lazy val negligibleRatio: Double = com.typesafe.config.ConfigFactory.load().getDouble("number.fuzzy.negligible-ratio")

  /**
    * Rule 2's threshold where two fuzzes combine linearly, as two Box half-widths do. Dropping a term
    * changes a linear sum by the ratio itself, so the 0.5% that justifies `negligibleRatio` in
    * quadrature needs a ratio of 200 here. Below it, the smaller Box is kept and the two convolve to
    * a Trapezoid: g = 9.81* beside t² = (16.5*)² is a ratio of 12, and dropping g understated the
    * half-width by 8% (#971). Above it, a rounding error does not turn a Box into a Trapezoid.
    *
    * It is the setting `number.fuzzy.negligible-ratio-linear`, 200 in core's `reference.conf`.
    */
  lazy val linearNegligibleRatio: Double = com.typesafe.config.ConfigFactory.load().getDouble("number.fuzzy.negligible-ratio-linear")

  /**
    * Rule 1's gate: four unit roundoffs, and it is a RATIO.
    *
    * Where the smaller of two fuzz magnitudes is below this floor the pair is combined IN
    * QUADRATURE rather than by full convolution, which avoids spurious shape promotion -- that is
    * the reason the rule exists -- while still accumulating as sqrt(n) over a chain. Until #706
    * the larger was scaled by sqrt(2) instead, which is the quadrature of two EQUAL magnitudes
    * and is exponential when repeated.
    *
    * NOTE the gate read `AssumedRelativeUlp * 2` until #743, under a comment saying `≈ 4.4E-16`.
    * It is not: 1.6E-16 x 2 is **3.2E-16**, so it stood 1.39 times tighter than the comment beside
    * it claimed. The two were written in the SAME commit, whose message repeats the 4.4E-16, and
    * `AssumedRelativeUlp` has been 1.6E-16 throughout -- so the expression was wrong from birth
    * rather than left stale. 4.440892098500626E-16 is exactly `IEEE754.UnitRoundoff` x 4, two
    * whole ULPs at the top of a binade, and that is the quantity meant: an error below it cannot
    * be distinguished from the rounding of one operation.
    *
    * NOTE there is ONE floor and it is relative, which is #750 and is the whole of it. There used
    * to be two -- this one and `doublePrecisionFloor`, the same number typed as an
    * `AbsoluteMagnitude` -- and the absolute one was wrong for every value but 1, because four
    * unit roundoffs of RELATIVE error is double-precision noise whatever the value, while four
    * unit roundoffs as an ABSOLUTE half-width is noise only where the value is about 1. The
    * absolute side now converts this floor at the value it is combining fuzz for, through
    * `precisionFloorAt`, so the two sides apply one quantity in their own dimensions instead of
    * sharing a number that only looked like one quantity.
    *
    * NOTE the correction is measurable in both directions. A half-ULP fuzz -- pure representation
    * noise -- missed Rule 1 at every value from about 250 upward, so the Box was promoted on the
    * first addition, which is precisely the promotion #743 established the rule exists to prevent.
    * Below about 1E-11 the opposite: a genuine uncertainty of one part in ten million passed the
    * gate as though it were noise, and quadrature then UNDERSTATED it, giving sqrt(2)x the operand
    * fuzz where the convolution gives 2x.
    */
  val relativePrecisionFloor: RelativeTolerance =
    IEEE754.UnitRoundoff * 4 // 4.440892098500626E-16

  /**
    * Rule 1's gate as a half-width in the units of the given value, which is what carries them.
    *
    * This is the absolute side's reading of `relativePrecisionFloor`, and the conversion is the
    * point rather than a formality: `RelativeTolerance.at` cannot be written without naming a
    * value, so no caller can reach an absolute floor without saying what it is a floor FOR.
    *
    * At a value of 1 this is 4.44E-16, the number the single shared floor used to be. Away from 1
    * it is not, which is #750.
    *
    * @param value the magnitude that the combined fuzz will describe.
    * @return the floor, in that value's units.
    */
  def precisionFloorAt(value: Double): AbsoluteMagnitude =
    relativePrecisionFloor.at(value)

  /**
    * Represents a predefined constant, oneSigma, used to define a confidence interval
    * or tolerance level in mathematical or statistical computations.
    * The value of this constant is 0.317, which may be interpreted as within one standard deviation..
    */
  val oneSigma: Double = 0.317

  /**
    * The default confidence of a comparison of fuzzy values -- `isSame`, `isProbablyZero`,
    * `fuzzyCompare`, `signum` -- as opposed to the meaning of a fuzz, which is always `oneSigma`.
    * It is the setting `number.fuzzy.comparison-confidence`, `oneSigma` (0.317) in core's
    * reference.conf, read once (#927).
    */
  lazy val comparisonConfidence: Double = com.typesafe.config.ConfigFactory.load().getDouble("number.fuzzy.comparison-confidence")

  /**
    * The number of significant digits to which two fuzz magnitudes are rounded before being
    * compared for equality by `sameQuantity` (#704).
    *
    * NOTE this is a canonical rounding, NOT a tolerance, and the difference is the whole point.
    * A tolerance ("equal if within epsilon") is not transitive, so it cannot be the basis of a
    * lawful `Eq`: a ± e and b ± e may each be within epsilon of their neighbour while a and b
    * are not. Rounding is a function, so equality after it is reflexive, symmetric AND
    * transitive, whatever value is chosen here.
    *
    * NOTE the value must still be chosen, because the rounding has to absorb the only noise
    * there is: converting a fuzz between relative and absolute space divides and then
    * multiplies by the value, which is not an identity in floating point. Measured over 20000
    * pairs, the two routes agree exactly 85% of the time and otherwise differ by between
    * 1.23E-16 and 2.02E-16 relative -- one or two ULPs, as the standard model predicts. Six
    * digits puts the rounding quantum at 1E-5 relative, eleven orders above that noise, while
    * still distinguishing uncertainties far more finely than any of them is ever reported to:
    * `showPercentage` gives two significant digits and `render` fewer. Note that a FINER
    * rounding is less safe, not more, since the chance that two neighbouring values straddle a
    * rounding boundary grows as the quantum shrinks; at 17 digits, 2756 of those 20000 pairs
    * disagree.
    */
  val fuzzComparisonDigits: Int = 6

  /**
    * Determine whether two fuzz values say the same thing about a value of `x`, rather than
    * whether they are written the same way (#704).
    *
    * Both are converted to absolute space at `x` and their magnitudes rounded to
    * `fuzzComparisonDigits` significant digits, so that a relative and an absolute fuzz
    * stating one uncertainty compare equal: of a value of 887.6071178026477,
    * `RelativeFuzz(5.633122920845831E-17)` and `AbsoluteFuzz(5.0E-14)` are the same quantity.
    * Shapes must match, because a `Box` and a `Gaussian` of the same magnitude are different
    * claims about where the true value lies.
    *
    * NOTE this comparison needs the value, which is exactly why it cannot live on `Fuzziness`
    * itself: a `Fuzziness` has no value to be relative to, so at that type an absolute and a
    * relative fuzz are not comparable at all.
    *
    * NOTE at `x` of zero, every relative fuzz converts to an absolute zero, so all of them
    * compare equal there. That follows from relative space having nothing to say at zero,
    * which is the same fact #680 met when a product of zero gave `RelativeFuzz(Infinity)`.
    *
    * @param x  the value that both fuzz values qualify.
    * @param f1 one fuzz.
    * @param f2 the other.
    * @return true if they state the same uncertainty, to within the canonical rounding.
    */
  def sameQuantity(x: Double, f1: Fuzziness[Double], f2: Fuzziness[Double]): Boolean =
    (canonicalFuzz(x, f1), canonicalFuzz(x, f2)) match {
      case (Some(a), Some(b)) =>
        a == b
      case _ =>
        false
    }

  /**
    * Render a fuzz as the pair (absolute magnitude at `x`, shape), with the magnitude rounded to
    * `fuzzComparisonDigits` significant digits. This is the canonical form that `sameQuantity`
    * compares, and two fuzz values state the same uncertainty exactly when their canonical forms
    * are equal.
    *
    * NOTE it is public because anything that has to AGREE with `sameQuantity` needs it rather than
    * a reimplementation of it -- a `Cogen[RealField]`, for instance, must not distinguish two values
    * that `Eq` calls equal, or the functions it builds would not respect `Eq` and the antisymmetry
    * law would fail for a reason that has nothing to do with the code under test.
    *
    * @param x the value that the fuzz qualifies.
    * @param f the fuzz.
    * @return the canonical (magnitude, shape) pair, or None if the fuzz cannot be made absolute.
    */
  def canonicalFuzz(x: Double, f: Fuzziness[Double]): Option[(Double, Shape)] =
    f.normalize(x, relative = false) collect {
      case AbsoluteFuzz(m, shape) =>
        (roundToSignificantDigits(m, fuzzComparisonDigits), shape)
    }

  /**
    * Round `x` to `digits` significant digits, leaving zero and the non-finite values alone.
    */
  private def roundToSignificantDigits(x: Double, digits: Int): Double =
    if (x == 0.0 || x.isNaN || x.isInfinite)
      x
    else
      new java.math.BigDecimal(x).round(new java.math.MathContext(digits)).doubleValue

  /**
    * Combines two optional instances of `Fuzziness[T]` into a single optional instance, based on their shapes and
    * the independent flag. The operation varies depending on whether the shapes of the fuzziness objects are
    * `Box`, `Trapezoid`, `Gaussian`, or other combinations.
    *
    * @param independent A boolean flag indicating if the operation assumes the two inputs are independent.
    * @param f1o         An optional first `Fuzziness[T]` instance to combine.
    * @param f2o         An optional second `Fuzziness[T]` instance to combine.
    * @param value       the magnitude the combined fuzz will describe, carried through to Rule 1's
    *                    floor (#750). This method is the one that used to drop it: it has always
    *                    been handed two fuzz values and nothing else, so an absolute gate below it
    *                    had no value to scale by and stood at a constant.
    * @tparam T The type parameter for which the `Fuzziness` and `HasValue` type classes are defined.
    * @return An optional `Fuzziness[T]` resulting from the combination of `f1o` and `f2o`, with the specific operation
    *         depending on their respective shapes.
    */
  private def composeFuzz[T](independent: Boolean, f1o: Option[Fuzziness[T]], f2o: Option[Fuzziness[T]], value: Double) =
    (f1o, f2o) match {
      case (Some(f1), Some(f2)) if f1.shape == Box && f2.shape == Box =>
        // Box ⊗ Box → Trapezoid (or Box if one is negligible): handled directly by *.
        Some(f1.*(f2, independent, value))
      case (Some(f1), Some(f2)) if f1.shape.isInstanceOf[Trapezoid] || f2.shape.isInstanceOf[Trapezoid] =>
        // Any combination involving a Trapezoid: handled directly by *.
        Some(f1.*(f2, independent, value))
      case (Some(f1), Some(f2)) =>
        // All other combinations (Gaussian ⊗ Gaussian): normalise shapes to Gaussian first.
        Some(f1.normalizeShape.*(f2.normalizeShape, independent, value))
      case (Some(f1), None) =>
        Some(f1)
      case (None, Some(f2)) =>
        Some(f2)
      case _ =>
        None
    }

  /**
    * Sanitize an optional Fuzziness value by returning None if its magnitude
    * is NaN or infinite. This prevents NaN from propagating into combination
    * logic (e.g. Trapezoid constructor) when derivatives are undefined.
    *
    * @param f the optional Fuzziness to sanitize.
    * @tparam T the underlying type.
    * @return the original value, or None if the magnitude is NaN or infinite.
    */
  private def sanitize[T: HasValue](f: Option[Fuzziness[T]]): Option[Fuzziness[T]] =
    f.map {
      case AbsoluteFuzz(m, s) => AbsoluteFuzz(summon[HasValue[T]].normalize(m), s) // normalize = abs
      case RelativeFuzz(t, s) => RelativeFuzz(math.abs(t), s)
    }.filter {
      case AbsoluteFuzz(m, _) => val x = summon[HasValue[T]].toDouble(m); !x.isNaN && !x.isInfinite && x >= 0
      case RelativeFuzz(t, _) => !t.isNaN && !t.isInfinite && t >= 0
    }
  /**
    * Apply the three-tier combination rules to two fuzz magnitudes and shapes,
    * returning the effective (combinedMagnitude, combinedShape):
    *
    * The order below is the order of the tests, which is NOT the order of the numbering:
    * Rule 2 is asked first.
    *
    * Rule 2 - Negligible ratio: if larger/smaller > negligibleRatio (10, configured), return the
    * larger unchanged; where the two combine linearly, the threshold is linearNegligibleRatio (200,
    * configured) instead (#971).
    * Rule 1 - Double-precision floor: if the smaller magnitude < the supplied `floor`,
    * combine the two IN QUADRATURE, keeping the shape.
    * Rule 3 - Full convolution: delegate to the caller via the supplied function.
    *
    * NOTE all three arguments share ONE type `A`, and that is the point of the signature (#744).
    * Until then they were bare `Double`s and the floor was `doublePrecisionFloor`, an absolute
    * half-width, read from inside this method -- so the two `RelativeFuzz` call sites were
    * measuring a dimensionless RATIO against a gate stated in the UNITS OF A VALUE, and nothing
    * could notice. Each caller now brings its own floor in its own dimension: `RelativeFuzz`
    * passes `relativePrecisionFloor`, `AbsoluteFuzz` passes `precisionFloorAt(value)`.
    *
    * NOTE this method still does not scale the floor itself, and still cannot, because it never
    * sees the operands' values. #750 does the scaling in the callers instead: `AbsoluteFuzz.*` is
    * told the value it is working at and converts the ONE relative floor there. So there is no
    * longer a second constant to drift from the first -- `doublePrecisionFloor` is gone -- and the
    * floor this method is handed is correct at every magnitude rather than only near 1.
    *
    * NOTE Rule 1 used to read `large * sqrt(2)`, which is the quadrature of two EQUAL magnitudes
    * applied to every pair whatever their ratio, and that was #706. Repeated, it multiplied a
    * chain's fuzz by sqrt(2) PER STEP -- exponential, (sqrt 2)^n, measured at x2^5 per ten steps --
    * where the correct growth is sqrt(n). Rule 2 then capped the run-away, which is why the
    * accumulation appeared to freeze: the freeze was the symptom and this line was the cause.
    * In quadrature the same chain measures sqrt(n + 1) x the per-step term exactly, at every
    * mark from n = 1 to n = 100, and the shape is still preserved -- which is the reason the rule
    * exists, since a full convolution would promote Box to Trapezoid to Gaussian on the first two
    * operations and #680 makes the shape part of the rendering contract.
    *
    * NOTE Rule 2 is kept, and is right. Its justification is quadrature -- a term one tenth the
    * size adds under 0.5% -- and negligibility is indeed not closed under repetition, but with
    * Rule 1 no longer inflating, the measured cost of Rule 2 over a hundred chained operations is
    * one term in 101, about 0.5%. An operand's fuzz may legitimately be swamped by a larger one,
    * which is #197's case and what these rules were written for.
    *
    * @param m1       magnitude of the first fuzz.
    * @param m2       magnitude of the second fuzz.
    * @param floor    the Rule 1 gate, in the SAME dimension as `m1` and `m2`.
    * @param convolve a by-name function to perform the full convolution when Rules 1 and 2 don't apply.
    * @param d        evidence that `A` is a dimensioned quantity, used to compute in `Double` and
    *                 return in `A`: quadrature and ratios are arithmetic on plain numbers, and the
    *                 dimension is a property of the ENDS of that computation, not its middle.
    * @tparam A the dimension the three magnitudes are stated in.
    * @tparam T the underlying fuzz type.
    * @return the result of applying the appropriate rule.
    */
  private[inner] def applyRules[A, T](m1: A, m2: A, floor: A)(convolve: => T)(using d: Dimensioned[A]): Either[A, T] =
    applyRules(m1, m2, floor, linear = false)(convolve)

  /**
    * As `applyRules` above, but where `linear` says how the two fuzzes combine. Where they combine
    * linearly, as two Box half-widths do, Rule 2's threshold is `linearNegligibleRatio` rather than
    * `negligibleRatio`: dropping a term one tenth the size would understate a linear sum by 10%,
    * where Rule 2's justification promises under 0.5% (#971). Rules 1 and 3 are the same either way.
    *
    * @param linear true if the two magnitudes add, false if they combine in quadrature.
    */
  private[inner] def applyRules[A, T](m1: A, m2: A, floor: A, linear: Boolean)(convolve: => T)(using d: Dimensioned[A]): Either[A, T] = {
    val (x1, x2, f) = (d.toDouble(m1), d.toDouble(m2), d.toDouble(floor))
    if (x1.isNaN || x2.isNaN || x1 == 0.0 || x2 == 0.0)
      Left(d.fromDouble(math.max(x1, x2))) // Guard: NaN or zero — keep the valid one
    else {
      val (small, large) = (math.min(x1, x2), math.max(x1, x2))
      if (large / small > (if (linear) linearNegligibleRatio else negligibleRatio))
        Left(d.fromDouble(large)) // Rule 2: negligible — keep larger
      else if (small < f)
        Left(d.fromDouble(rootSumSquares(small, large))) // Rule 1: floor — combine in quadrature, keeping the shape
      else
        Right(convolve) // Rule 3: full convolution
    }
  }

  /**
    * Normalize the magnitude qualifier of the given fuzz according to relative.
    * If `relative` is true then the returned value will be a RelativeFuzz.
    * If `relative` is false then the returned value will be an AbsoluteFuzz.
    *
    * @param fuzz     the optional Fuzziness to work on.
    * @param t        the value of T that the fuzz IS or result SHOULD BE relative to.
    * @param relative if true then return optional relative fuzz, else absolute fuzz.
    * @tparam T the underlying type of the Fuzziness.
    * @return the optional Fuzziness value which is equivalent (or identical) to fuzz, according to the value of relative.
    */
  private def doNormalize[T](fuzz: Option[Fuzziness[T]], t: T, relative: Boolean): Option[Fuzziness[T]] =
    fuzz.flatMap(f => doNormalize(t, relative, f))

  /**
    * Combines two strings by replacing characters from the first string with
    * corresponding characters from the second string whenever they are non-zero ('0').
    *
    * NOTE used by `AbsoluteFuzz.toString`
    *
    * @param v the first string to process, with characters to be potentially replaced.
    * @param t the second string providing replacement characters.
    * @return a new string where characters from the first string are replaced
    *         by non-zero characters from the second string at the same positions.
    */
  def zipStrings(v: String, t: String): String = {
    val cCs = ((LazyList.from(v.toCharArray.toList) :++ LazyList.continually('0')) zip t.toCharArray.toList).toList
    val r: List[Char] = cCs map {
      case (a, b) => if (b == '0') a else b
    }
    new String(r.toArray)
  }

  /**
    * Apply a decimal exponent of n to x and return the new value.
    * CONSIDER using BigDecimal for more precision (see AbsoluteFuzz.round) (#258)
    *
    * @param x a Double.
    * @param n the size of the exponent.
    * @return the result.
    */
  def toDecimalPower(x: Double, n: Int): Double = x * math.pow(10, n)

  /**
    * Normalizes the given fuzziness based on its type and whether the result should be relative or absolute.
    * If the provided fuzziness is of type `AbsoluteFuzz`, it converts it to a relative type if `relative` is true.
    * If the fuzziness is of type `RelativeFuzz`, it converts it to an absolute type if `relative` is false.
    *
    * @param t        the value of T that the fuzziness is or should be relative to.
    * @param relative if true, the returned fuzziness should be of type `RelativeFuzz`; otherwise, it should be of type `AbsoluteFuzz`.
    * @param f        the fuzziness to normalize, which can be either `AbsoluteFuzz` or `RelativeFuzz`.
    * @tparam T the underlying type of the fuzziness.
    * @return an optional normalized fuzziness based on the given parameters.
    */
  private def doNormalize[T](t: T, relative: Boolean, f: Fuzziness[T]) =
    f match {
      case a@AbsoluteFuzz(_, _) =>
        if (relative) a.relative(t) else Some(f)
      case r@RelativeFuzz(_, _) =>
        if (relative) Some(f) else r.absolute(t)
    }

  /**
    * Calculate the fuzziness for the result of a MonadicOperation.
    *
    * We work in relative space wherever the input is not zero. There are three terms:
    * the functionFuzz is the input fuzz propagated through the first derivative of the operation;
    * the curvatureFuzz is its second-order term (#896); and the opFuzz is the machine's
    * implementation error for computing the function. The first two are uncorrelated (for a
    * symmetric input X, the covariance of X and X² is E[X³] = 0) and the third is independent of
    * both, so they are combined via RSS convolution. A relative fuzz is returned, leaving any
    * conversion to absolute to the caller.
    *
    * NOTE the curvature term is ½ |f''(t)| σ² stated relative to f(t), as ½ |relativeCurvature(t)| r²
    * for a relative input fuzz r. That is the half-width of the Box that holds every value of
    * f(t ± a), around f(t), for a Box of half-width a; and for a Gaussian it is multiplied by √2, since
    * the standard deviation of ½ f'' X² is |f''| σ² / √2. It matters only where f' vanishes, where
    * the first-order term is zero and the result claimed only the operation's own rounding: sin(π/2 ± 0.01)
    * claimed 7.4E-16 where its spread is 7.1E-5. The true distribution there is one-sided (a scaled χ²),
    * which no symmetric shape represents, but stating its width is far better than stating none.
    *
    * NOTE the first two terms are combined here, not by `combine`, which is written for a product and adds
    * the cross term of (1 + a)(1 + b). For a Gaussian they are added in quadrature, being uncorrelated; for
    * a Box (or Trapezoid) they are added, since |f'| a + ½ |f''| a² is the bound on |f(t ± a) - f(t)|.
    *
    * NOTE at t = 0 a relative fuzz is infinite and says nothing (#902): t f'(t) / f(t) has the limit 1
    * for every f with a simple zero at 0, whatever its slope. So the absolute fuzz σ is propagated
    * through the operation's own Double function instead: ½ |f(σ) - f(-σ)| to first order and
    * ½ |f(σ) + f(-σ) - 2 f(0)| for the curvature, which is f'' σ². The result is then absolute.
    *
    * @param op   the monadic operation.
    * @param t    the magnitude of the input to the monadic operation.
    * @param x    the magnitude of the result of the monadic operation, used only where t is zero.
    * @param fuzz the (optional) fuzziness of input to the monadic operation.
    * @return the optional fuzziness for the result of the monadic operation.
    */
  def monadicFuzziness(op: MonadicOperation, t: Double, x: Double, fuzz: Option[Fuzziness[Double]]): Option[Fuzziness[Double]] = {
    // NOTE the factor that turns ½ |f''| σ² into the half-width or standard deviation of the shape.
    def curvatureFactor(shape: Shape): Double = shape match {
      case Gaussian => math.sqrt(2)
      case _ => 1.0
    }

    // NOTE the first-order and curvature terms of one input, in one shape: see the scaladoc.
    def addTerms(first: Double, curvature: Double, shape: Shape): Double = shape match {
      case Gaussian => math.hypot(first, curvature)
      case _ => math.abs(first) + math.abs(curvature)
    }

    val opFuzz = sanitize(createFuzz(op.fuzz))
    if (t == 0) {
      val f: Double => Option[Double] = z => op.functions._3(z).toOption.filter(y => !y.isNaN && !y.isInfinite)
      val zeroFuzz: Option[Fuzziness[Double]] =
        for {
          case AbsoluteFuzz(sigma, shape) <- fuzz flatMap (_.normalize(t, relative = false))
          fPlus <- f(sigma)
          fMinus <- f(-sigma)
          f0 <- f(0)
          z <- sanitize(Some(AbsoluteFuzz[Double](addTerms((fPlus - fMinus) / 2, curvatureFactor(shape) * (fPlus + fMinus - 2 * f0) / 2, shape), shape)))
        } yield z
      combine(x, x, relative = false, independent = true)(zeroFuzz, opFuzz)
    }
    else {
      val functionFuzz: Option[Fuzziness[Double]] = sanitize(fuzz flatMap (_.normalize(t, relative = true)) collect {
        case RelativeFuzz(r, shape) =>
          RelativeFuzz[Double](addTerms(r * op.relativeFuzz(t), curvatureFactor(shape) * op.relativeCurvature(t) * r * r / 2, shape), shape)
      })
      monadicCombine(t)(functionFuzz, opFuzz)
    }
  }

  /**
    * Calculate the fuzziness for the result of a `DyadicOperation`.
    *
    * This is the dyadic counterpart of `monadicFuzziness`, and it has the same two sources: the
    * operands' own fuzz, propagated through the partial derivatives (the `coefficients`) and
    * convolved by `combine`; and `opFuzz`, the error the machine makes in computing the operation
    * itself. The two are independent, so they combine by RSS convolution (#702).
    *
    * Until #702 the second term was simply absent, so a product or a sum was as precise as its
    * operands said it was and no less -- which is not true of any arithmetic done in double
    * precision. `FuzzyNumber.apply` floors a result's fuzz at half an ULP of that result (#666),
    * but a floor bounds the last value where only a per-operation term accumulates over a chain.
    *
    * NOTE the term is stated relative to the result and is then normalized into whichever style
    * the operation works in (#680: relative for a product, absolute for a sum), which is why the
    * result is needed here and is not needed by `monadicFuzziness`.
    *
    * NOTE the term is owed only where a rounding actually happened. `composeDyadic` works in the
    * representation the operands share, so an `Int` or `Rational` result of two exact operands is
    * exact and stays exact. Where either operand is fuzzy, `FuzzyNumber.apply` widens the result
    * to a `Double`, and that conversion is itself the rounding.
    *
    * @param op           the dyadic operation.
    * @param t1           the magnitude of the first operand.
    * @param t2           the magnitude of the second operand.
    * @param result       the `Value` of the result of the dyadic operation.
    * @param relative     true if the operation is performed, and stated, in relative space.
    * @param independent  true if the fuzziness of the operands are independent.
    * @param coefficients an optional Tuple representing the coefficients to scale the operand fuzz
    *                     values by.
    * @param fuzz         a Tuple of the two operands' (optional) Fuzziness values.
    * @return the optional fuzziness for the result of the dyadic operation.
    */
  def dyadicFuzziness(op: DyadicOperation, t1: Double, t2: Double, result: Value, relative: Boolean, independent: Boolean, coefficients: Option[(Double, Double)])(fuzz: (Option[Fuzziness[Double]], Option[Fuzziness[Double]])): Option[Fuzziness[Double]] = {
    val operandFuzz: Option[Fuzziness[Double]] = combine(t1, t2, relative, independent)(applyCoefficients(fuzz, coefficients))
    val opFuzz: Option[Fuzziness[Double]] =
      for {
        x <- Value.maybeDouble(result)
        if Value.isDouble(result) || operandFuzz.isDefined
        f <- sanitize(createRoundingFuzz(op.fuzz))
        g <- doNormalize(x, relative, f)
      } yield g
    // NOTE the scale here is the RESULT's own magnitude where there is one, not the operands':
    // both fuzz values being combined describe the result, `opFuzz` having been normalized at it
    // just above. Where the result has no `Double` -- an exact Int or Rational -- fall back to the
    // operands, which is the same quantity to within the operation (#750).
    val scale = Value.maybeDouble(result).map(math.abs).getOrElse(scaleOf(t1, t2))
    convolveIfSignificant(operandFuzz, opFuzz, scale)
  }

  /**
    * Convolve two fuzz values of the same style, unless the second is negligible beside the first,
    * in which case the first is returned exactly as it stands.
    *
    * The negligible test is `applyRules`' own Rule 2, applied here rather than inside the
    * convolution because `*` normalises the shape to `Gaussian` on the way, even in the cases
    * where it then discards the smaller term: convolving `Trapezoid(0.25, 0.5)` with a
    * machine-precision `Box` returns `RelativeFuzz(0.32, Gaussian)` in place of
    * `RelativeFuzz(0.75, Trapezoid(0.25, 0.5))`. That is the same uncertainty re-expressed, but
    * #680 established that the shape is part of the rendering contract, so a term that changes
    * nothing must change nothing.
    *
    * NOTE this makes the same negligibility judgement that `applyRules` Rule 2 makes, and
    * inherits its limitation: see #706 for why that judgement is wrong once it is repeated. Like
    * Rule 2, it uses `linearNegligibleRatio` for two Box fuzzes, whose half-widths add (#971).
    *
    * @param f1o   the first fuzz, typically the operands' contribution.
    * @param f2o   the second fuzz, typically the operation's own.
    * @param value the result's magnitude, carried through to Rule 1's floor (#750).
    * @return the convolution, or `f1o` where `f2o` cannot affect it.
    */
  private def convolveIfSignificant(f1o: Option[Fuzziness[Double]], f2o: Option[Fuzziness[Double]], value: Double): Option[Fuzziness[Double]] =
    (f1o, f2o) match {
      case (Some(f1), Some(f2)) if magnitudeOf(f2) * (if (f1.shape == Box && f2.shape == Box) linearNegligibleRatio else negligibleRatio) < magnitudeOf(f1) =>
        f1o
      case _ =>
        composeFuzz(independent = true, f1o, f2o, value)
    }

  /**
    * The magnitude of a `Fuzziness[Double]`, whichever style it is written in.
    * Comparing two is meaningful only where both are in the same style.
    *
    * @param f the fuzz.
    * @return its magnitude (an absolute quantity) or tolerance (a ratio).
    */
  private def magnitudeOf(f: Fuzziness[Double]): Double = f match {
    case AbsoluteFuzz(m, _) =>
      math.abs(m)
    case RelativeFuzz(t, _) =>
      math.abs(t)
  }
}

/**
  * Describes a probability density function for a continuous distribution.
  * NOTE: this isn't suitable for discrete distributions, obviously.
  *
  * The terms, which apply to every shape (#870):
  *
  *  - '''The fuzz''' describes the error, the difference between a number's true and nominal values: a
  *    symmetric distribution centred on zero, with a shape and a size `l` -- the standard deviation
  *    for `Gaussian`, the half-width for `Box`, and the support a + b for a `Trapezoid`.
  *  - '''Coverage''', P(x) = `probability(l, x)`: the probability that the error lies within ±x.
  *  - '''Tail''', T(x) = 1 - P(x): the probability that it lies beyond ±x.
  *  - '''Confidence''', c (`confidence` in core, `p` in algebra's `FuzzyEq`): a tail chosen as a
  *    threshold. Two values whose difference d has T(|d|) >= c are indistinguishable at c, so a
  *    larger c is stricter. `oneSigma` = 0.317 is a Gaussian's tail at one standard deviation. In
  *    statistical terms c is the significance level, not the "confidence level" 1 - c.
  *  - '''Wiggle''', W(c) = `wiggle(l, c)`: the half-width beyond which a fraction c of the error lies,
  *    so T(W(c)) = c and P(W(c)) = 1 - c. W(0) is infinite and W(1) is 0.
  *  - '''Threshold confidence''', `thresholdConfidence(x, l)` = T(x): the largest c at which x is still
  *    within the wiggle, so W(T(x)) = x inside the support. In statistics, a p-value.
  *
  * `ShapeSpec` checks P(W(c)) = 1 - c and T(W(c)) = c for every shape.
  *
  * CONSIDER: implement additional shapes, for example O(f(x)). This would be used for the Basel problem, for example. (#325)
  */
trait Shape {

  /**
    * Determine the half-width δ such that the cumulative probability P(-δ, δ) = 1 - confidence.
    * In other words, get the wiggle room: the range within which a random point will fall
    * with probability (1 - confidence).
    * NOTE that the greater the value of confidence, the smaller the resulting wiggle room.
    *
    * @param l          the scale of the PDF (e.g. standard deviation for Gaussian, half-width for Box).
    * @param confidence the tail probability: the probability of a random point falling
    *                   *outside* the range [-δ, δ]. Typical value: oneSigma.
    * @return δ, the half-width of the symmetric interval around the mean.
    */
  def wiggle(l: Double, confidence: Double = oneSigma): Double

  /**
    * The coverage: the probability that the error lies within `-x` to `+x`, where `l` is the size of this shape.
    *
    * @param l the size of the shape (e.g., standard deviation for a Gaussian distribution).
    * @param x the half-width of the region of interest.
    * @return the probability, from 0 at x = 0 rising to 1.
    */
  def probability(l: Double, x: Double): Double

  /**
    * The tail beyond `x`, 1 - probability(l, x): the largest confidence whose wiggle still reaches x.
    * It is defined here, once, from the coverage: each shape defines only `probability` and its
    * inverse `wiggle` (#870).
    *
    * @param x the half-width of the region of interest.
    * @param l the size of the shape.
    * @return the threshold confidence, in [0, 1].
    */
  def thresholdConfidence(x: Double, l: Double): Double =
    1 - probability(l, x)

  /**
    * Computes the effective magnitude for the given scale parameter of the distribution.
    *
    * @param l the scale of the probability density function (e.g., standard deviation for Gaussian, half-width for Box).
    * @return the effective magnitude as a derived measure based on the provided scale.
    */
  def effectiveMagnitude(l: Double): Double
}

/**
  * Uniform probability density over a specific range, otherwise zero.
  */
case object Box extends Shape {
  /**
    * See, for example, https://www.unf.edu/~cwinton/html/cop4300/s09/class.notes/Distributions1.pdf
    */
  private val uniformToGaussian =
    1.0 / math.sqrt(3)

  /**
    * This method is to simulate a uniform distribution
    * with a normal distribution.
    *
    * @param x half the length of the basis of the uniform distribution.
    * @return x/2 which will be used as the standard deviation.
    */
  def toGaussianRelative(x: Double): Double =
    x * uniformToGaussian

  /**
    * This method is to simulate a uniform distribution
    * with a normal distribution.
    *
    * @param t the magnitude of the Box distribution.
    * @return t/2 which will be used as the standard deviation.
    */
  def toGaussianAbsolute[T: HasValue](t: T): T =
    summon[HasValue[T]].scale(t, uniformToGaussian)

  /**
    * The half-width beyond which a fraction `confidence` of a uniform error on [-l, l] lies:
    * l (1 - confidence). See `Shape` for the terms.
    *
    * NOTE this used to be l / 2 for every confidence (#870), which agreed with `probability` only
    * at a confidence of 0.5.
    *
    * @param l          the half-width of the box.
    * @param confidence the tail. Typical value: oneSigma.
    * @return the wiggle: infinite at 0, as for every shape, and 0 at 1.
    */
  def wiggle(l: Double, confidence: Double = oneSigma): Double = confidence match {
    case 0.0 =>
      Double.PositiveInfinity
    case 1.0 =>
      0
    case _ =>
      l * (1 - confidence)
  }

  /**
    * Computes the probability that random points will be found with the range `-x` to `+x` where `l` half the width of the box.
    *
    * @param l the size or scale of the probability density function (e.g., standard deviation for a Gaussian distribution).
    * @param x the specific point that bounds the region we're interested in (this number is always positive)
    * @return the calculated probability density at the given point.
    */
  def probability(l: Double, x: Double): Double = x match {
    case y if y <= 0.0 => 0.0
    case y if y >= l => 1.0
    case _ => x / l
  }

  /**
    * Calculates the effective magnitude of a given size or scale.
    * This method is used to evaluate the effective magnitude associated
    * with specific properties of a distribution.
    *
    * @param l the size or scale of the distribution (e.g., width or extent).
    * @return the effective magnitude for the given input size or scale.
    */
  def effectiveMagnitude(l: Double): Double = l
}

/**
  * A trapezoidal probability distribution, arising from the convolution of two Box distributions
  * of half-widths `a` and `b` with `a <= b`. The flat top has half-width `b - a` and the ramps
  * extend to `a + b`, which is the support and so the accompanying fuzz's magnitude.
  *
  * This class is SCALE-FREE, and that is the whole point of it (#712). It records only the
  * RATIO `a / b`; every method takes the scale as the parameter `l`, exactly as `Box` and
  * `Gaussian` already did. A shape that carried its own scale had to be rescaled by hand
  * wherever a magnitude was rescaled -- converting between relative and absolute space, and
  * applying a derivative -- and four sites did the rescaling of the magnitude while none did the
  * shape, so an `AbsoluteFuzz(1.79E-4, Trapezoid(2.13E-5, 4.05E-5))` claimed a support of
  * 6.18E-5 and a magnitude of 1.79E-4 at the same time. There is now no scale here to get wrong.
  * The class scaladoc used to propose the opposite refactor -- giving `Box` and `Gaussian` their
  * own scale, #257 -- which would have spread the defect rather than removed it.
  *
  * Given `l` (the support, `a + b`) and `ratio` (`a / b`), the half-widths are recovered as
  * `b = l / (1 + ratio)` and `a = l * ratio / (1 + ratio)`.
  *
  * @param ratio the ratio of the smaller constituent half-width to the larger, in [0, 1].
  */
case class Trapezoid(ratio: Double) extends Shape {
  require(ratio >= 0 && ratio <= 1, s"Trapezoid requires a ratio in [0, 1], got $ratio")

  /**
    * The two constituent half-widths `(a, b)` of this trapezoid at support `l`, with `a <= b`.
    * The inverse of `Trapezoid.ofHalfWidths`: `ofHalfWidths(a, b).halfWidths(a + b)` is `(a, b)`.
    *
    * @param l the support of the distribution, i.e. the accompanying fuzz's magnitude.
    */
  def halfWidths(l: Double): (Double, Double) = (aOf(l), bOf(l))

  /**
    * The larger constituent half-width, for a trapezoid of support `l`.
    */
  private def bOf(l: Double): Double = l / (1 + ratio)

  /**
    * The smaller constituent half-width, for a trapezoid of support `l`.
    */
  private def aOf(l: Double): Double = l * ratio / (1 + ratio)

  /**
    * The standard deviation of this Trapezoid distribution at support `l`, derived from the sum
    * of variances of the two constituent Box distributions: Var = a²/3 + b²/3 = (a²+b²)/3.
    *
    * NOTE this takes `l` where it used to be a `val`, which is what makes the class scale-free:
    * it was the ONLY reader of `a` and `b` that carried scale, the other two being the pure ratio
    * `a / b`.
    *
    * @param l the support of the distribution, i.e. the accompanying fuzz's magnitude.
    * @return the standard deviation.
    */
  def sigma(l: Double): Double = {
    val (a, b) = (aOf(l), bOf(l))
    math.sqrt((a * a + b * b) / 3.0)
  }

  /**
    * Convert this Trapezoid to the magnitude of an equivalent Gaussian.
    * Used when further convolution is required (n >= 3 Box distributions).
    *
    * @param l the support of this distribution.
    */
  def toGaussianAbsolute[T: HasValue](l: Double): T =
    summon[HasValue[T]].fromDouble(sigma(l))

  /**
    * Computes a value based on the given confidence level. The method distinguishes between a
    * flat-top region, where the result is independent of confidence, and a ramp region, where it
    * is not. Special cases are handled for confidence values of 0.0 and 1.0.
    *
    * @param l          the support of the distribution.
    * @param confidence the tail, between 0.0 and 1.0. See `Shape` for the terms.
    * @return the half-width of the symmetric interval: b (1 - c) on the flat top, where c >= ratio,
    *         and l - 2 sqrt(abc) on the ramps, where c <= ratio. The two meet at b - a.
    */
  def wiggle(l: Double, confidence: Double): Double = confidence match {
    case 0.0 => Double.PositiveInfinity
    case 1.0 => 0.0
    case _ =>
      val (a, b) = (aOf(l), bOf(l))
      // NOTE the flat top used to give b - a for every confidence, "like Box" -- the same defect (#870).
      if (a < b && confidence > ratio)
        b * (1 - confidence) // flat-top region
      else
        (a + b) - 2 * math.sqrt(a * b * confidence) // ramp region
  }

  /**
    * Computes the probability that a random point falls within [-x, x].
    *
    * @param l the support of the distribution.
    * @param x the half-width of the region of interest.
    * @return the probability.
    */
  def probability(l: Double, x: Double): Double = {
    val (a, b) = (aOf(l), bOf(l))
    x match {
      case y if y <= 0.0 => 0.0
      case y if y >= a + b => 1.0
      case y if y <= b - a => y / b // flat-top region
      case y => // ramp region
        (b - a) / b + (1.0 / (4 * a * b)) * (4 * a * a - (a + b - y) * (a + b - y))
    }
  }

  /**
    * Calculates the effective magnitude of the trapezoid of support `l`.
    *
    * @param l the support of the distribution.
    * @return the effective magnitude, which for a Trapezoid is its standard deviation.
    */
  def effectiveMagnitude(l: Double): Double = sigma(l)
}

object Trapezoid {
  /**
    * Build a Trapezoid from the two constituent half-widths, which is how both of its construction
    * sites have them. The accompanying magnitude must be `a + b`, the support.
    *
    * @param a the smaller half-width.
    * @param b the larger half-width.
    * @return a Trapezoid recording only the ratio `a / b`.
    */
  def ofHalfWidths(a: Double, b: Double): Trapezoid = {
    require(a <= b, s"Trapezoid.ofHalfWidths requires a <= b, got a=$a, b=$b")
    Trapezoid(if (b == 0) 0 else a / b)
  }
}

/**
  * A "normal" probability distribution function.
  */
case object Gaussian extends Shape {
  /**
    * Get the convolution of sum of two Gaussian distributions.
    *
    * This follows the fact that Var(X + Y) = Var(X) + Var(Y)
    *
    * See https://en.wikipedia.org/wiki/Variance
    *
    * @param sigma1 the first standard deviation.
    * @param sigma2 the second standard deviation.
    * @return a double which is the root-mean-square of the sigmas.
    */
  def convolutionSum(sigma1: Double, sigma2: Double): Double =
    rootSumSquares(sigma1, sigma2)

  /**
    * For the convolution of the product of two (independent) Gaussian distributions (see https://en.wikipedia.org/wiki/Variance).
    * You must not use this expression when multiplying a fuzzy number by itself, for example, because then they are not independent.
    *
    * Var(X Y) = mux mux Var(Y) + muy muy Var(X) + Var(X) Var(Y)
    *
    * Therefore, (sigma(x*y))**2 = (mux sigma(y))**2 + (muy sigma(x))**2 + (sigma(x) sigma(y))**2
    *
    * Or, dividing by (mux muy)**2 (i.e., using relative variations)
    *
    * sigma(x/mux * y/muy)**2 = sigma(x/mux)**2 + sigma(y/muy)**2 + (sigma(x/mux) sigma(y/muy))**2
    *
    * NOTE (#714): `Variance.convolution` now implements exactly that. It used to end in
    * `sigma(x) sigma(y)` rather than its square -- the `rho = 1/2` case of the correlated
    * formula -- so it overstated every product by up to 22.5%, and made the fuzz of `(a*b)*c`
    * and `a*(b*c)` disagree. The `else` branch below is the `rho = 1` case, for operands that
    * are fully correlated: that one is unchanged and still right.
    *
    * DIMENSIONS: both arguments must be RELATIVE standard deviations, which are dimensionless.
    * The formula is homogeneous only in that case -- `x²y²` cannot sit beside `x²` otherwise --
    * and a product's ABSOLUTE sigma is not a function of the two operand sigmas ALONE, because
    * the identity above needs the means as well (given those, the absolute form is equally exact
    * and divides by nothing: that is #716). That precondition is met
    * because the only caller is `RelativeFuzz.*`, where both arguments descend from `tolerance`,
    * and a mixed-style convolute throws there rather than arriving here. Contrast
    * `convolutionSum` above, which takes ABSOLUTE sigmas: it is reached from `AbsoluteFuzz.*`,
    * and `Fuzziness.combine` normalises to the style the operation needs before either is called.
    *
    * @param sigma1      the first RELATIVE standard deviation (dimensionless).
    * @param sigma2      the second RELATIVE standard deviation (dimensionless).
    * @param independent whether the distributions are independent.
    * @return the relative standard deviation of the product.
    */
  def convolutionProduct(sigma1: Double, sigma2: Double, independent: Boolean): Double =
    if (independent)
      convolution(sigma1, sigma2)
    else
      sigma1 + sigma2

  /**
    * Adjusts the given value based on the specified confidence level, using the properties
    * of a Gaussian distribution.
    *
    * @param l          the scale or size parameter, typically representing the standard deviation of a Gaussian distribution.
    * @param confidence the confidence level, a value between 0 and 1, representing the desired probability threshold.
    * @return a double representing the adjusted value based on the confidence level and scale.
    */
  def wiggle(l: Double, confidence: Double = oneSigma): Double =
    l / sigma * erfInv(1 - confidence)

  /**
    * Computes the probability that random points will be found with the range `-x` to `+x` where `l` is the standard deviation of this Gaussian.
    *
    * @param l the size or scale of the probability density function (e.g., standard deviation for a Gaussian distribution).
    * @param x the specific point that bounds the region we're interested in.
    * @return the calculated probability density at the given point.
    */
  def probability(l: Double, x: Double): Double = x match {
    case Double.PositiveInfinity =>
      1
    case _ =>
      erf(x * sigma / l)
  }
  /**
    * The standard deviation of a normal distribution whose variance is 1/2.
    * This is the basis of the inverse error function.
    */
  val sigma: Double =
    math.sqrt(0.5)

  /**
    * Computes the effective magnitude of a Gaussian distribution based on the input parameter.
    *
    * @param l the scale parameter, typically representing the standard deviation of a Gaussian distribution.
    * @return a double representing the effective magnitude.
    */
  def effectiveMagnitude(l: Double): Double = l
}

/**
  * Represents a trait that provides an optional fuzzy characteristic.
  *
  * This trait is used to encapsulate fuzziness-related behavior.
  * The fuzziness is represented as an optional value of type `Fuzziness[Double]`.
  *
  * Suitable when there's a need to describe uncertain or imprecise values
  * through a specific fuzziness model.
  */
trait WithFuzziness {
  /**
    * Retrieves an optional fuzziness value associated with this instance.
    *
    * The fuzziness value, if present, provides information about the level of uncertainty
    * or imprecision, modeled as a `Fuzziness[Double]`.
    *
    * @return an `Option` containing the `Fuzziness[Double]` value if defined, or `None` if no fuzziness is specified.
    */
  def fuzz: Option[Fuzziness[Double]]
}

/**
  * Trait which models the behavior of something with (maybe) fuzziness.
  *
  * See also related trait Fuzzy[X] but note that there, the parametric type X
  * corresponds to the quantity itself, not its fuzziness.
  *
  * @tparam T the type of fuzziness.
  */
trait Fuzz[T] extends WithFuzziness {

  /**
    * Adds the provided fuzziness to the current `Fuzz[T]` and returns the resulting value.
    * This method may utilize the fuzziness parameter for calculations where applicable.
    *
    * @param f the fuzziness to add, represented as a Fuzziness[T].
    * @return a Number that represents the result of adding the provided fuzziness.
    */
  def addFuzz(f: Fuzziness[T]): Fuzz[Double]

  /**
    * Creates a fuzziness value with zero magnitude and a Gaussian distribution.
    * This method provides a representation of deterministic or non-fuzzy values
    * by ensuring that the fuzziness magnitude is explicitly zero.
    *
    * @tparam U a supertype of T that also satisfies the HasValue type class constraint.
    * @return a Fuzziness[U] instance with zero magnitude and Gaussian shape.
    */
  def noFuzz[U >: T : HasValue]: Fuzziness[U] =
    AbsoluteFuzz(summon[HasValue[U]].fromDouble(0), Gaussian)
}

/**
  * Type class trait HasValue[T].
  *
  * This is used to represent quantities of different underlying units/dimensions.
  *
  * @tparam T the underlying type of this HasValue.
  */
trait HasValue[T] extends Fractional[T] {
  /**
    * Method to return a String representation of a T value.
    *
    * @param t a T value.
    * @return the corresponding String.
    */
  def render(t: T): String

  /**
    * Method to yield a T from a Double.
    *
    * @param x a Double.
    * @return the corresponding value of T.
    */
  def fromDouble(x: Double): T

  /**
    * Method to scale a T value, according to a constant.
    *
    * This is essentially the inverse of the ratio method.
    *
    * @param t a T value.
    * @param f a factor (a Double, i.e., dimensionless).
    * @return a scaled value of T.
    */
  def scale(t: T, f: Double): T

  /**
    * Method to yield a "normalized" version of x.
    * For a Numeric object, this implies the absolute value, i.e., with no sign.
    *
    * @param x the value.
    * @return the value, without any sign.
    */
  def normalize(x: T): T

  /**
    * Method to multiply a `U` by a `V`, resulting in a `T`.
    *
    * @param u a `U` value.
    * @param v a `V` value.
    * @tparam U the type of u.
    * @tparam V the type of v.
    * @return a T whose value is u * v.
    */
  def multiply[U: HasValue, V: HasValue](u: U, v: V): T =
    fromDouble(summon[HasValue[U]].toDouble(u) * summon[HasValue[V]].toDouble(v))
}

/**
  * Trait HasValueDouble provides functionality for manipulating `Double` values
  * within the context of the `HasValue` type class. It extends the behavior of
  * `HasValue[Double]`, `DoubleIsFractional`, and `Ordering.Double.IeeeOrdering` to
  * work specifically with `Double`-typed quantities, offering operations like rendering,
  * scaling, and normalizing `Double` values.
  *
  * The default implementation of `render` provides a convenient string
  * representation of a `Double`, either in fixed-point or scientific notation
  * depending on the value.
  */
trait HasValueDouble extends HasValue[Double] with DoubleIsFractional with Ordering.Double.IeeeOrdering {
  /**
    * Renders a `Double` value as a string, choosing between fixed-point or
    * scientific notation representation based on specific criteria.
    *
    * @param t the `Double` value to be rendered.
    * @return a string representation of the `Double` value in either
    *         fixed-point or scientific notation format.
    */
  def render(t: Double): String = {
    // Use scientific notation only for values outside [0.001, 10000) (Notation.useScientific).
    // Within that range always stay decimal, even if the fractional part is all zeros
    // (e.g. 100.0 must not be scaled to 1.0E+02 during mask calculation).
    if (Notation.useScientific(t)) {
      f"$t%.20E"
    } else {
      f"$t%.99f"
    }
  }

  /**
    * Converts the input `Double` value and returns it as-is.
    *
    * @param x the `Double` value to be processed.
    * @return the same `Double` value provided as input.
    */
  def fromDouble(x: Double): Double = x

  /**
    * Scale the parameter x by the constant factor f.
    *
    * @param t a value.
    * @param f a factor.
    * @return x * f.
    */
  def scale(t: Double, f: Double): Double = t * f

  /**
    * Method to yield a "normalized" version of x.
    * For a Numeric object, this implies the absolute value, i.e. with no sign.
    *
    * @param x the value.
    * @return the value, without any sign.
    */
  def normalize(x: Double): Double =
    math.abs(x)
}

/**
  * Companion object for the HasValue type class.
  *
  * This object provides an implicit implementation of the HasValue type class
  * for Double values through the HasValueDouble trait.
  *
  * The HasValue type class is designed to represent a type that can interoperate
  * with fractional operations, scaling, normalization, and rendering to a string.
  */
object HasValue {
  /**
    * An implicit object extending `HasValueDouble`, providing functionality for
    * working with `Double` values within the `HasValue` type class.
    *
    * This object offers default implementations of operations such as rendering,
    * scaling, normalization, and fractional operations for `Double` values.
    *
    * As an implicit object, it allows for automatic resolution of the `HasValue`
    * type class for `Double` values in relevant contexts.
    */
  implicit object DoubleHasValue extends HasValueDouble

}