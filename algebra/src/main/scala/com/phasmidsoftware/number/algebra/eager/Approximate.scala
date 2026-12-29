/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.core.Renderable
import com.phasmidsoftware.number.algebra.util.AlgebraException
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Fuzziness, Gaussian, Notation, RationalStyle}
import com.phasmidsoftware.number.core.inner.IEEE754
import com.phasmidsoftware.number.core.misc.FP.recover

import scala.util.Try

/**
  * Trait representing a structure that supports approximation.
  *
  * The `Approximate` trait provides a contract for classes that need
  * to define how their numerical representation can be approximated
  * in some way, typically to account for uncertainty, imprecision,
  * or computational limitations.
  */
trait Approximate extends Renderable:
  /**
    * Attempts to yield an `Eager` value from the current `Approximate`.
    *
    * This method leverages the `approximation` mechanism to compute an eager evaluation
    * of the value represented by the instance. It handles potential errors during the
    * conversion process by raising an `AlgebraException` if the approximation fails.
    *
    * @return an `Eager` representation of the approximated value if recovery is successful;
    *         otherwise, an `AlgebraException` is thrown indicating the failure to convert to `Real`.
    */
  def fuzzy: Eager
  /**
    * Attempts to compute an approximate representation of the current value.
    *
    * This method provides an optional approximation of the value represented by
    * the implementing class. The approximation may account for uncertainties or
    * computational limitations. By default, this method does not force computation
    * of the approximation unless explicitly requested.
    *
    * `force` governs the value it is given to, not the values that value is built from (#731).
    * Only an exact value needs approximating, because an inexact value already is one: so an
    * exact implementor declines and returns `None` unless `force` is true, while an inexact one
    * answers whatever it can either way. A composite forces its own operands regardless -- to
    * approximate `log_2(e)` you must approximate both parts whether or not either is exact -- and
    * applies the rule to its own result.
    *
    * The rule holds for leaves too, with no exception (#735). #731 exempted a leaf already holding
    * a `Real` on the grounds that returning it manufactures nothing, but that is an argument about
    * cost where the rule is about exactness, and it did not cover `Functional`: an exact `Angle` or
    * `NaturalExponential` was handing back an invented fuzzy decimal unforced.
    *
    * NOTE this is the computational kind of approximation: the value as a `Real`, exact wherever a
    * `Real` can hold it exactly, because comparison (`Number.eqv`, `Number.compare`) and the
    * composites (`BiFunction`, `UniFunction`, `Aggregate`) force their operands through it, and a
    * rational given fuzz here would carry an error that no calculation made (#581). The rendering
    * kind -- the best decimal that fits, with the rounding as its fuzz -- is `approximate(digits)` (#925).
    *
    * @param force a boolean flag indicating whether to force computation of
    *              the approximation. If `true`, the method will attempt to
    *              generate an approximation even if such computation
    *              is resource-intensive or not strictly necessary.
    *
    * @return an `Option` containing the approximate value as a `Real` if available,
    *         or `None` if no approximation can be computed.
    */
  def approximation(force: Boolean = false): Option[Real]

  /**
    * Computes an approximate representation of the current value.
    *
    * This method utilizes the `approximation` mechanism to derive the most
    * likely value in the form of a `Real`. Should the approximation fail,
    * an `AlgebraException` will be raised to indicate the error.
    *
    * An exact value is written as the nearest decimal a `Double` can carry, with the rounding as its
    * fuzz (#925): so ⅓ is 0.33333333333333333 ± 5.0E-18 (`Box`), as π/3 and √2 already were,
    * while ½ stays exact because its decimal terminates. An inexact value is an approximation
    * already, and is returned as it is. For a narrower space, use `approximate(digits)`.
    *
    * @return the approximate value as a `Real` if successful;
    *         throws an `AlgebraException` otherwise.
    */
  def approximate: Real =
    recover(approximation(true) map (r => if r.isExact then r.toDecimal(IEEE754.SignificantDecimalDigits) else r))(AlgebraException(s"Error approximating $this"))

  /**
    * The best decimal approximation of this value with at most `digits` significant digits,
    * carrying the rounding as its fuzz: the rendering kind of approximation (#925).
    *
    * For a table of values, where every entry must fit the same space: ⅓ to six digits is
    * 0.333333 ± 5.0E-7 (`Box`), and a value that is fuzzy already has the rounding added to its fuzz.
    * A value whose decimal terminates within `digits` stays exact.
    *
    * @param digits the most significant digits the result may have; at least one.
    * @return the approximation, as `Real.toDecimal` gives it.
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if no approximation can be obtained.
    */
  def approximate(digits: Int): Real =
    approximation(true).fold(throw AlgebraException(s"Error approximating $this to $digits digits"))(_.toDecimal(digits))

  /**
    * Attempts to compute an approximate complex representation of the current value.
    *
    * This method provides an optional approximation in the form of an `Eager` type.
    * By default, it does not perform the computation unless explicitly requested
    * through the `force` flag. The method may return `None` if no approximation
    * can be computed or if the operation fails.
    *
    * @param force a boolean flag indicating whether to force computation of the 
    *              approximation. If `true`, the method will attempt to perform
    *              a complex approximation even if it is resource-intensive or
    *              otherwise unwarranted.
    *
    * @return an `Option` containing the approximate value as an `Eager` if successful, 
    *         or `None` if no approximation is available.
    */
  def approximationComplex(force: Boolean = false): Option[Eager] = None

  /**
    * Converts the approximate representation of this number into a `Double`.
    *
    * This method attempts to approximate the value of this number by invoking 
    * the `approximation` method with `force = true`. If the approximation exists, 
    * it is converted to a `Double`. If no approximation can be obtained, an 
    * `AlgebraException` is thrown to indicate a logic error.
    *
    * @return the approximate value as a `Double`.
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if no approximation can be obtained.
    */
  lazy val toDouble: Double = this match {
    case x: Complex =>
      x.complex.modulus.toNominalDouble.getOrElse(throw AlgebraException(s"Complex.toDouble: no approximation: $x"))
    case _ =>
      // NOTE: it is possible for this to recurse infinitely if approximation(true) returns `Some(this)`.
      approximate.toDouble
  }

  /**
    * Render this value in at most `width` characters, as `Renderable.render(width, decimal)` describes:
    * the exact decimal, the value's own rendering, a stated Gaussian fuzz, a marked decimal, and failing
    * all of those hash signs (#950, #1073, #1079, #1080). Here since 1.16.0, because it is stated in terms of
    * `Real`, which `algebra.core` does not know (#1026).
    *
    * @param width   the most characters the result may have; at least one.
    * @param decimal true for a decimal; false to allow a symbolic rendering such as `π/3` or `√2`, where it fits.
    * @return a String of at most `width` characters.
    */
  override def render(width: Int, decimal: Boolean): String =
    require(width > 0, s"Renderable.render: width must be positive: $width")

    def fitting(s: String): Option[String] = Renderable.fitting(s, width)

    // The decimal forms of r with `digits` significant digits, in the order they are preferred.
    def decimalForms(r: Real, maximumPlaces: Option[Int])(digits: Int): Seq[String] =
      val context = new java.math.MathContext(digits, java.math.RoundingMode.HALF_EVEN)
      val rounded = new java.math.BigDecimal(r.value.n.bigInteger).divide(new java.math.BigDecimal(r.value.d.bigInteger), context)
      val exponent = if rounded.signum == 0 then 0 else rounded.precision - rounded.scale - 1
      val places = digits - 1 - exponent
      val marked = r.fuzz.nonEmpty || !r.value.toBigDecimal.contains(BigDecimal(rounded))
      def mark(w: String): String = if marked then (if w.contains('.') then w else w + ".") + Notation.Asterisk else w
      // NOTE a marked value is shown to `digits` digits, trailing zeros and all, since they are what the mark is about.
      val shown = if marked then rounded.setScale(places, java.math.RoundingMode.HALF_EVEN) else rounded
      val positional = Option.when(!marked || places >= 0)(mark(shown.toPlainString))
      val scientific = Option.when(exponent != 0) {
        val mantissa = shown.movePointLeft(exponent)
        mark(mantissa.setScale(math.max(mantissa.scale, 0)).toPlainString) + Notation.exponentSuffix(exponent)
      }
      if marked && maximumPlaces.exists(places > _) then Nil
      else if Notation.useScientific(rounded.doubleValue) then scientific.toSeq ++ positional
      else positional.toSeq ++ scientific

    // The most places a mark may claim for r: unlimited for an exact value.
    def maximumPlaces(r: Real): Option[Int] =
      for
        f <- r.fuzz
        absolute <- f.normalize(r.value.toDouble, relative = false)
        halfWidth <- absolute match
          case AbsoluteFuzz(m: Double, Gaussian) => Some(m * math.sqrt(3))
          case AbsoluteFuzz(m: Double, _) => Some(m)
          case _ => None
        places <- Fuzziness.markedPlaces(halfWidth)
      yield places

    def asDecimal(r: Real): Option[String] =
      if r.value.d == 0 then None
      else
        val limit = maximumPlaces(r)
        if r.fuzz.nonEmpty && limit.isEmpty then None
        else (width to 1 by -1).iterator.flatMap(decimalForms(r, limit)).flatMap(fitting).nextOption()

    // The stated form of r with the uncertainty u, rounded as it is to be stated, the value rounded to match (#1073).
    def statedForm(r: Real, u: java.math.BigDecimal): Option[String] =
      // NOTE only where the bracket follows a decimal place: 68(1) would read back as a product.
      Option.when(u.scale > 0) {
        val v = new java.math.BigDecimal(r.value.n.bigInteger).divide(new java.math.BigDecimal(r.value.d.bigInteger), u.scale, java.math.RoundingMode.HALF_EVEN)
        s"${v.toPlainString}(${u.unscaledValue})"
      }

    def statedForms(r: Real): Seq[String] =
      for
        f <- r.fuzz.toSeq
        if r.value.d != 0
        absolute <- f.normalize(r.value.toDouble, relative = false).toSeq
        s <- (absolute match
          // NOTE a stated uncertainty is used exactly (#1088).
          case a @ AbsoluteFuzz(m: Double, Gaussian) if m > 0 && !m.isInfinite => Some(a.statedDecimal.getOrElse(new java.math.BigDecimal(m)))
          case _ => None
        ).toSeq
        // NOTE as render states it, and then to one digit where that is shorter (#1082).
        form <- Seq(Fuzziness.statedUncertainty(s), Fuzziness.statedUncertainty(s, 1)).distinct.flatMap(statedForm(r, _))
      yield form

    // NOTE an exact rational is written as its exact decimal where that fits, repeating digits in angle
    // brackets: 22/7 in 20 is 3.<142857>, not 3.142857142857143≈ (#1079). Where the period is too long
    // to fit, the Decimal style writes n/d, and the rendering falls through to the approximate one.
    val exactDecimal: Option[String] = this match
      case e: Eager if decimal =>
        Eager.styledRational(e).map(_.renderLossless(RationalStyle.Decimal, false, width, 0)).filterNot(_.contains('/')).flatMap(fitting)
      case _ => None
    val own: Option[String] = (if decimal then Try(approximate.render).toOption else Some(render)).flatMap(fitting)
    val forced: Option[Real] = Try(approximation(true)).toOption.flatten
    val statedRendering: Option[String] = forced.toSeq.flatMap(statedForms).flatMap(fitting).headOption
    val decimalRendering: Option[String] = forced.flatMap(asDecimal)
    // NOTE a value with no decimal form, such as i or 1+2i, is shown as it renders where that fits (#1080):
    // there is nothing else to show, and hash signs claimed it was too wide.
    val noDecimal: Option[String] = Option.when(decimal && forced.isEmpty)(render).flatMap(fitting)
    // NOTE the outer parentheses of (1+2i) are there for the value inside an expression; standing alone,
    // 1+2i reads back as the same value. So where the whole rendering does not fit, it is tried without them.
    val bare: Option[String] = Option.when(!decimal || forced.isEmpty)(render).flatMap(Renderable.unwrapped).flatMap(fitting)
    exactDecimal orElse own orElse statedRendering orElse decimalRendering orElse noDecimal orElse bare getOrElse "#" * width
