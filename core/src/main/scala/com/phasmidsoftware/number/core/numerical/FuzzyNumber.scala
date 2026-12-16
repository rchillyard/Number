/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.inner.Fuzziness.oneSigma
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.withinWiggleRoom
import com.phasmidsoftware.number.core.numerical.Number.prepareWithSpecialize
import com.phasmidsoftware.number.core.inner.Notation.{Asterisk, Ellipsis, sPlusMinus, withAsterisk}

import scala.collection.mutable

/**
  * This class models a Number, exact or fuzzy: it is exact when `fuzz` is `None` (#330).
  * See GeneralNumber for more details on the actual representation.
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
  * NOTE equals and hashCode are GeneralNumber's, which compare the nominal value, the representation and the fuzz.
  * A fuzzy equality, such as compare(...)==0 or Same, cannot be equals: no hashCode could agree with it, and it
  * would widen the set of equal values. Fuzzy comparison belongs to compare and FuzzyEq (#332).
  *
  * @param nominalValue the (nominal) value of the Number, expressed as a nested Either type.
  * @param rep          the representation of the Number: valid representations are: PureNumber, Radian, and NatLog.
  * @param fuzz         the fuzziness of this Number.
  */
case class FuzzyNumber(override val nominalValue: Value, override val rep: Representation, override val fuzz: Option[Fuzziness[Double]]) extends GeneralNumber(nominalValue, rep, fuzz) with Fuzz[Double] {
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
    if (fuzz.isEmpty) ExactNumber.isSame(this, x, confidence)
    else x match {
      case RealField(n) =>
        isSame(n, confidence)
      case n: Number =>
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
  lazy val normalizeFuzz: Number = this match {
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
  lazy val simplify: Number = fuzz match {
    case None =>
      ExactNumber.simplify(this)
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
  def doAdd(x: Number): Number =
    if (fuzz.isEmpty) GeneralNumber.plus(this, x)
    else FuzzyNumber.plus(this, x) // NOTE: required but why?

  /**
    * Multiply a Number by this FuzzyNumber.
    *
    * @param x the multiplicand.
    * @return the product.
    */
  infix def doMultiply(x: Number): Number =
    if (fuzz.isEmpty) GeneralNumber.times(this, x)
    else FuzzyNumber.times(this, x)

  /**
    * Raise this Number to the power p.
    * NOTE this method can be eliminated but the unit tests will be a little off. Need to understand exactly why.
    *
    * @param p a Number.
    * @return this Number raised to power p.
    */
  def doPower(p: Number): Number =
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
  def compare(other: Number): Int =
    if (fuzz.isEmpty) Number.doCompare(this, other)
    else fuzzyCompare(other, oneSigma)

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
    * NOTE this method can be eliminated but the unit tests will be off. Need to understand exactly why.
    *
    * @return an Int which is negative, zero, or positive according to the magnitude of this.
    */
  lazy val signum: Int =
    if (fuzz.isEmpty) Number.signum(this)
    else signum()

  /**
    * Method to determine the sense of this number: negative, zero, or positive.
    * If this FuzzyNumber cannot be distinguished from zero with p confidence, then
    *
    * @param confidence the confidence desired.
    * @return an Int which is negative, zero, or positive according to the magnitude of this.
    */
  def signum(confidence: Double = oneSigma): Int =
    if (fuzz.isEmpty) signum
    else if (isProbablyZero(confidence)) 0 else Number.signum(this)

  /**
    * @param confidence the confidence desired. Ignored if isZero is true.
    * @return true if this Number is equivalent to zero with at least p confidence.
    */
  def isProbablyZero(confidence: Double = oneSigma): Boolean =
    GeneralNumber.isZero(this) || (for (f <- fuzz; x <- toNominalDouble) yield withinWiggleRoom(confidence, f, x)).getOrElse(false)

  def probabilityOfZero: Option[Double] =
    for {
      f <- fuzz
      x <- Value.maybeDouble(nominalValue)
    } yield f.probabilityOfZero(x)

  def thresholdConfidence: Option[Double] =
    for {
      f <- fuzz
      x <- Value.maybeDouble(nominalValue)
    } yield f.normalizeShape.thresholdConfidence(x)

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
  def composeDyadicFuzzy(other: Number, rep: Representation)(op: DyadicOperation, independent: Boolean, coefficients: Option[(Double, Double)]): Option[Number] =
    for (n <- composeDyadic(other, rep)(op); t1 <- this.toNominalDouble; t2 <- other.toNominalDouble) yield {
      val zeroProduct = op == DyadicOperationTimes && (n.toNominalDouble contains 0.0)
      // NOTE a product of zero has no relative fuzz to state -- the ratio is infinite -- so
      // this one case propagates in absolute space instead, where d(xy) = y.dx (+) x.dy.
      // Before #680 it produced RelativeFuzz(Infinity), or, where the product underflowed to
      // zero, a relative fuzz asserting that the result was exactly zero.
      val relative = if (zeroProduct) false else !op.absolute
      val cs = if (zeroProduct) Some((t2, t1)) else coefficients
      val q = Fuzziness.dyadicFuzziness(op, t1, t2, n.nominalValue, relative, independent, cs)(fuzz, other.fuzz)
      // NOTE with neither operand fuzzy there is no fuzz to carry, and the result is exact (#824).
      q match {
        case Some(_) =>
          FuzzyNumber(n.nominalValue, n.rep, q)
        case None =>
          ExactNumber(n.nominalValue, n.rep)
      }
    }

  /**
    * Render this FuzzyNumber as a String representation, as the strict-GUM setting says
    * (`Notation.strictGum`, #856).
    *
    * @return a String representation of this FuzzyNumber.
    */
  lazy val render: String =
    if (fuzz.isEmpty) ExactNumber.render(this)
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
      // 4.14159265358979300[68], rather than hiding it behind an asterisk (#856).
      case Some(f) if strict || f.shape == Gaussian || isPercentage(f) =>
        f.getQualifiedString(toNominalDouble.getOrElse(0.0))
      case Some(f) =>
        markedDigits(f) match {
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
    case None =>
      ExactNumber.show(this)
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
    * An exact number in its own notation (`ExactNumber.toString`); a fuzzy one in the case-class form
    * it has always had.
    *
    * @return a String.
    */
  override lazy val toString: String =
    if (fuzz.isEmpty) ExactNumber.toString(this)
    else scala.runtime.ScalaRunTime._toString(this)

  /**
    * Make a copy of this Number, given the same degree of fuzziness as the original.
    * Both the nominalValue and the representation will be changed.
    *
    * @param v the nominalValue.
    * @param rep the representation.
    * NOTE with no fuzz the result is an `ExactNumber`, as `make(fo)` already gave: a fuzz-free
    * `FuzzyNumber` is a second way of writing an exact number, and arithmetic should not carry it
    * forward (#824).
    *
    * @return a FuzzyNumber, or an ExactNumber if this has no fuzz.
    */
  def make(v: Value, rep: Representation): Number = fuzz match {
    case Some(_) =>
      FuzzyNumber(v, rep, fuzz)
    case None =>
      ExactNumber(v, rep)
  }

  /**
    * Make a copy of this Number, with the same nominalValue and representation but with a different nominalValue of fuzziness.
    *
    * @param fo the (optional) fuzziness.
    * @return a Number.
    */
  def make(fo: Option[Fuzziness[Double]]): Number = fo match {
    case Some(_) =>
      FuzzyNumber(nominalValue, rep, fo)
    case None =>
      ExactNumber(nominalValue, rep)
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
  def make(v: Double, rep: Representation, fo: Option[Fuzziness[Double]]): Number = fo match {
    case Some(_) =>
      FuzzyNumber(Value.fromDouble(Some(v)), rep, fo)
    case None =>
      ExactNumber(Value.fromDouble(Some(v)), rep)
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
      case Some(x) if x != 0.0 && !x.isNaN && !x.isInfinite =>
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
  implicit object NumberIsFuzzy extends Fuzzy[Number] {
    /**
      * Method to determine if x1 and x2 can be considered the same with a probability of p.
      *
      * @param confidence a probability between 0 and 1 -- 0 would always result in true; 1 will result in false unless x1 actually is x2.
      * @param x1 a value of X.
      * @param x2 a value of X.
      * @return true if x1 and x2 are considered equal with probability p.
      */
    def same(confidence: Double)(x1: Number, x2: Number): Boolean =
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
  def fuzzyCompare(x: Number, y: Number, confidence: Double = oneSigma): Int =
    GeneralNumber.plus(x, Number.negate(y)).signum(confidence)

  /**
    * Method to construct an invalid Number.
    *
    * @return Number.apply()
    */
  def apply(): Number =
    Number.apply()

  /**
    * Method to add a FuzzyNumber and a (general) Number.
    *
    * @param x a FuzzyNumber.
    * @param y a Number.
    * @return the sum of x and y.
    */
  def plus(x: FuzzyNumber, y: Number): Number =
    x.alignRepresentations(y) match {
      case (a: GeneralNumber, b: GeneralNumber) =>
        val (p, q) = a.alignValueTypes(b)
        (p, q) match {
          // NOTE these tested the class, which meant "has fuzz" until #330 made every Number a FuzzyNumber.
          case (n: FuzzyNumber, _) if n.fuzz.isDefined =>
            composeDyadic(n, q, p.rep, DyadicOperationPlus, independent = true, None)
          case (_, n: FuzzyNumber) if n.fuzz.isDefined =>
            composeDyadic(n, p, q.rep, DyadicOperationPlus, independent = true, None)
          case (_, _) =>
            p `doAdd` q
        }
      case (number, number1) =>
        throw CoreException(s"cannot add $number and $number1")
    }

  /**
    * Evaluate a dyadic operator, defined by op, on n and q.
    * Parameter independent relates to the calculation of the error bounds of the result.
    *
    * CONSIDER removing this method (merging it with code in GeneralNumber). (#251)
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
  private def composeDyadic(n: Number, q: Number, rep: Representation, op: DyadicOperation, independent: Boolean, coefficients: Option[(Double, Double)]): Number = n match {
    case x: FuzzyNumber =>
      prepareWithSpecialize(x.composeDyadicFuzzy(q, rep)(op, independent, coefficients))
  }

  /**
    * Method to multiply two Numbers, the first a GeneralNumber.
    *
    * CONSIDER why do we have this as well as the times method in GeneralNumber? (#251)
    * Perhaps the type of x should be FuzzyNumber.
    *
    * @param x a GeneralNumber.
    * @param y a Number.
    * @return the product of x and y.
    */
  def times(x: GeneralNumber, y: Number): Number =
    x.alignRepresentations(y) match {
      case (a: GeneralNumber, b: GeneralNumber) =>
        val (p, q) = a.alignValueTypes(b)
        (p, q) match {
          // NOTE these tested the class, which meant "has fuzz" until #330.
          case (n: FuzzyNumber, _) if n.fuzz.isDefined =>
            composeDyadic(n, q, p.rep, DyadicOperationTimes, independent = x != y, None)
          case (_, n: FuzzyNumber) if n.fuzz.isDefined =>
            composeDyadic(n, p, q.rep, DyadicOperationTimes, independent = x != y, None)
          case (_, _) =>
            p `doMultiply` q
        }
      case (_, _) =>
        throw CoreException(s"cannot multiply $x and $y")
    }

  /**
    * Method to add fuzz to a FuzzyNumber.
    *
    * @param n the Number to be fuzzied.
    * @param f the fuzziness to be added.
    * @return a fuzzied version of n.
    */
  def addFuzz(n: Number, f: Fuzziness[Double]): Number =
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
  private def addFuzz(number: Number, v: Value, fo: Option[Fuzziness[Double]], fAdditional: Fuzziness[Double]): FuzzyNumber = {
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
  private def power(number: FuzzyNumber, p: Number): Number =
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
  def powerWithDoubleExponent(x: Number, y: Number): Option[Number] = {
    val base = x.scale(PureNumber)
    y.fuzz match {
      case Some(_) =>
        for {
          p <- base.toNominalDouble
          f = FuzzyNumber(Value.fromDouble(Some(p)), PureNumber, base.fuzz)
          z <- f.composeDyadicFuzzy(y, PureNumber)(DyadicOperationPower, independent = false, getPowerCoefficients(f, y))
        } yield z
      case None =>
        for (p <- base.toNominalDouble; q <- y.toNominalDouble) yield Number(math.pow(p, q))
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
  private def getPowerCoefficients(n: Number, p: Number): Option[(Double, Double)] =
    for (z <- n.toNominalDouble; q <- p.toNominalDouble) yield (q, q * math.log(math.abs(z)))

  /**
    *
    * @param confidence the confidence desired. Ignored if isZero is true.
    * @param f the fuzziness.
    * @param x the value to be tested (may be positive or negative).
    * @return true if x is within the tolerance range of f, given confidence level p. Otherwise, false
    */
  private def withinWiggleRoom(confidence: Double, f: Fuzziness[Double], x: Double) =
    f.normalizeShape.wiggle(confidence) > math.abs(x)
}

/**
  * A specific type of exception that is thrown to indicate an error related to fuzzy number operations or validations.
  *
  * @param str The error message that provides details about the exception.
  */
