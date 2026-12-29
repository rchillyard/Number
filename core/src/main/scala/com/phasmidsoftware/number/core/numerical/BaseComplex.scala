/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.misc.FP.*
import com.phasmidsoftware.number.core.numerical.BaseComplex.narrow
import com.phasmidsoftware.number.core.numerical.Complex.{convertToCartesian, convertToPolar}
import com.phasmidsoftware.number.core.numerical.Field.convertToNumber
import com.phasmidsoftware.number.core.inner.Fuzziness.comparisonConfidence
import com.phasmidsoftware.number.core.inner.Notation.{sELatin, sPlusMinus, sPower}
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.{negate, two, zero, zeroR}

/**
  * Abstract base class which implements Complex.
  *
  * @param real the real component.
  * @param imag the imaginary component.
  */
abstract class BaseComplex(val real: FuzzyNumber, val imag: FuzzyNumber) extends Complex {

  /**
    * Method to return this Field as a Complex.
    * If this is a RealField number x, return ComplexPolar(x) otherwise, return this.
    *
    * @return a Complex.
    */
  lazy val asComplex: Complex = this

  /**
    * Method to determine if this Field is equivalent to another Field (x).
    *
    * @param x the other field.
    * @return true if they are the same, otherwise false.
    */
  def isSame(x: Numerical, confidence: Double = comparisonConfidence): Boolean =
    (this, x) match {
      case (z, RealField(n)) =>
        z.`isSame`(n.asComplex, confidence)
      case (c1@ComplexCartesian(_, _), c2@ComplexPolar(_, _, _)) =>
        c2.isSame(c1, confidence)
      case (c1@ComplexPolar(_, _, _), c2@ComplexCartesian(_, _)) =>
        c2.isSame(convertToCartesian(c1), confidence)
      case (c1, c2: Complex) =>
        (c1 `subtract` c2).isProbablyZero(confidence)
      case (z, x: FuzzyNumber) =>
        z.`isSame`(RealField(x), confidence)
      case _ =>
        false
    }

  /**
    * Determines if this complex number has a modulus of unity (magnitude of one).
    * This is true if the modulus of the complex number, when subtracted by one, equals zero.
    *
    * @return true if the modulus of this complex number is unity (1), otherwise false.
    */
  lazy val isUnity: Boolean =
    modulus.doSubtract(FuzzyNumber.one).isZero

  /**
    * Add x to this Complex and return the result.
    *
    * @param x the addend.
    * @return the sum.
    */
  def add(x: Field): Field =
    sum(narrow(x, polar = false)) // NOTE an infinite modulus converts and adds correctly (#256).

  /**
    * Method to add this to the given parameter (a Cartesian).
    *
    * @param addend the complex addend.
    * @return the sum of this and addend.
    */
  def sum(addend: Complex): Complex = this match {
    case ComplexCartesian(_, _) => doAdd(addend)
    case ComplexPolar(_, _, _) => narrow(this, polar = false) `doAdd` addend
  }

  /**
    * Divide this Complex by x and return the result.
    * See * and invert for more detail.
    *
    * @param x the divisor.
    * @return the quotient.
    */
  def divide(x: Field): Field =
    this `multiply` x.invert

  /**
    * Multiply this Complex by x and return the result.
    *
    * * @param x the multiplicand.
    * * @return the product.
    */
  def multiply(x: Field): Field = x match {
    case RealField(n) =>
      numberProduct(n)
    case c@BaseComplex(_, _) =>
      product(c)
  }

  /**
    * Method to multiply this by the given parameter (a Polar).
    *
    * @param multiplicand the complex multiplicand.
    * @return the product of this and multiplicand.
    */
  def product(multiplicand: Complex): Complex = (this, multiplicand) match {
    case (ComplexPolar(_, _, _), ComplexPolar(_, _, _)) =>
      doMultiply(multiplicand)
    case (ComplexPolar(_, _, _), ComplexCartesian(_, _)) =>
      narrow(this, polar = false) `doMultiply` multiplicand
    case (ComplexCartesian(_, _), ComplexCartesian(_, _)) =>
      doMultiply(multiplicand)
    case (ComplexCartesian(_, _), ComplexPolar(_, _, _)) =>
      narrow(this, polar = true) `doMultiply` multiplicand
    case _ =>
      throw ComplexException(s"BaseComplex: product: $this, $multiplicand")
  }

  /**
    * Computes the result of raising this number (field element) to the given power `n`.
    *
    * @param n The exponent as a `Number` to which this field element will be raised.
    *          Can represent integer, rational, or other numerical values.
    * @return A new `Field` instance that is the result of performing the power operation.
    */
  def power(n: FuzzyNumber): Complex = this match {
    case ComplexPolar(re, im, w) if n.isRational =>
      doRationalPowerForComplexPolar(n, re, im, w)
    case ComplexPolar(re, im, w) =>
      ComplexPolar(re.doPower(n), im.doMultiply(n).scale(Radian), w)
    case c@ComplexCartesian(_, _) => n match {
      case FuzzyNumber.zero =>
        ComplexCartesian(FuzzyNumber.one, FuzzyNumber.zero)
      case FuzzyNumber.one =>
        c
      case FuzzyNumber.negOne =>
        c.invert
      case FuzzyNumber.two =>
        c.square
      case _ =>
        convertToPolar(c).power(n).asInstanceOf[Complex] // CONSIDER try to improve upon this (#309)
    }
  }

  /**
    * Raise this `Complex` to the power `p`.
    *
    * @param p a `Number`.
    * @return this `Number` raised to power `p`.
    */
  def power(p: Field): Field = (this, p) match {
    case (_, Constants.zero) =>
      Constants.one
    case (_, Constants.one) =>
      this
    case (_, Constants.minusOne) =>
      invert
    case (_, Constants.two) =>
      square
    // NOTE: this asked whether c equals e, formerly spelled compare(...) == 0 (#253). isSame is
    // the direct way to ask that, and is what the old compare reduced to for two Complex values.
    case (c, p) if c.isSame(Constants.e) && isIPi(p) =>
      Constants.minusOne // ASIDE Euler's identity
    // NOTE until #941 a real exponent threw here, though power(n: FuzzyNumber) handles it, and the
    // case for a real base called this method again with the same arguments.
    case (_, RealField(n)) =>
      power(n)
    // NOTE a complex exponent: z^w = exp(w ln z), on the principal branch (#941).
    case (z, w: BaseComplex) if !z.isZero =>
      w.multiply(z.ln).exp
    case _ =>
      throw CoreException(s"power not supported for: $this ∧ $p")
  }

  /**
    * Method to compute the square of the modulus (magnitude) of this complex number.
    *
    * @return the square of the modulus as a Number.
    */
  def modulusSquared: FuzzyNumber

  /**
    * Yields the inverse of this Complex.
    *
    * @return the result of invoking power(-1).
    */
  def invert: Field

  /**
    * Method to determine if this Field is actually a real (or imaginary) Number (i.e. not complex).
    * NOTE: to force this as a Number, use convertToNumber in the companion Object.
    *
    * @return a Some(x) if this is a Number; otherwise return None.
    */
  lazy val asNumber: Option[FuzzyNumber] =
    this match {
      case ComplexCartesian(x, y) if y.isProbablyZero() =>
        Some(x)
      case ComplexCartesian(x, y) if x.isProbablyZero() =>
        Some((y `doMultiply` y).makeNegative.make(SquareRoot))
      case ComplexPolar(r, theta, _) if theta.isProbablyZero() =>
        Some(r)
      // CONSIDER allowing approximately pi (#310)
      case ComplexPolar(r, theta, _) if theta == FuzzyNumber.pi =>
        Some(r.makeNegative)
      case p@ComplexPolar(_, theta, _) if (theta `doMultiply` 2).abs == FuzzyNumber.pi =>
        convertToCartesian(p).asNumber
      case _ =>
        None
    }

  /**
    * Method to determine the conjugate of this Complex number.
    *
    * @return the conjugate of this Complex.
    */
  lazy val conjugate: Complex =
    make(real, imag.makeNegative)

  /**
    * Instance method to make a Complex number from a real and an imaginary part.
    *
    * @param a the real part.
    * @param b the imaginary part.
    * @return a Complex number, either ComplexCartesian or ComplexPolar
    */
  def make(a: FuzzyNumber, b: FuzzyNumber): BaseComplex

  /**
    * Computes the sine of this complex number.
    * The result is calculated in the context of complex numbers, applying the necessary
    * formulas for the sine function on complex inputs.
    *
    * @return the sine of this complex number as an instance of `Field`.
    */
  lazy val sin: Field = this match {
    case ComplexCartesian(x, y) =>
      // sin(z) = (exp(iz) - exp(-iz)) / (2i)
      val (expIz: Field, expNegIz: Field) = asExponents(x, y)
      val numerator = expIz.asComplex `add` -expNegIz.asComplex
      val twoI = ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.two)
      numerator `divide` twoI
    case c@ComplexPolar(_, _, _) =>
      convertToCartesian(c).sin
  }

  /**
    * Computes the cosine of this field element, interpreted in the context of a complex number.
    * The cosine operation is defined mathematically and extended to work with complex values,
    * leveraging the properties of exponential functions in the complex plane.
    *
    * @return a `Field` representing the cosine of this field element.
    */
  lazy val cos: Field = this match {
    case ComplexCartesian(x, y) =>
      // cos(z) = (exp(iz) + exp(-iz)) / 2
      val (expIz: _root_.com.phasmidsoftware.number.core.numerical.Field, expNegIz: _root_.com.phasmidsoftware.number.core.numerical.Field) = asExponents(x, y) // iz = i(x+iy) = -y + ix
      val numerator = expIz.asComplex `add` expNegIz
      numerator `divide` RealField(FuzzyNumber.two)
    case c@ComplexPolar(_, _, _) =>
      convertToCartesian(c).cos
  }

  /**
    * Computes the tangent of this complex number.
    *
    * @return The tangent of this complex number as a `Field`.
    */
  lazy val tan: Field = sin `divide` cos

  /**
    * Computes the arc tangent of the given real number `y` in the context of this `Field`.
    * This implements atan2(y, x) where this represents the x coordinate.
    *
    * @param y the real number representing the y coordinate.
    * @return a `Field` representing the arc tangent atan2(y, x).
    */
  def atan(y: RealField): Field = this match {
    case ComplexCartesian(x, imag) if imag.isZero =>
      // Standard atan2(y, x) for real numbers
      // Use Number's atan method: x.atan(y)
      RealField(x.atan(y.x))
    case c@ComplexCartesian(_, _) =>
      // For complex x, use the real part and compute atan2
      val cartesian = convertToCartesian(c)
      RealField(cartesian.real.atan(y.x))
    case c@ComplexPolar(_, _, _) =>
      convertToCartesian(c).atan(y)
  }

  /**
    * Computes the hyperbolic sine (sinh) of this Complex number.
    *
    * This method is defined for both Cartesian and Polar representations of complex numbers:
    *
    * - For a complex number in Cartesian form (x + i·y), the formula used is:
    * sinh(x + i·y) = sinh(x)·cos(y) + i·cosh(x)·sin(y)
    *
    * - For a complex number in Polar form, it is first converted to Cartesian form
    * and the computation is then performed using the Cartesian formula.
    *
    * @return A new `ComplexCartesian` instance representing the hyperbolic sine
    *         of this Complex number.
    */
  lazy val sinh: Field = this match {
    case ComplexCartesian(x, y) =>
      // sinh(x+iy) = sinh(x)·cos(y) + i·cosh(x)·sin(y)
      // where sinh(x) = (e^x - e^(-x))/2, cosh(x) = (e^x + e^(-x))/2
      val ex = x.exp
      val enx = x.makeNegative.exp
      val sinhX = (ex `doSubtract` enx) `doMultiply` FuzzyNumber.half
      val coshX = (ex `doAdd` enx) `doMultiply` FuzzyNumber.half
      ComplexCartesian(sinhX `doMultiply` y.cos, coshX `doMultiply` y.sin)
    case c@ComplexPolar(_, _, _) =>
      convertToCartesian(c).sinh
  }

  /**
    * Computes the hyperbolic cosine (`cosh`) of this complex number.
    *
    * For a complex number expressed in Cartesian form (x + iy), the result is calculated using the formula:
    * cosh(x + iy) = cosh(x)cos(y) + i·sinh(x)sin(y).
    *
    * If the complex number is represented in polar form, it gets converted to Cartesian form, and the `cosh` is computed on the
    * Cartesian representation.
    *
    * @return The hyperbolic cosine of this complex number as a `Field`.
    */
  lazy val cosh: Field = this match {
    case ComplexCartesian(x, y) =>
      // cosh(x+iy) = cosh(x)·cos(y) + i·sinh(x)·sin(y)
      val ex = x.exp
      val enx = x.makeNegative.exp
      val sinhX = (ex `doSubtract` enx) `doMultiply` FuzzyNumber.half
      val coshX = (ex `doAdd` enx) `doMultiply` FuzzyNumber.half
      ComplexCartesian(coshX `doMultiply` y.cos, sinhX `doMultiply` y.sin)
    case c@ComplexPolar(_, _, _) =>
      convertToCartesian(c).cosh
  }

  /**
    * Represents the hyperbolic tangent (tanh) function as a field element.
    *
    * Computed as the division of the hyperbolic sine (sinh) and the hyperbolic cosine (cosh).
    *
    * This lazy value ensures the computation is deferred until the tanh field is accessed,
    * improving efficiency in cases where it is not immediately required.
    */
  lazy val tanh: Field = sinh `divide` cosh

  /**
    * Computes the natural logarithm of this Field.
    * For a real number x, this is equivalent to the logarithm base e: ln(x).
    * For a complex number, this computes the multivalued complex logarithm.
    *
    * @return the natural logarithm of this Field as a Field.
    */
  def ln: Field

  /**
    * Computes the exponential of this complex number.
    *
    * @return the exponential of this Field as a new Field instance.
    */
  lazy val exp: Field = this match {
    case ComplexCartesian(x, y) if y.isZero =>
      // exp(x + 0i) = e^x (real exponential)
      RealField(x.exp)
    case ComplexCartesian(x, y) if x.isZero =>
      // exp(0 + iy) = cos(y) + i*sin(y)
      // Use Euler's formula directly in Cartesian form
      ComplexCartesian(y.cos, y.sin)
    case ComplexCartesian(x, y) =>
      // exp(x + iy) = e^x * (cos(y) + i*sin(y))
      val eToX = x.exp.scale(PureNumber)
      val cosY = y.cos
      val sinY = y.sin
      ComplexCartesian(eToX `doMultiply` cosY, eToX `doMultiply` sinY)
    case c@ComplexPolar(r, theta, n) =>
      // For polar form, convert to Cartesian first
      convertToCartesian(c).exp
  }

  /**
    * Computes the exponential values of a complex number represented with the given real and imaginary parts.
    * Specifically, calculates the exponentials of the complex numbers i(x + iy) and -i(x + iy),
    * where `x` and `y` are the real and imaginary components, respectively.
    *
    * @param x the real component of the input complex number.
    * @param y the imaginary component of the input complex number.
    * @return a tuple containing two computed exponential results:
    *         (exp(i(x + iy)), exp(-i(x + iy))).
    */
  private def asExponents(x: FuzzyNumber, y: FuzzyNumber) = {
    val iz = ComplexCartesian(y.makeNegative, x) // iz = i(x+iy) = -y + ix
    val negIz = ComplexCartesian(y, x.makeNegative) // -iz = y - ix
    (iz.exp, negIz.exp)
  }

  /**
    * Method to render the imaginary value as a String.
    *
    * @return a String representing the imaginary value.
    */
  protected def showImaginary(polar: Boolean, branch: Int = 0, n: Int = 1): String = (imag, branch, n) match {
    case (FuzzyNumber.zero, 0, 1) | (FuzzyNumber.zeroR, 0, 1) =>
      "0"
    case (x, 0, 1) =>
      // CONSIDER Try to merge this code with the following case (#254)
      val sign = (x, polar) match {
        case (FuzzyNumber.zero, true) =>
          ""
        case (_, true) if x.isPositive =>
          ""
        case _ if x.isPositive =>
          "+"
        case _ =>
          "-"
      }
      // NOTE a Cartesian coefficient of one is not shown: (1+i), not (1+i1) (#1032).
      val magnitude = x.abs
      val coefficient = if (!polar && magnitude.isUnity) "" else magnitude.render
      s"${sign}i$coefficient"
    case (FuzzyNumber.zeroR, z, n) =>
      val x = FuzzyNumber.zeroR.doAdd(FuzzyNumber.twoPi.doMultiply(z).doDivide(n))
      val sign = (x, polar) match {
        case (FuzzyNumber.zero, true) =>
          ""
        case (_, true) =>
          ""
        case _ if x.isPositive =>
          "+"
        case _ =>
          "-"
      }
      s"${sign}i${x.abs.render}"
    case _ =>
      throw ComplexException(s"showImaginary: polar = $polar, branch = $branch, n = $n")
  }

  /**
    * Determines if the given `Field` is a complex number that represents
    * an imaginary number with a modulus equal to π.
    *
    * @param p the `Field` object to evaluate, which can be a complex number or any other type.
    *          If it is a complex, the method checks if it is purely imaginary and its modulus is π.
    * @return true if the `Field` is a purely imaginary complex number with modulus π, false otherwise.
    */
  private def isIPi(p: Field) = p match {
    case complex: Complex =>
      complex.isImaginary && complex.modulus == FuzzyNumber.pi
    case _ =>
      false
  }

  /**
    * Method to compute the result of raising a complex number, represented in polar form,
    * to a rational power. This involves converting the given power to a rational, computing
    * the radial component raised to the power, and resolving the appropriate branch for the
    * result based on the total number of branches `w`.
    *
    * @param n  the power to which the complex number is raised.
    * @param re the radial component (magnitude) of the complex number in polar form.
    * @param im the angular component (argument) of the complex number in polar form.
    * @param w  the number of branches to consider for the result, typically used for
    *           handling multivalued functions like roots in the complex plane.
    */
  private def doRationalPowerForComplexPolar(n: FuzzyNumber, re: FuzzyNumber, im: FuzzyNumber, w: Int) = recover(
    for {
      z <- n.toNominalRational
      r = re `power` n
      // NOTE a w-valued number to the power p/q has (q w)/gcd(p, q w) values: the numerator of
      // (q w)/p. This required (q w)/p to be whole, so a power of 2/3 threw (#941).
      branches <- Rational((z.invert * w).n.abs).maybeInt
    } yield ComplexPolar(r, im.doMultiple(z), branches)
  )(
    ComplexException("logic error: power")
  )
}

/**
  * Companion object to BaseComplex.
  */
object BaseComplex {

  /**
    * Method used by pattern-matching to yield the real and imaginary parts of a BaseComplex.
    *
    * NOTE this is dangerous.
    *
    * @param complex a BaseComplex.
    * @return an optional tuple of two Numbers (real, imag).
    */
  def unapply(complex: BaseComplex): Option[(FuzzyNumber, FuzzyNumber)] =
    Some(complex.real, complex.imag)

  /**
    * Method to take a field and narrow it to a BaseComplex.
    *
    * @param x     a Field.
    * @param polar whether we want a polar result or a cartesian result.
    * @return a BaseComplex.
    */
  def narrow(x: Field, polar: Boolean): Complex = x match {
    case c@ComplexCartesian(_, _) =>
      if (polar) convertToPolar(c) else c
    case c@ComplexPolar(_, _, _) =>
      if (!polar) convertToCartesian(c) else c
    case RealField(x) =>
      ComplexCartesian(x, FuzzyNumber.zero)
    case _ =>
      throw CoreException(s"BaseComplex: narrow: x can't be matched: $x")
  }
}

/**
  * Case class to represent a Cartesian complex object.
  *
  * @param x the real part.
  * @param y the imaginary part.
  */
case class ComplexCartesian(x: FuzzyNumber, y: FuzzyNumber) extends BaseComplex(x, y) {

  /**
    * Method to determine if this `NumberLike` object is exact.
    * For instance, `Number.pi` is exact, although if you converted it into a `PureNumber`, it would no longer be exact.
    *
    * @return true if this `NumberLike` object is exact in a representation-less context, else false.
    */
  lazy val isExact: Boolean =
    x.isExact && y.isExact

  /**
    * Method to determine the modulus of this Complex number.
    *
    * CONSIDER implementing real in the Complex trait (not just BaseComplex). (#311)
    *
    * @return the modulus of this Complex.
    */
  // NOTE until #941 this was real or imag itself on an axis, so the modulus of -2 + 0i was -2: its ln
  // was complex, and a test that a difference's modulus is below a tolerance passed for any
  // difference on the negative axis.
  lazy val modulus: FuzzyNumber =
    if (isReal) real.abs else if (isImaginary) imag.abs else convertToPolar(this).asInstanceOf[BaseComplex].real

  /**
    * Method to determine if this Complex is real-valued (i.e., the point lies on the real axis).
    *
    * @return true is y is zero.
    */
  lazy val isReal: Boolean =
    y.isZero

  /**
    * Method to determine if this Complex is imaginary-valued (i.e. the point lies on the imaginary axis).
    *
    * @return true if the real part is zero (argument is a multiple of pi/2).
    */
  lazy val isImaginary: Boolean =
    x.isZero

  /**
    * Change the sign of this Number.
    */
  lazy val unary_- : Field =
    make(FuzzyNumber.negate(real), FuzzyNumber.negate(imag))

  /**
    *
    * @return a Number (in radians).
    */
  lazy val argument: FuzzyNumber =
    convertToPolar(this).argument

  /**
    * Rotate this Complex number by pi/2 counter-clockwise (i.e. multiply by i).
    *
    * @return the value of this * i.
    */
  lazy val rotate: BaseComplex =
    ComplexCartesian(imag.makeNegative, real)

  /**
    * Method to multiply this BaseComplex by a Number.
    *
    * @param n the Number.
    * @return a Complex with the same argument as this but a different magnitude.
    */
  def numberProduct(n: FuzzyNumber): Complex =
    if (n.isImaginary)
      doMultiply(ComplexCartesian.fromImaginary(n))
    else
      make(x `doMultiply` n, y `doMultiply` n)

  /**
    * Add two Cartesian Complex numbers.
    *
    * @param complex the addend.
    * @return the sum.
    */
  def doMultiply(complex: Complex): Complex = complex match {
    case ComplexCartesian(a, b) =>
      val real: FuzzyNumber = (a `doMultiply` x) `doAdd` (b `doMultiply` y `doMultiply` FuzzyNumber.negOne)
      val imag: FuzzyNumber = (a `doMultiply` y) `doAdd` (b `doMultiply` x)
      ComplexCartesian(real, imag)
    case ComplexPolar(_, _, _) =>
      throw ComplexException("logic error: ComplexCartesian.doAdd")
  }

  /**
    * Determines if the current Cartesian complex number is approximately zero based on a given confidence level.
    *
    * @param confidence the confidence level for determining if the number is considered zero.
    *          A higher value indicates greater certainty. Ignored if the number is exactly zero.
    * @return true if both the real and imaginary parts are approximately zero with the given confidence level, false otherwise.
    */
  def isProbablyZero(confidence: Double): Boolean =
    x.isProbablyZero(confidence) && y.isProbablyZero(confidence)

  /**
    * Method to determine if this complex number is probably zero (with probability of 1/2).
    *
    * @return true if the magnitude of this Field is zero.
    */
  lazy val isZero: Boolean =
    isProbablyZero()

  /**
    * Determines if either the real or imaginary part of this Complex number is infinite.
    *
    * @return true if the real part or the imaginary part is infinite; false otherwise.
    */
  lazy val isInfinite: Boolean =
    x.isInfinite || y.isInfinite

  /**
    * Computes the natural logarithm of this Field.
    * For a real number x, this is equivalent to the logarithm base e: ln(x).
    * For a complex number, this computes the multivalued complex logarithm.
    *
    * @return the natural logarithm of this Field as a Field.
    */
  lazy val ln: Field = {
    // ln(z) = ln(|z|) + i·arg(z)
    // where |z| is the modulus and arg(z) is the argument
    val mag = modulus
    val arg = argument
    mag.ln match {
      case RealField(lnMag) =>
        // argument is in Radian representation (units of π), convert to pure number (actual radians)
        // Use scale to convert: Scalar.convert uses scaleDouble which multiplies by π
        val argPure = arg.scale(PureNumber)
        ComplexCartesian(lnMag, argPure)
      case _ =>
        throw ComplexException("ln of modulus did not produce a RealField")
    }
  }

  /**
    * Lazily computed normalized Field value based on the normalization of the `x` and `y` components
    * of the current `ComplexCartesian` instance.
    *
    * The normalization process involves:
    * - Converting the normalized `x` and `y` components into numerical representations.
    * - Constructing a `ComplexCartesian` representation from these components.
    * - Simplifying the result to a `RealField` if the imaginary part is zero, or retaining the `ComplexCartesian` otherwise.
    *
    * @return A `Field` instance representing the normalized form of the current value.
    */
  lazy val normalize: Field =
    ComplexCartesian(convertToNumber(x.normalize), convertToNumber(y.normalize)) match {
      case ComplexCartesian(real, imag) if imag.isZero =>
        RealField(real)
      case c =>
        c
    }

  /**
    * Action to simplifyAndEvaluate this ComplexCartesian and render it as a String,
    * that is to say we eagerly evaluate this ComplexCartesian as a String.
    *
    * @return a String representing the value of this value.
    */
  lazy val render: String =
    if (isReal)
      x.render
    else if (isImaginary)
      // NOTE the sign goes before the i, which ComplexParser reads back: -i3, not i-3; and i, not i1 (#1032).
      showImaginary(polar = false) match {
        case w if w.startsWith("+") => w.substring(1)
        case w => w
      }
    else
      s"""(${x.render}${showImaginary(polar = false)})"""

  /**
    * Add two Cartesian Complex numbers.
    *
    * @param complex the addend.
    * @return the sum.
    */
  def doAdd(complex: Complex): BaseComplex = complex match {
    case ComplexCartesian(a, b) =>
      ComplexCartesian(x `doAdd` a, y `doAdd` b)
    case c@ComplexPolar(_, _, _) =>
      doAdd(convertToCartesian(c))
  }

  /**
    * Computes the square of a complex number represented in Cartesian form.
    * The result is a new `ComplexCartesian` value obtained by applying the formula:
    * (x∧2 - y∧2, 2xy), where `x` and `y` are the real and imaginary parts respectively.
    *
    * @return a `ComplexCartesian` instance representing the square of the original complex number.
    */
  lazy val square: ComplexCartesian = ComplexCartesian(realPartOfSquare, imagPartOfSquare)

  /**
    * Yields the inverse of this Complex.
    *
    * @return the result of invoking power(-1).
    */
  lazy val invert: Complex =
    conjugate.asInstanceOf[ComplexCartesian] `scale` modulusSquared.getInverse

  /**
    * Calculates the square of the modulus of the complex number represented by this instance.
    * The modulus squared is computed as the sum of the squares of the real and imaginary components.
    *
    * @return the squared modulus of the complex number.
    */
  lazy val modulusSquared: FuzzyNumber =
    imag.doPower(two) `doAdd` real.doPower(two)

  private lazy val realPartOfSquare: FuzzyNumber = x.square `doSubtract` y.square

  private lazy val imagPartOfSquare: FuzzyNumber = x `doMultiply` (y `doMultiply` FuzzyNumber.two)

  /**
    * Method to scale this Cartesian Complex number by a factor.
    *
    * TODO implement for more imaginary representations. (#255)
    *
    * @param x the factor (a Number).
    * @return this scaled by x.
    */
  private def scale(x: FuzzyNumber) = x match {
    case FuzzyNumber.i =>
      make(negate(imag), real)
    case _ =>
      make(real `doMultiply` x, imag `doMultiply` x)
  }

  /**
    * Method to make a BaseComplex from a pair of numbers (treated as the real and imaginary parts of a
    * Cartesian Complex number).
    *
    * @param a the real part.
    * @param b the imaginary part.
    * @return a Complex number, either ComplexCartesian or ComplexPolar
    */
  def make(a: FuzzyNumber, b: FuzzyNumber): BaseComplex =
    ComplexCartesian(a, b)

  /**
    * Method to return this Complex as a RealField, if possible.
    * If this is a RealField number x, return Some(x) otherwise, return None.
    *
    * @return an Option[RealField].
    */
  def asReal: Option[RealField] =
    if (isReal) Some(RealField(x)) else None

  /**
    * Determine the "sign" of this field.
    * For a real-valued quantity (RealField or Number), we try to determine if it is to the right, left, or at the origin.
    * For a complex number, we get the signum of the real part.
    *
    * @return +1 if to the right of the origin, -1 if to the left, 0 if at the origin.
    */
  lazy val signum: Int =
    x.signum

  /**
    * A lazily initialized value representing the absolute value (or modulus) of this Complex number.
    *
    * The `abs` value provides the magnitude of the complex number as a `Numerical`. 
    * It is calculated based on the `modulus` field of the `ComplexCartesian` class.
    * This value is non-negative and represents the distance of the complex number from the origin of the complex plane.
    */
  lazy val abs: Numerical = modulus
}

/**
  * Companion object to ComplexCartesian.
  */
object ComplexCartesian {

  /**
    * Method to create a ComplexCartesian from two Int parameters.
    *
    * @param x the real part.
    * @param y the imaginary part.
    * @return a ComplexCartesian made of up x and y.
    */
  def apply(x: Int, y: Int): ComplexCartesian =
    ComplexCartesian(FuzzyNumber(x), FuzzyNumber(y))

  /**
    * Creates a `ComplexCartesian` instance from the given string representations of the real and imaginary parts.
    *
    * @param x the string representation of the real part of the complex number
    * @param y the string representation of the imaginary part of the complex number
    * @return a `ComplexCartesian` instance with the given real and imaginary parts
    */
  def apply(x: String, y: String): ComplexCartesian =
    ComplexCartesian(FuzzyNumber(x), FuzzyNumber(y))

  /**
    * Method to create a real-valued ComplexCartesian.
    *
    * @param x the real value.
    * @return a ComplexCartesian with values x and 0.
    */
  def apply(x: FuzzyNumber): ComplexCartesian =
    ComplexCartesian(x, 0)

  /**
    * Constructs a complex number from an imaginary part.
    *
    * @param number the imaginary part represented as a Number instance. It must meet specific
    *               criteria (e.g., be associated with SquareRoot and have a negative value).
    *
    * @return a Complex number in Cartesian form with a real part of zero and the provided imaginary part.
    * @note Throws ComplexException if the given number does not satisfy the required logic.
    */
  def fromImaginary(number: FuzzyNumber): Complex = number match {
    case FuzzyNumber(v, SquareRoot, _) if Value.signum(v) < 0 =>
      ComplexCartesian(zero, FuzzyNumber.create(Value.abs(v)))
    case _ =>
      throw ComplexException(s"fromImaginary: logic error for $number")
  }
}

/**
  * Class to represent a family of Complex numbers in polar form.
  * An instance of this class actually represents n different complex numbers.
  *
  * @param r     the real part (the magnitude) of the number(s).
  * @param theta the imaginary part (the angle) of the 0th branch of the number.
  * @param n     the number of "branches" in this set of complex numbers.
  */
case class ComplexPolar(r: FuzzyNumber, theta: FuzzyNumber, n: Int = 1) extends BaseComplex(r, theta) {
  /**
    * Method to determine if this `NumberLike` object is exact.
    * For instance, `Number.pi` is exact, although if you converted it into a `PureNumber`, it would no longer be exact.
    *
    * @return true if this `NumberLike` object is exact in a representation-less context, else false.
    */
  lazy val isExact: Boolean =
    r.isExact && theta.isExact

  require(theta.rep == Radian, "polar theta is not in radians")

  // NOTE a radius of zero is the complex number zero, whatever theta is, and the arithmetic handles
  // it: it is not an error, so it is neither required away nor logged (#256).

  /**
    * Method to determine if this Complex is imaginary-valued (i.e., the point lies on the imaginary axis).
    *
    * @return true if the real part is zero (argument is a multiple of pi/2).
    */
  lazy val isImaginary: Boolean =
    rotate.isReal

  /**
    * Rotate this Complex number by pi/2 counter-clockwise (i.e., multiply by i).
    *
    * @return the value of this * i.
    */
  lazy val rotate: ComplexPolar =
    rotate(FuzzyNumber.piBy2)

  /**
    * Method to determine the modulus of this Complex number.
    *
    * @return the modulus of this Complex.
    */
  lazy val modulus: FuzzyNumber = r

  /**
    *
    * @return a Number (in radians).
    */
  lazy val argument: FuzzyNumber = theta

  /**
    * Computes the square of the modulus (magnitude) of this ComplexPolar instance.
    *
    * @return the squared modulus as a Number.
    */
  lazy val modulusSquared: FuzzyNumber = r `power` two

  /**
    * Computes the square of this ComplexPolar instance by doubling its argument (angle).
    * The operation preserves the modulus while doubling the angle in polar representation.
    *
    * @return a new Field representing the squared value of the ComplexPolar instance.
    */
  lazy val square: Field = copy(r = r `power` 2, theta = theta `doMultiple` 2)

  /**
    * Yields the inverse of this Complex.
    *
    * @return the result of invoking power(-1).
    */
  lazy val invert: Field =
    ComplexPolar(real.getInverse, imag.makeNegative)

  /**
    * Change the sign of this Number.
    */
  def unary_- : Field =
    rotate(FuzzyNumber.pi)

  /**
    * Rotate this Complex number by phi counter-clockwise.
    *
    * @return the value of this, rotated by phi.
    */
  def rotate(phi: FuzzyNumber): ComplexPolar =
    ComplexPolar(real, imag `doAdd` phi)

  /**
    * Computes the natural logarithm of this Field.
    * For a real number x, this is equivalent to the logarithm base e: ln(x).
    * For a complex number, this computes the multivalued complex logarithm.
    *
    * @return the natural logarithm of this Field as a Field.
    */
  lazy val ln: Field =
    r.ln match {
      case RealField(n) =>
        ComplexCartesian(n, theta)
      case _ =>
        throw ComplexException("logic error: ComplexPolar.ln")
    }

  /**
    * Multiplies this ComplexPolar instance with a given Number and returns the result as a Complex.
    * If the given Number is imaginary, the operation involves converting this ComplexPolar to its Cartesian form
    * and applying a rotation. Otherwise, the product is computed in polar form using the magnitude and angle.
    *
    * @param n the Number to multiply with. This can be a real or imaginary number.
    * @return the product as a Complex.
    */
  def numberProduct(n: FuzzyNumber): Complex = {
    // TODO this first option currently works only for i, not for multiples of i. (#255)
    if (n.isImaginary) convertToCartesian(this).rotate
    else make(r `doMultiply` n, theta)
  }

  /**
    * Determines if this ComplexPolar instance is equivalent to zero with at least the given level of confidence.
    *
    * @param confidence the confidence level desired, typically between 0 and 1. Ignored if the instance is already considered zero.
    * @return true if the instance is equivalent to zero with at least the specified confidence level; false otherwise.
    */
  def isProbablyZero(confidence: Double): Boolean =
    r.isProbablyZero(confidence)

  /**
    * Method to determine if this ComplexPolar is zero.
    *
    * @return true if the magnitude of this Field is zero.
    */
  val isZero: Boolean =
    isProbablyZero()

  /**
    * Determines if the magnitude of this Complex field is infinite.
    *
    * @return true if the magnitude of this Complex field is infinite, otherwise false.
    */
  val isInfinite: Boolean =
    r.isInfinite

  /**
    * Normalize a ComplexField based on specific rules of theta modulation and context.
    * - If theta is 0 and n is 1, return the real part of `r`.
    * - If theta is 1 (normalized as Radian) and n is 1, return the negation of the real part of `r`.
    * - Otherwise, return a ComplexPolar representation of the field.
    *
    * @return a Field that represents the normalized form of the Instance.
    */
  lazy val normalize: Field = (r, FuzzyNumber.modulate(theta), n) match {
    case (z, FuzzyNumber(Value(0), Radian, None), 1) =>
      RealField(z)
    case (z, FuzzyNumber(Value(1), Radian, None), 1) =>
      -z
    case (z, t, n) =>
      ComplexPolar(z, t, n)
  }

  /**
    * Action to simplifyAndEvaluate this ComplexPolar and render it as a String,
    * that is to say we eagerly evaluate this ComplexPolar as a String.
    *
    * NOTE that some of these special cases that are handled here should be eliminated by a prior call to normalize.
    *
    * @return a String representing the value of this object.
    */
  lazy val render: String = (r, theta, n) match {
    case (FuzzyNumber.one, FuzzyNumber.zero, 1) => "1"
    case (FuzzyNumber.one, FuzzyNumber.pi, 1) => "-1"
    case (FuzzyNumber.one, FuzzyNumber.minusPi, 1) => "-1"
    // TODO combine these cases that all require rAsString (#254)
    case (_, _, 2) =>
      val rAsString = r.render
      theta.nominalValue match {
        case Value(0) | Value(_, Rational.zero) | Value(_, _, 0.0) =>
          sPlusMinus + rAsString
        case _ =>
          s"${rAsString}$sELatin$sPower${showImaginary(polar = true)}"
      }
    case (_, _, 3) =>
      val rAsString = r.render
      theta.nominalValue match {
        case Value(0) | Value(_, Rational.zero) | Value(_, _, 0.0) =>
          s"{$rAsString, $sPlusMinus${rAsString}$sELatin$sPower${showImaginary(polar = true, 1, 3)}}"
        case _ =>
          s"${rAsString}$sELatin$sPower${showImaginary(polar = true)}"
      }
    // TODO handle the case where n is greater than 2 (#255)
    case _ =>
      val rAsString = r.render
      val w = showImaginary(polar = true)
      if (w == "0") rAsString else s"${rAsString}$sELatin$sPower$w"
  }

  /**
    * Adds this ComplexPolar instance to another Complex.
    * The operation is performed by converting this ComplexPolar instance to its Cartesian representation
    * and then delegating to the `doAdd` method of the Cartesian representation.
    *
    * @param complex the other Complex to be added.
    * @return the result of adding this ComplexPolar to the given Complex.
    */
  def doAdd(complex: Complex): Complex =
    convertToCartesian(this).doAdd(complex)

  /**
    * Multiplies this ComplexPolar instance with another Complex.
    * If the input is of type ComplexPolar, the multiplication is performed
    * in polar form using the magnitude and phase (angle).
    *
    * @param complex the other Complex to multiply with.
    * @return the product as a Complex.
    * @note Throws ComplexException if the given Complex is not a ComplexPolar instance.
    */
  def doMultiply(complex: Complex): Complex = complex match {
    case ComplexPolar(a, b, _) =>
      make(r `doMultiply` a, theta `doAdd` b)
    case _ =>
      throw ComplexException("logic error: ComplexPolar.doMultiply")
  }

  /**
    * Constructs a new ComplexPolar instance using the given parameters.
    *
    * @param a the first parameter, generally representing the modulus (magnitude) of the complex number
    * @param b the second parameter, generally representing the argument (angle) of the complex number in radians
    * @return a BaseComplex instance, represented as a ComplexPolar
    */
  def make(a: FuzzyNumber, b: FuzzyNumber): BaseComplex =
    ComplexPolar(a, b)

  /**
    * Method to return this Field as a RealField, if possible.
    * If this is a RealField number x, return Some(x) otherwise, return None.
    *
    * @return an Option[RealField].
    */
  def asReal: Option[RealField] =
    if (isReal) convertToCartesian(this).asReal else None

  /**
    * Method to determine if this Complex is real-valued (i.e. the point lies on the real axis).
    * TODO fix this properly. We can only really answer this question knowing with branch we're talking about. (#312)
    *
    * @return true if the angle theta is a multiple of pi.
    */
  def isReal: Boolean =
    theta.rep == Radian && Value.maybeInt(theta.nominalValue).isDefined

  /**
    * Determine the "sign" of this field.
    * For a real-valued quantity (RealField or Number), we try to determine if it is to the right, left or at the origin.
    * For a complex number, we get the signum of the real part.
    *
    * @return +1 if to the right of the origin, -1 if to the left, 0 if at the origin.
    */
  def signum: Int =
    convertToCartesian(this).signum

  /**
    * Computes the absolute value (magnitude) of this ComplexPolar instance.
    * The calculation is performed using the Cartesian representation of the complex number.
    * NOTE very arbitrary.
    *
    * @return the absolute value as a Numerical.
    */
  def abs: Numerical = r
}

/**
  * Companion object for the ComplexPolar class.
  * Provides factory methods for creating instances of ComplexPolar with various parameters.
  */
object ComplexPolar {
  /**
    * Creates a ComplexPolar object based on the provided magnitude.
    * If the input number has a root (NthRoot), it calculates using the root and sets a default angle.
    * Otherwise, it uses zero as the angle.
    *
    * @param r a Number representing the magnitude of the ComplexPolar object
    * @return a ComplexPolar object with the specified magnitude and calculated or default angle
    */
  def apply(r: FuzzyNumber): ComplexPolar = r match {
    case FuzzyNumber(_, NthRoot(n), _) =>
      apply(r, FuzzyNumber.zeroR, n)
    case _ =>
      apply(r, FuzzyNumber.zeroR)
  }

  /**
    * Creates a ComplexPolar object from an integer magnitude and a specified angle.
    *
    * @param r     an integer representing the radius (magnitude) of the ComplexPolar object
    * @param theta a Number representing the angle (theta) of the ComplexPolar object
    * @return a ComplexPolar object with the specified magnitude and angle
    */
  def apply(r: Int, theta: FuzzyNumber): ComplexPolar =
    apply(FuzzyNumber(r), theta)

  /**
    * Factory method to create a ComplexPolar instance using the specified magnitude and angle.
    *
    * @param r     the magnitude of the ComplexPolar object, represented as a Number
    * @param theta the angle of the ComplexPolar object, represented as a Number
    * @return a ComplexPolar instance with the specified magnitude and angle, and a default branch count of 1
    */
  def apply(r: FuzzyNumber, theta: FuzzyNumber): ComplexPolar =
    apply(r, theta, 1)

  /**
    * Constructs a ComplexPolar object based on the given magnitude, angle, and root count.
    * Adjusts or modulates the angle as necessary based on its type and value.
    *
    * @param r     the magnitude of the ComplexPolar object, represented as a Number
    * @param theta the angle of the ComplexPolar object, represented as a Number in radians
    * @param n     the root count, specifying the number of branches; typically an integer greater than or equal to 1
    * @return a ComplexPolar object with the specified magnitude, angle (modulated if necessary), and root count
    * @note Throws CoreException if the provided angle does not match the expected format or type
    */
  def apply(r: FuzzyNumber, theta: FuzzyNumber, n: Int): ComplexPolar = theta match {
    case FuzzyNumber(x, Radian, None) if Value.signum(x) == 0 =>
      new ComplexPolar(r, zeroR, n)
    case FuzzyNumber(_, Radian, None) =>
      new ComplexPolar(r, theta.modulate, n)
    case FuzzyNumber(_, Radian, _) =>
      new ComplexPolar(r, theta.modulate, n)
    case _ =>
      throw CoreException(s"no match for $theta")
  }

  /**
    * Creates a ComplexPolar object using the given string representations of the magnitude and angle.
    *
    * @param r a string representing the magnitude of the ComplexPolar object
    * @param i a string representing the angle of the ComplexPolar object
    * @return a ComplexPolar object with the specified magnitude and angle
    */
  def apply(r: String, i: String): ComplexPolar =
    ComplexPolar(FuzzyNumber(r), FuzzyNumber(i))

  /**
    * Method to create a ComplexPolar object with two branches.
    *
    * @param x a Number representing the real part.
    * @return a ComplexPolar of magnitude x, and two points along the x-axis the 0 mid-way between.
    */
  def ±(x: FuzzyNumber): Field =
    ComplexPolar(x, zeroR, 2)
}

/**
  * A case class representing a custom exception type called ComplexException.
  *
  * This exception is initialized with a string message that describes the error.
  *
  * @param str The message associated with this exception.
  */
case class ComplexException(str: String) extends Exception(str)