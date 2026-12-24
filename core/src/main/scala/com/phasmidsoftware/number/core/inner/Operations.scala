/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Modulo
import com.phasmidsoftware.number.core.misc.{FP, MathFunctions}
import com.phasmidsoftware.number.core.misc.FP.*

import scala.util.*

/**
  * Represents an operation in a system. This trait serves as a base for different
  * types of operations that can be implemented. Being sealed, all implementations
  * must be defined in the same file, ensuring exhaustive pattern matching.
  *
  * Use this trait to model behaviors or actions that can be carried out, ensuring
  * type safety and enabling pattern matching on specific operations.
  */
sealed trait Operation

/**
  * Definitions of `MonadicOperation`s.
  * This module relates primarily to operations on `Value`.
  */
sealed trait MonadicOperation extends Operation {
  /**
    * Method to yield a set of functions which can be applied to Int, Rational, or Double values
    * for this MonadicOperation.
    *
    * @return a set of three functions: Int=>Try[Int], Rational=>Try[Rational], Double=>Try[Double].
    */
  val functions: MonadicFunctions

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    *
    * The general formula for a monadic operation is: x * dfByDx(x) / f(x)
    */
  val relativeFuzz: Double => Double

  /**
    * Function to yield the relative curvature of the operation at the input t: t² f''(t) / f(t).
    *
    * This is the second-order counterpart of `relativeFuzz` (t f'(t) / f(t)), and is used by
    * `Fuzziness.monadicFuzziness` for the term that first-order propagation leaves out (#896).
    * Where f'(t) is zero -- sin at π/2, cos at 0, cosh at 0 -- the first-order fuzz is zero too, and
    * the whole spread of f(t ± σ) is the second-order ½ f''(t) σ². Elsewhere the term is negligible.
    *
    * NOTE every operation states this, so that none can be given a silent zero by default.
    */
  val relativeCurvature: Double => Double

  /**
    * Relative precision, as used by Fuzziness.createFuzz.
    * If None, then this operation does not introduce any precision loss.
    *
    * The unit is a binary order of magnitude: `Some(f)` is a relative `Box` fuzz of
    * `Fuzziness.AssumedRelativeUlp * 2^f`, so `Some(0)` is one assumed ULP (a correctly rounded
    * operation), and `Some(3)` is eight, for a library function such as `exp` that is accurate to
    * a few ULPs (#927).
    */
  val fuzz: Option[Int]
}

/**
  * MonadicOperation to negate a Number.
  *
  * NOTE: not valid on NatLog-scaled values.
  */
case object MonadicOperationNegate extends MonadicOperation {
  /**
    * Contains monadic functions for negating numerical values of different types.
    *
    * The `functions` value is a tuple composed of three partially lifted functions:
    * - A function for negating integers, with potential exceptions handled via `Try`.
    * - A function for negating rational numbers, adhering to the Numeric type class's `negate` operation.
    * - A function for negating doubles, also using the `negate` operation from the Numeric type class.
    *
    * Each of the included functions uses the `tryF` helper to lift the respective negation operations
    * into functions that safely handle any potential runtime errors by encapsulating the result in a `Try`.
    */
  val functions: MonadicFunctions = {
    val fInt = tryF[Int, Int](math.negateExact)
    val fRational = tryF[Rational, Rational](summon[Numeric[Rational]].negate)
    val fDouble = tryF[Double, Double](summon[Numeric[Double]].negate)
    (fInt, fRational, fDouble)
  }

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    */
  val relativeFuzz: Double => Double =
    _ => 1

  /**
    * Relative curvature: negation is linear, so f'' is 0.
    */
  val relativeCurvature: Double => Double =
    _ => 0

  /**
    * Relative precision, as used by Fuzziness.createFuzz.
    */
  val fuzz: Option[Int] = None
}

/**
  * MonadicOperation to invert a Number.
  */
case object MonadicOperationInvert extends MonadicOperation {
  /**
    * Tuple of monadic functions used for inverting numbers of various types.
    *
    * This includes:
    * - A function to invert integers, returning `Success(1)` for input `1`, or a failure otherwise.
    * - A lifted function to invert rational numbers, wrapping the inversion operation in a `Try` context.
    * - A function to invert double precision floating-point numbers, computed as the reciprocal of the input.
    */
  val functions: MonadicFunctions = (invertInt, tryF[Rational, Rational](x => x.invert), invertDouble)

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    *
    * For any power that is not 0, the result is simply the power.
    */
  val relativeFuzz: Double => Double =
    _ => -1

  /**
    * Relative curvature: f = 1/t, f'' = 2/t³, so t² f'' / f = 2.
    */
  val relativeCurvature: Double => Double =
    _ => 2

  /**
    * Relative precision, as used by Fuzziness.createFuzz.
    */
  val fuzz: Option[Int] = Some(0)

  /**
    * Attempts to invert an integer.
    * Specifically, for the integer value `1`, it returns `Success(1)`, and for any other value, it returns a `Failure`.
    *
    * @param x the integer to be inverted
    * @return `Success(1)` if the input is `1`, or a `Failure` indicating that the inversion operation is not possible for the given value
    */
  private def invertInt(x: Int): Try[Int] = x match {
    case 1 =>
      Success(1)
    case _ =>
      Failure(OperationsException("can't invert Int"))
  }

  /**
    * A lazy implicit `Fractional[Double]` instance, used for performing fractional operations
    * on double precision floating-point numbers within the context of monadic operations.
    */
  private lazy val xf: Fractional[Double] = summon[Fractional[Double]]

  /**
    * Attempts to compute the inverse of a double-precision floating-point number.
    * The operation is wrapped in a `Try` to handle potential errors,
    * such as division by zero.
    *
    * @param x the double value to be inverted
    * @return a `Success` containing the inverse of the input if the operation is valid,
    *         or a `Failure` if an error occurs (e.g., division by zero)
    */
  private def invertDouble(x: Double): Try[Double] =
    Try(xf.div(xf.one, x))
}

/**
  * MonadicOperation to raise e (Euler's number) to the power of a Number.
  */
case object MonadicOperationExp extends MonadicOperation {
  /**
    * A tuple containing monadic functions for raising Euler's number (e)
    * to the power of a specific numeric type. The tuple includes the following:
    *
    * - A function for exponential computation with integers, which only allows
    * the result for `0` and fails otherwise.
    * - A function for exponential computation with rational numbers, which only
    * allows the result for negative infinity and fails otherwise.
    * - A function for exponential computation with doubles, based on the standard
    * mathematical exponential function.
    */
  val functions: MonadicFunctions = (
      expInt,
      expRat,
      MathFunctions.exp)

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    */
  val relativeFuzz: Double => Double = x => x

  /**
    * Relative curvature: f'' = f = e^t, so t² f'' / f = t².
    */
  val relativeCurvature: Double => Double = x => x * x

  /**
    * Relative precision, as used by Fuzziness.createFuzz.
    */
  // NOTE Math.exp is within one ULP (its Javadoc), which Some(1), 3.2E-16, covers. It was Some(3), 1.28E-15,
  // which marked e scaled to a number with an asterisk at fourteen places where algebra's e has only noise (#906),
  // the overstatement #897 fixed for sin, cos and tan.
  val fuzz: Option[Int] = Some(1)

  /**
    * Computes the exponential of the given integer if the input is `0`.
    * Returns a `Success` with a value of `1` if the input is `0`, otherwise returns a `Failure`.
    *
    * @param x the integer input for which the exponential operation is attempted
    * @return a `Success` containing `1` if the input is `0`, otherwise a `Failure` indicating
    *         that the operation cannot be performed
    */
  private def expInt(x: Int): Try[Int] = x match {
    case 0 =>
      Success(1)
    case _ =>
      Failure(OperationsException("can't exp Int"))
  }

  /**
    * Function to compute the result of raising Euler's number (e) to the power of
    * a rational number. The function handles specific cases:
    *
    * - Returns `Rational.zero` (0) if the input is negative infinity.
    * - Fails for any other rational numbers and provides a relevant failure message.
    *
    * This function operates within a `Try` monad to handle potential failures.
    */
  private lazy val expRat: Rational => Try[Rational] = {
    case r if r.isInfinite && r.signum < 0 =>
      Success(Rational.zero)
    case r =>
      failF("can't do exp Rational=>Rational for non-zero parameter")(r)
  }
}

/**
  * MonadicOperation to yield the natural logarithm of a Number.
  *
  * NOTE named `MonadicOperationLog` until 1.13.0 (#268). Its siblings are named for the operation
  * they perform -- Negate, Invert, Exp, Sin, Sqrt -- and this one performs `ln`, not `log` to an
  * arbitrary base. `MonadicOperationExp` directly above it is its inverse, which makes the pairing
  * plain once the names agree.
  */
case object MonadicOperationLn extends MonadicOperation {
  /**
    * A tuple containing the logarithm computation functions for `Int`, `Rational`, and `Double` types.
    * These functions are used to compute the natural logarithm of the respective inputs,
    * each wrapped in a monadic structure (`Try`).
    */
  val functions: MonadicFunctions = (
      lnInt,
      lnRat,
      MathFunctions.ln)

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    */
  val relativeFuzz: Double => Double =
    x => 1 / math.log(x) // the reciprocal of the natural log of x

  /**
    * Relative curvature: f = ln t, f'' = -1/t², so t² f'' / f = -1 / ln t.
    */
  val relativeCurvature: Double => Double =
    x => -1 / math.log(x)

  /**
    * Relative precision, as used by Fuzziness.createFuzz.
    */
  // NOTE Math.log is within one ULP (its Javadoc): Some(1), as for exp (#906).
  val fuzz: Option[Int] = Some(1)

  /**
    * Computes the natural logarithm of an integer. If the input is `1`, it returns `Success(0)`.
    * For any other input, it returns a `Failure` with a `OperationsException`.
    *
    * @param x the input integer to compute the natural logarithm for
    * @return a `Try[Int]` containing the result of the computation or an error if the input is invalid
    */
  private def lnInt(x: Int): Try[Int] = x match {
    case 1 =>
      Success(0)
    case _ =>
      Failure(OperationsException("can't log Int"))
  }

  /**
    * Computes the natural logarithm of a `Rational` number wrapped in a `Try` monad.
    *
    * - Returns `Success(Rational.infinity.negate)` if the input is `Rational.zero`.
    * - Fails with an exception for other inputs, as logarithm computation for general `Rational` is undefined.
    */
  private lazy val lnRat: Rational => Try[Rational] = {
    case Rational.zero =>
      Success(Rational.infinity.negate)
    case r =>
      failF("can't do log Rational=>Rational for parameter")(r)
  }
}

/**
  * MonadicOperation to calculate the sine of a Number.
  * The number is a factor of pi, i.e. it is in radians.
  *
  * NOTE that this evaluator for sine is not as useful as the evaluator in the Number class.
  * That's because this type of operation does not change the representation.
  *
  * CONSIDER allow Monadic operations to change representation. (#269)
  *
  * See https://en.wikipedia.org/wiki/List_of_trigonometric_identities
  */
case object MonadicOperationSin extends MonadicOperation {

  /**
    * A collection of functions representing monadic operations for sine computation:
    * - `sinInt`: A function to compute sine for Integer values.
    * - `sinRatExact`: A function to compute sine exactly for the Rational values that have one.
    * - `sinDouble`: A function to compute sine for Double values.
    *
    * NOTE until #897 the Rational function went on to `sinRatInexact`, which took sin's Double for an
    * exact Rational: cos(1/7 π), which is sin(9/14 π), was the exact 9009688679024191/10^16. A Rational
    * with no exact sine now fails here, and the Double function is used, which is fuzzy.
    */
  val functions: MonadicFunctions = (sinInt, sinRatExact, sinDouble)

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    *
    * The factor is d(ln sin θ)/d(ln θ) = θ cot θ, at the angle θ = πx: like `sinDouble`, it takes its
    * argument in units of π.
    *
    * NOTE until #890 this was x / tan(x), evaluated at x itself, so at π (held as 1.0) it gave
    * 1/tan(1) = 0.64 where the true factor is π cot π, about -2.6E16. sin(π) then claimed a fuzz
    * about 10^15 times too fine. At 0 the factor is its limit, 1.
    */
  val relativeFuzz: Double => Double = x =>
    if (x == 0) 1.0
    else {
      val theta = x * math.Pi
      theta / math.tan(theta)
    }

  /**
    * Relative curvature at θ = πx, in the same units of π as `relativeFuzz`: f(x) = sin πx, so
    * f'' = -π² sin πx and x² f'' / f = -(πx)² = -θ².
    */
  val relativeCurvature: Double => Double = x => {
    val theta = x * math.Pi
    -theta * theta
  }

  /**
    * Relative precision, as used by Fuzziness.createFuzz.
    */
  val fuzz: Option[Int] = Some(3)

  /**
    * A private value representing a partially lifted function that calculates the sine of an integral angle (in radians).
    *
    * This function considers that for any integral angle (in radians), the sine value is zero.
    * NOTE any integral angle (in radians) results in a zero sine value.
    *
    * @return a Try[Int], where the sine value is always 0.
    */
  private lazy val sinInt: Int => Try[Int] = tryF(_ => 0)

  /**
    * A private tuple containing the BigInt values for two essential constants,
    * specifically `2` and `6`. These constants are used within the context of
    * monadic sine operation calculations.
    */
  private val (two, six) = (BigInt(2), BigInt(6))

  /**
    * NOTE that we declare this as a def so that we can invoke it for negative values.
    * Also NOTE that the modulo 4 and modulo 12 checks aren't necessary if the value has been modulated to -1 to 1.
    *
    * @param x a Rational.
    * @return a Try[Rational].
    */
  private def sinRatExact(x: Rational): Try[Rational] =
    if (x.isNegative)
      sinRatExact(x.negate).map(_.negate)
    else
      (x.n, x.d) match {
        case (n, `two`) if n.isValidInt =>
          n.toInt match {
            case t if t % 4 == 1 =>
              Success(Rational.one)
            case t if t % 4 == 3 =>
              Success(Rational.one.negate)
            case _ =>
              Failure(OperationsException("sine cannot be exact Rational"))
          }
        case (n, `six`) if n.isValidInt =>
          n.toInt match {
            case t if t % 12 == 1 || t % 12 == 5 =>
              Success(Rational.half)
            case t if t % 12 == 7 || t % 12 == 11 =>
              Success(Rational.half.negate)
            case _ =>
              Failure(OperationsException("sine cannot be exact Rational"))
          }
        case _ =>
          Failure(OperationsException("sine cannot be exact Rational"))
      }

  /**
    * Computes the sine of the input value multiplied by π.
    *
    * @param x a Double value representing the input for which the sine is to be calculated.
    * @return a Try[Double] containing the sine of the input, or a Throwable if an error occurs during computation.
    */
  private def sinDouble(x: Double): Try[Double] =
    MathFunctions.sin(x * math.Pi)
}

val MonadicOperationSinh: MonadicOperation =
  MonadicOperationFunc(Math.sinh, Math.cosh, Some(Math.sinh))  // d/dx sinh(x) = cosh(x), d²/dx² = sinh(x)

val MonadicOperationCosh: MonadicOperation =
  MonadicOperationFunc(Math.cosh, Math.sinh, Some(Math.cosh))  // d/dx cosh(x) = sinh(x), d²/dx² = cosh(x)

val MonadicOperationTanh: MonadicOperation =
  MonadicOperationFunc(Math.tanh, x => 1.0 / Math.pow(Math.cosh(x), 2), Some(x => -2 * Math.tanh(x) / Math.pow(Math.cosh(x), 2)))  // d/dx tanh(x) = sech²(x), d²/dx² = -2 tanh(x) sech²(x)

/**
  * The sine of a PureNumber, its argument in radians as a plain number (#897).
  *
  * NOTE unlike `MonadicOperationSin`, which takes its argument in units of π, this calls `Math.sin` on the
  * argument itself. A Double argument is then never divided by π and multiplied back, which rounds; and
  * `Math.sin` is within one ULP of the true value, which `fuzz` (Some(1), 3.2E-16 relative) covers.
  * `MonadicOperationSin` is kept for the exact angles, which are rational multiples of π.
  */
val MonadicOperationSinPure: MonadicOperation =
  MonadicOperationFunc(Math.sin, Math.cos, Some(x => -Math.sin(x)))

/**
  * The cosine of a PureNumber, its argument in radians as a plain number (#897). See `MonadicOperationSinPure`.
  */
val MonadicOperationCosPure: MonadicOperation =
  MonadicOperationFunc(Math.cos, x => -Math.sin(x), Some(x => -Math.cos(x)))

/**
  * The tangent of a PureNumber, its argument in radians as a plain number (#893, #897).
  *
  * NOTE one operation, so that the fuzz of x reaches tan x once, as sec²x σ. Until #893 tan was sin / cos,
  * whose fuzz were combined as if independent, which they are not: they come from the same x.
  */
val MonadicOperationTanPure: MonadicOperation =
  MonadicOperationFunc(Math.tan, x => 1.0 / Math.pow(Math.cos(x), 2), Some(x => 2 * Math.tan(x) / Math.pow(Math.cos(x), 2)))
  
/**
  * MonadicOperation to yield the arctangent of a Number.
  *
  * @param sign an Int which will distinguish between results in the four quadrants.
  */
case class MonadicOperationAtan(xSign: Int, ySign: Int) extends MonadicOperation {

  val functions: MonadicFunctions =
    (failF("atan cannot be Int"), atanRat, atanDouble)

  val relativeFuzz: Double => Double =
    fuzzRatio => fuzzRatio / (1 + math.pow(fuzzRatio, 2))

  /**
    * Relative curvature of the principal branch: f = atan t, f'' = -2t / (1 + t²)², so
    * t² f'' / f = -2t³ / ((1 + t²)² atan t), with the limit 0 at t = 0.
    *
    * NOTE the quadrant offset is not included. It matters only where f' vanishes, which for atan is nowhere.
    */
  val relativeCurvature: Double => Double = t =>
    if (t == 0) 0.0
    else -2 * t * t * t / (math.pow(1 + t * t, 2) * math.atan(t))

  // NOTE Math.atan is within one ULP; the quadrant's π and the division by π are two more roundings, and
  // Some(2), 6.4E-16, covers the three (#906). It was Some(4).
  val fuzz: Option[Int] = Some(2)

  /**
    * Adjusts the given angle encapsulated in a Try[Rational], potentially flipping it and normalizing its value.
    *
    * @param ry   The angle wrapped in a Try[Rational], which may be adjusted.
    * @param flip A Boolean value that determines whether the angle should be flipped (negated).
    * @return A Try[Rational] containing the modulated angle value, or a failure if the input computation fails.
    */
  def modulateAngle(ry: Try[Rational], flip: Boolean): Try[Rational] = {
    ry.map { r =>
      val negated = if (flip) r.negate else r
      // Add π if in quadrant II or III (x < 0)
      if (xSign < 0) Rational.one + negated else negated
    }
  }

  // For exact rational cases - handle special values, then adjust quadrant
  private lazy val atanRat: Rational => Try[Rational] = {
    case Rational.zero => Success(quadrantAdjust(Rational.zero))
    case Rational.one => Success(quadrantAdjust(Rational(1, 4)))
    case Rational.infinity => Success(quadrantAdjust(Rational.half))
    // NOTE y/x is -∞ when x is zero and y is negative; without this case it fell through to atanDouble and came back fuzzy (#357).
    case Rational.negInfinity => Success(quadrantAdjust(Rational.half.negate))
    case _ => Failure(OperationsException("atan cannot be Rational"))
  }

  // For numeric approximation - atan of the ratio, then adjust quadrant
  private def atanDouble(ratioVal: Double): Try[Double] = Try {
    val baseAngle = math.atan(ratioVal) // atan of ratio y/x
    val adjusted = quadrantAdjustDouble(baseAngle)
    adjusted / math.Pi
  }

  // Adjust angle based on quadrant (for Rational)
  private def quadrantAdjust(baseAngle: Rational): Rational = {
    (xSign, ySign) match {
      case (xs, _) if xs > 0 => baseAngle // Quadrants I or IV
      case (xs, ys) if xs < 0 && ys >= 0 => Rational.one + baseAngle // Quadrant II (add π)
      case (xs, ys) if xs < 0 && ys < 0 => baseAngle - Rational.one // Quadrant III (subtract π)
      case _ => baseAngle // x == 0 cases
    }
  }

  // Adjust angle based on quadrant (for Double)
  private def quadrantAdjustDouble(baseAngleRad: Double): Double = {
    (xSign, ySign) match {
      case (xs, _) if xs > 0 => baseAngleRad // Quadrants I or IV
      case (xs, ys) if xs < 0 && ys >= 0 => baseAngleRad + math.Pi // Quadrant II
      case (xs, ys) if xs < 0 && ys < 0 => baseAngleRad - math.Pi // Quadrant III
      case _ => baseAngleRad // x == 0 cases
    }
  }
}

/**
  * This class represents a monadic operation that modulates a numeric input into a specified range
  * using modular arithmetic. It allows defining a flexible boundary behavior, which can either model
  * standard numeric ranges or angular (circular) ranges, with the ability to make the range inclusive.
  *
  * @param min                     the lower bound of the modulation range
  * @param max                     the upper bound of the modulation range
  * @param inclusive               if true, both min and max are valid; if false, max is excluded, unless boundaryBehavior specifies otherwise.
  * @param angularBoundaryBehavior when true, treats the boundary as circular (e.g., for angles),
  *                                otherwise treats it as standard numeric behavior
  */
case class MonadicOperationModulate(min: Int, max: Int, inclusive: Boolean, angularBoundaryBehavior: Boolean) extends MonadicOperation {

  private val intBoundaryBehavior = if (angularBoundaryBehavior) BoundaryBehavior.angle[Int] else BoundaryBehavior.number[Int]
  private val ratBoundaryBehavior = if (angularBoundaryBehavior) BoundaryBehavior.angle[Rational] else BoundaryBehavior.number[Rational]
  private val dblBoundaryBehavior = if (angularBoundaryBehavior) BoundaryBehavior.angle[Double] else BoundaryBehavior.number[Double]

  /**
    * Defines a set of functions for modulating a numeric input to a specified range,
    * leveraging the `modulate` method. Each function within the tuple is wrapped in
    * a `Try` for safe evaluation.
    *
    * The tuple contains:
    * - A modulation function for numeric inputs matching the provided minimum and maximum bounds as integers.
    * - A modulation function for numeric inputs with bounds converted to `Rational`.
    * - Another modulation function for numeric inputs matching the provided integer bounds.
    */
  val functions: MonadicFunctions = (
    tryF(z => modulate(z, min, max, inclusive, intBoundaryBehavior)),
    tryF(z => modulate(z, Rational(min), Rational(max), inclusive, ratBoundaryBehavior)),
    tryF(z => modulate(z, min, max, inclusive, dblBoundaryBehavior))
  )

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    */
  val relativeFuzz: Double => Double = _ => 1

  /**
    * Relative curvature: modulation is a shift, linear on each piece, so f'' is 0.
    */
  val relativeCurvature: Double => Double = _ => 0

  /**
    * Relative precision, as used by Fuzziness.createFuzz.
    */
  val fuzz: Option[Int] = None

  /**
    * Modulates a value into a specified range [min, max] using modular arithmetic.
    * The result ensures the value falls within the inclusive range.
    * Optionally supports circular ranges where `min` wraps to `max`.
    *
    * @param value    the value to modulate
    * @param min      the minimum of the range (always inclusive)
    * @param max      the maximum of the range (inclusive according to `inclusive` parameter)
    * @param inclusive if true, both min and max are valid; if false, max is excluded, unless boundaryBehavior specifies otherwise.
    * @return the modulated value within the range [min, max]
    */
  def modulate[X](value: X, min: X, max: X, inclusive: Boolean, boundaryBehavior: BoundaryBehavior[X])(using Modulo[X]): X =
    Modulo.normalize(value, min, max, inclusive, boundaryBehavior)
}

/**
  * MonadicOperation to yield the square root of a Number.
  *
  * NOTE a CONSIDER asked whether this could be replaced by a power of ½ (#260). Measured, no: the
  * values agree, but the power path (`composeDyadic` with `DyadicOperationPower`) copies the
  * radicand's fuzz unchanged, so √(2 ± 0.1) would be √2 ± 0.1 where this gives a relative 0.025,
  * and an exact √2 would lose its rounding. Other roots now have `MonadicOperationRoot` (#917).
  */
case object MonadicOperationSqrt extends MonadicOperation {
  /**
    * MonadicFunctions instance containing three functions related to square root operations:
    * - `sqrtInt`: Computes the square root of an integer, returned as a Try[Int].
    * - `sqrtRat`: Computes the square root of a rational number, returned as a Try[Rational].
    * - A partially lifted function that computes the square root of a given input using `math.sqrt`, returned as a Try[Double].
    */
  val functions: MonadicFunctions = (sqrtInt, sqrtRat, tryF(x => math.sqrt(x)))

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    *
    * For any power, the result is simply the power.
    */
  val relativeFuzz: Double => Double = _ => 0.5

  /**
    * Relative curvature: f = t^½, f'' = -¼ t^-3/2, so t² f'' / f = -¼.
    */
  val relativeCurvature: Double => Double = _ => -0.25

  /**
    * Relative precision, as used by Fuzziness.createFuzz.
    */
  // NOTE Math.sqrt is correctly rounded (IEEE 754), within half an ULP, which Some(0), 1.6E-16, covers (#906).
  // MonadicOperationRoot keeps Some(3): its pow takes the exponent 1.0 / n, itself rounded.
  val fuzz: Option[Int] = Some(0)

  private lazy val sqrtInt: Int => Try[Int] = // CONSIDER not using squareRoots: there are other ways. (#270)
    x => toTryWithThrowable(Rational.squareRoots.get(x))(OperationsException("Cannot create Int from Double"))

  private lazy val sqrtRat: Rational => Try[Rational] =
    x => FP.toTry(x.root(2))(Failure(OperationsException("Cannot get exact square root")))

}

/**
  * MonadicOperation to yield the nth root of a Number, for n of 2 or more.
  *
  * NOTE until 1.14.0 a cube root (or any root but the square root) was converted to a number as a
  * dyadic power of 1/n, which copied the radicand's fuzz unchanged: ∛(2 ± 0.1) was 1.26 ± 0.1 where
  * it is 1.26 ± 0.021 (#917). As a monadic operation, the fuzz is propagated through the root.
  *
  * @param n the degree of the root.
  */
case class MonadicOperationRoot(n: Int) extends MonadicOperation {
  require(n >= 2, s"MonadicOperationRoot: degree $n must be at least 2")

  /**
    * The exact root of an Int or a Rational, where there is one, and otherwise the root of a Double.
    * An odd root of a negative Double is negative.
    */
  val functions: MonadicFunctions = (rootInt, rootRat, tryF(rootDouble))

  /**
    * DERIVED: f = t^(1/n), so t f'/f = 1/n, and the relative fuzz is the radicand's divided by n.
    */
  val relativeFuzz: Double => Double = _ => 1.0 / n

  /**
    * DERIVED: f'' = (1/n)(1/n - 1) t^(1/n - 2), so t² f'' / f = (1/n)(1/n - 1): -¼ for n = 2, -2/9 for n = 3.
    */
  val relativeCurvature: Double => Double = _ => (1.0 / n) * (1.0 / n - 1)

  /**
    * Relative precision, as used by Fuzziness.createFuzz: the same as `MonadicOperationSqrt`.
    */
  val fuzz: Option[Int] = Some(3)

  private lazy val rootInt: Int => Try[Int] =
    x => FP.toTry(Rational(x).root(n).flatMap(Rational.toIntOption))(Failure(OperationsException(s"Cannot get exact root $n of $x")))

  private lazy val rootRat: Rational => Try[Rational] =
    x => FP.toTry(x.root(n))(Failure(OperationsException(s"Cannot get exact root $n of $x")))

  private lazy val rootDouble: Double => Double = {
    case x if n == 3 => math.cbrt(x)
    case x if x < 0 && n % 2 == 1 => -math.pow(-x, 1.0 / n)
    case x => math.pow(x, 1.0 / n)
  }
}

/**
  * This monadic operation is used to scale a Value by a Rational.
  *
  * NOTE a CONSIDER called this unused (#260), but `GeneralNumber.power` uses it to raise a
  * logarithmic number to a rational power, which scales the logarithm by that power.
  *
  * @param r the scale factor (a Rational).
  */
case class MonadicOperationScale(r: Rational) extends MonadicOperation {

  /**
    * A `MonadicFunctions` value containing a tuple of functions each responsible for scaling a specific numeric type
    * (`Int`, `Rational`, and `Double`) by a given scaling factor `r`.
    *
    * - `fInt`: Defined for scaling `Int` values by `r` when `r` is a whole number. If `r` is not a whole number, an error is returned.
    * - `fRational`: A function for scaling `Rational` values by the given `Rational` `r`.
    * - `fDouble`: A function for scaling `Double` values by the corresponding `Double` representation of `r`.
    */
  val functions: MonadicFunctions = {
    val fInt =
      if (r.isWhole)
        tryF[Int, Int](math.multiplyExact(_, r.toInt))
      else
        failF("can't do scale function Int=>Int")
    val fRational = tryF[Rational, Rational](_ * r)
    val fDouble = tryF[Double, Double](_ * c)
    (fInt, fRational, fDouble)
  }

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    */
  val relativeFuzz: Double => Double = _ => 1

  /**
    * Relative curvature: scaling is linear, so f'' is 0.
    */
  val relativeCurvature: Double => Double = _ => 0

  /**
    * Relative precision, as used by Fuzziness.createFuzz.
    */
  val fuzz: Option[Int] = None

  private lazy val c: Double = r.toDouble
}

/**
  * MonadicOperation to apply a generic function to a Number.
  *
  * @param f        the function.
  * @param dfByDx   its derivative.
  * @param d2fByDx2 its second derivative, if known (#896). If not, the curvature is estimated from `dfByDx`
  *                 by a central difference, which is ample for a fuzz.
  */
case class MonadicOperationFunc(f: Double => Double, dfByDx: Double => Double, d2fByDx2: Option[Double => Double] = None) extends MonadicOperation {
  /**
    * A tuple of monadic functions representing different operations.
    *
    * The tuple contains:
    * - A function that always fails with the message "no apply".
    * - Another function that always fails with the message "no apply".
    * - A lifted version of the function `f`, wrapped to return a `Try` for potential failure handling.
    */
  val functions: MonadicFunctions = (failF("no apply"), failF("no apply"), tryF(f))

  /**
    * Function to yield the relative fuzz of the output Number, given the relative fuzz of the input Number.
    *
    * This is the general formula for a monadic operation. All others derive from this formula.
    */
  val relativeFuzz: Double => Double = x => x * dfByDx(x) / f(x)

  /**
    * Relative curvature, x² f''(x) / f(x) (#896).
    *
    * NOTE without a given second derivative, f'' is the central difference of `dfByDx` with a step of
    * 1E-5 times max(|x|, 1): its truncation error is of order the step squared, and its rounding error
    * about 1E-11 relative, both far below what a fuzz needs.
    */
  val relativeCurvature: Double => Double = x => {
    def centralDifference: Double = {
      val h = 1.0E-5 * math.max(math.abs(x), 1.0)
      (dfByDx(x + h) - dfByDx(x - h)) / (2 * h)
    }
    x * x * d2fByDx2.fold(centralDifference)(_(x)) / f(x)
  }

  /**
    * An integer constant representing a default fuzz value.
    *
    * This value is used in the context of monadic operations
    * to represent a default or fallback fuzziness level.
    */
  val fuzz: Option[Int] = Some(1)
}

/**
  * Trait to define a dyadic operation.
  */
sealed trait DyadicOperation extends Operation {
  /**
    * Represents the dyadic functions associated with the operation.
    */
  val functions: DyadicFunctions

  /**
    * Indicates whether the dyadic operation is performed using absolute values.
    */
  val absolute: Boolean

  /**
    * Relative precision, as used by `Fuzziness.createRoundingFuzz`: the number of bits of
    * imprecision this operation costs beyond the one unit roundoff that IEEE 754 guarantees for
    * a correctly rounded one. If None, then this operation does not introduce any precision loss.
    *
    * NOTE this is NOT the same unit as `MonadicOperation.fuzz`, which counts doublings of
    * `Fuzziness.AssumedRelativeUlp` (1.6E-16). This one counts doublings of `IEEE754.UnitRoundoff` (2^-53),
    * because a dyadic operation is exactly rounded and can say exactly what it costs, where a
    * transcendental function cannot. The factory each member names is the way to tell them
    * apart (#702).
    */
  val fuzz: Option[Int]
}

case object DyadicOperationPlus extends DyadicOperation {
  /**
    * Represents a tuple of functions for performing dyadic operations on various numeric types.
    * Each function is constructed using the `tryF` helper method to provide a safe execution context.
    *
    * The tuple contains:
    * - A function for performing an addition operation on `Int` values with overflow checks.
    * - A function for performing an addition operation on `Rational` values using their `Numeric` instance.
    * - A function for performing an addition operation on `Double` values using their `Numeric` instance.
    */
  val functions: DyadicFunctions = {
    val fInt = tryF[Int, Int, Int](math.addExact)
    val fRational = tryF[Rational, Rational, Rational](summon[Numeric[Rational]].plus)
    val fDouble = tryF[Double, Double, Double](summon[Numeric[Double]].plus)
    (fInt, fRational, fDouble)
  }

  /**
    * Indicates whether the operation is absolute.
    */
  val absolute: Boolean = true

  /**
    * Relative precision, as used by `Fuzziness.createRoundingFuzz`.
    * IEEE 754 requires a sum to be correctly rounded, so it costs exactly one unit roundoff.
    */
  val fuzz: Option[Int] = Some(0)
}

/**
  * Represents the dyadic multiplication operation, where the operation is performed
  * for various numeric types (Int, Rational, Double) using predefined functions.
  *
  * This object provides the implementation of the multiplication operation
  * specific to each numeric type, with safeguards to handle exceptions and ensure
  * safety through `Try`.
  */
case object DyadicOperationTimes extends DyadicOperation {
  /**
    * Defines a tuple of dyadic functions where each function attempts to perform multiplication
    * for a specific numeric type and returns the result wrapped in a Try.
    *
    * - The first function handles multiplication for integers using safe arithmetic.
    * - The second function handles multiplication for Rational numbers using the implicit Numeric instance.
    * - The third function handles multiplication for Double values using the implicit Numeric instance.
    */
  val functions: DyadicFunctions = {
    val fInt = tryF[Int, Int, Int](math.multiplyExact)
    val fRational = tryF[Rational, Rational, Rational](summon[Numeric[Rational]].times)
    val fDouble = tryF[Double, Double, Double](summon[Numeric[Double]].times)
    (fInt, fRational, fDouble)
  }

  /**
    * Indicates whether the operation should treat values in absolute terms.
    * When set to `false`, the operation does not enforce absolute values.
    */
  val absolute: Boolean = false

  /**
    * Relative precision, as used by `Fuzziness.createRoundingFuzz`.
    * IEEE 754 requires a product to be correctly rounded, so it costs exactly one unit roundoff.
    */
  val fuzz: Option[Int] = Some(0)
}

/**
  * Represents a dyadic operation that performs power computations.
  *
  * This operation supports the power function for various numerical types including
  * integers, rational numbers, and double-precision floating-point numbers.
  */
case object DyadicOperationPower extends DyadicOperation {
  /**
    * Defines a collection of dyadic functions supporting power operations for
    * different numerical types.
    *
    * - `powerInt`: An operation that computes the power of integers.
    * - `fRational`: An operation that computes the power of rational numbers.
    * - `fDouble`: An operation that computes the power of double-precision floating-point numbers.
    *
    * Each function handles the corresponding type-specific power calculation, ensuring type safety
    * and proper handling of edge cases such as negative powers or precision limitations.
    */
  val functions: DyadicFunctions = {
    val fRational = (x: Rational, p: Rational) => x.power(p)
    val fDouble = tryF[Double, Double, Double]((x, p) => math.pow(x, p))
    (powerInt, fRational, fDouble)
  }

  /**
    * Indicates whether the operation requires absolute values for computations.
    * In this case, it is set to false, reflecting that the operation does not require
    * absolute value transformations during the power computation.
    */
  val absolute: Boolean = false

  /**
    * Relative precision, as used by `Fuzziness.createRoundingFuzz`.
    * `math.pow` is NOT among the operations IEEE 754 requires to be correctly rounded, and the
    * usual quality claim for a library implementation is within one ULP, i.e. two unit roundoffs.
    */
  val fuzz: Option[Int] = Some(1)

  /**
    * Computes the power of an integer raised to a non-negative integer exponent.
    *
    * The method computes the power `x∧p` where `x` is the base and `p` is the exponent.
    * If the exponent is negative, the operation fails with a `OperationsException`.
    * If the result exceeds the range of type `Int`, the operation fails with
    * a `RationalException` during precision narrowing.
    *
    * @param x the base value as an `Int`
    * @param p the exponent as an `Int`, must be non-negative
    * @return a `Success` containing the result as an `Int` if the computation succeeds,
    *         or a `Failure` with an appropriate exception if the operation fails
    */
  private def powerInt(x: Int, p: Int): Try[Int] =
    if (p >= 0)
      Rational.narrow(BigInt(x).pow(p), Int.MinValue, Int.MaxValue).map(_.toInt)
    else
      Failure(OperationsException("negative power (Int)"))
}


/**
  * Trait for the query functions: three functions, corresponding to the functions for Int, Rational and Double representations.
  */
trait QueryFunctions[T] {
  /**
    * Function that processes an integer input and returns a result of type `T` encapsulated in a `Try`.
    * This function is used for querying data by taking an integer representation.
    */
  val fInt: Int => Try[T]
  /**
    * Function to handle a query that takes a `Rational` input and returns a `Try[T]` as a result.
    */
  val fRat: Rational => Try[T]
  /**
    * Function to process a Double input and return a Try of type T.
    * Part of the query functions that operate on different numeric types.
    */
  val fDouble: Double => Try[T]
}

/**
  * Definitions of QueryOperations.
  */
sealed trait QueryOperation[T] {
  /**
    * Retrieves the `QueryFunctions` instance associated with this operation.
    * The returned `QueryFunctions` provides three functions for processing queries
    * based on different numeric input types: `Int`, `Rational`, and `Double`.
    *
    * @return the `QueryFunctions` instance containing query functions for handling
    *         operations with `Int`, `Rational`, and `Double` inputs.
    */
  def getFunctions: QueryFunctions[T]
}

/**
  * `QueryOperationIsZero` is a specific implementation of the `QueryOperation` trait
  * for operations that check whether a given numeric value is equal to zero.
  *
  * This case object provides functions for `Int`, `Rational`, and `Double` inputs,
  * determining if the numeric value is zero. The results of these functions are
  * encapsulated in a `Try` to capture potential exceptions during the operation.
  *
  * The behavior of the functions is defined as follows:
  * - For `Int`, it checks if the value is equal to 0.
  * - For `Rational`, it checks if the signum of the value is 0.
  * - For `Double`, it checks if the sign is 0 or -0, accounting for floating-point representation.
  *
  * This implementation ensures consistent behavior across different numeric types
  * while providing failure handling through the `Try` wrapper.
  */
case object QueryOperationIsZero extends QueryOperation[Boolean] {
  /**
    * Returns an instance of `BooleanQueryFunctions` containing functions that evaluate
    * whether the given numeric input is zero. These functions are encapsulated in a `Try`
    * to handle potential exceptions gracefully.
    *
    * @return `BooleanQueryFunctions` with three specific functions:
    *         - For `Int`: Checks if the value is equal to 0.
    *         - For `Rational`: Checks if the signum of the value is 0.
    *         - For `Double`: Checks if the sign is 0 or -0, accounting for floating-point representation.
    */
  lazy val getFunctions: BooleanQueryFunctions = new QueryFunctions[Boolean] {
    val fInt: Int => Try[Boolean] = tryF[Int, Boolean](x => x == 0)
    val fRat: Rational => Try[Boolean] = tryF[Rational, Boolean](x => x.signum == 0)
    val fDouble: Double => Try[Boolean] = tryF[Double, Boolean](x => x.sign == 0 || x.sign == -0)
  }
}

/**
  * A query operation that determines whether a given value is infinite.
  * This object extends `QueryOperation[Boolean]` and provides a set of query
  * functions, implemented in `BooleanQueryFunctions`, to handle `Int`,
  * `Rational`, and `Double` input types.
  *
  * Specifically:
  * - For `Int` inputs, this operation always returns `false` since integers
  * cannot be infinite.
  * - For `Rational` inputs, it checks whether the rational number represents
  * infinity.
  * - For `Double` inputs, it checks for positive or negative infinity.
  */
case object QueryOperationIsInfinite extends QueryOperation[Boolean] {
  /**
    * Retrieves a set of query functions that operate on `Int`, `Rational`, and `Double` inputs
    * to produce a `Boolean` result, encapsulated in `BooleanQueryFunctions`.
    *
    * @return a `BooleanQueryFunctions` object containing the functions:
    *         - `fInt`: Always returns `false` for `Int` inputs, as integers cannot be infinite.
    *         - `fRat`: Checks whether a `Rational` input represents infinity.
    *         - `fDouble`: Checks if a `Double` input is positive or negative infinity.
    */
  def getFunctions: BooleanQueryFunctions = new QueryFunctions[Boolean] {
    val fInt: Int => Try[Boolean] = tryF[Int, Boolean](_ => false)
    val fRat: Rational => Try[Boolean] = tryF[Rational, Boolean](x => x.isInfinite)
    val fDouble: Double => Try[Boolean] = tryF[Double, Boolean](x => x == Double.PositiveInfinity || x == Double.NegativeInfinity)
  }
}

/**
  * `QueryOperationSignum` is a concrete implementation of `QueryOperation` for integer results.
  * It provides functionality to compute the signum of a numeric value (positive, negative, or zero) for
  * various numeric types: `Int`, `Rational`, and `Double`.
  *
  * The class defines a set of query functions encapsulated in an `IntQueryFunctions` instance.
  * These functions leverage the `math.signum` operation for `Int` and `Double`, and the
  * `.signum` method for `Rational`, with error handling provided through `Try`.
  *
  * Specifically:
  * - For `Int` inputs, it uses `math.signum` directly.
  * - For `Rational` inputs, it computes the signum using the `signum` method of `Rational`.
  * - For `Double` inputs, it uses `math.signum` and converts the result to an integer.
  */
case object QueryOperationSignum extends QueryOperation[Int] {
  /**
    * Returns a set of query functions that compute the signum of numeric values for `Int`, `Rational`,
    * and `Double` inputs, encapsulated in an `IntQueryFunctions` instance.
    *
    * These functions use the following logic:
    * - `fInt`: Computes the signum of an `Int` value using `math.signum`.
    * - `fRat`: Computes the signum of a `Rational` value using the `signum` method of `Rational`.
    * - `fDouble`: Computes the signum of a `Double` value using `math.signum` and converts the result to an `Int`.
    *
    * Each function captures the result in a `Try` to safely handle potential errors during computation.
    *
    * @return an instance of `IntQueryFunctions` containing the three signum computation functions.
    */
  def getFunctions: IntQueryFunctions = new QueryFunctions[Int] {
    val fInt: Int => Try[Int] = tryF[Int, Int](math.signum)
    val fRat: Rational => Try[Int] = tryF[Rational, Int](_.signum)
    val fDouble: Double => Try[Int] = tryF[Double, Int](math.signum(_).toInt)
  }
}

/**
  * Object providing operations to evaluate dyadic and monadic functions on values,
  * as well as query transformations.
  */
object Operations {

  /**
    * Composes two `Value` instances dyadically, using the provided set of dyadic functions
    * to determine the appropriate composition behavior based on their types.
    *
    * @param value     the first `Value` instance to compose.
    * @param other     the second `Value` instance to compose with the first.
    * @param functions a tuple of dyadic functions (`DyadicFunctions`) which include
    *                  functions for integer, rational, and double types, respectively.
    * @return an `Option[Value]` containing the result of the composition, or `None` if the operation fails.
    */
  def doComposeValueDyadic(value: Value, other: Value)(functions: DyadicFunctions): Option[Value] = {
    val (fInt, fRational, fDouble) = functions

    // NOTE #675. This used to choose the representation from the FIRST operand alone and pull the
    // second down to it, so `Int(3) + Double(2.0)` was computed as `Int(5)` -- `maybeInt` accepts
    // a Double that rounds to itself -- while `Double(2.0) + Int(3)` gave `Double(5.0)`: the same
    // pair in two representations, decided by the order of the operands. It also made the dispatch
    // correct only for as long as every `maybeX` stayed exact, which is how #665 happened.
    // The pair is now computed at the JOIN of the two representations under Int < Rational <
    // Double, starting from the narrowest level both operands reach, and widening only if the
    // operation fails there (an Int overflow, say), as before. A Double is reached only when an
    // operand genuinely is one.
    def isDouble(v: Value): Boolean = v match {
      case Left(Left(_)) => true
      case _ => false
    }

    def compose[X](extract: Value => Option[X], f: (X, X) => Try[X], g: X => Value): Try[Value] =
      (extract(value), extract(other)) match {
        case (Some(x), Some(y)) => f(x, y) map g
        case _ => Failure(OperationsException("doComposeValueDyadic: operands cannot be composed"))
      }

    val asInt: Try[Value] = (value, other) match {
      case (Right(_), Right(_)) => compose(Value.maybeInt, fInt, Value.fromInt)
      case _ => Failure(OperationsException("doComposeValueDyadic: not both Int"))
    }

    def asRational: Try[Value] =
      if (isDouble(value) || isDouble(other)) Failure(OperationsException("doComposeValueDyadic: an operand is a Double"))
      else compose(Value.maybeRational, fRational, Value.fromRational)

    def asDouble: Try[Value] =
      compose(Value.maybeDouble, fDouble, (x: Double) => Value.fromDouble(Some(x)))

    (asInt orElse asRational orElse asDouble).toOption
  }

  /**
    * Evaluate a monadic operator on this, using the various functions passed in.
    * The result is an Option[Value] rather than a Number, as in Number's doComposeMonadic.
    *
    * @param functions the tuple of four conversion functions.
    * @return an Option[Value] which is result of applying the appropriate function to the given value.
    */
  def doTransformValueMonadic(value: Value)(functions: MonadicFunctions): Option[Value] = {
    val (fInt, fRational, fDouble) = functions
    val xToZy0: Option[Double] => Try[Value] = {
      case Some(x) =>
        Try(Value.fromDouble(fDouble(x).toOption))
      case None =>
        Failure(new NoSuchElementException())
    }
    import com.phasmidsoftware.number.core.inner.Converters.*
    val xToZy1: Either[Option[Double], Rational] => Try[Value] = e => tryMap(e)(x => for (r <- fRational(x)) yield Value.fromRational(r), xToZy0)
    tryMap(value)(x => for (i <- fInt(x)) yield Value.fromInt(i), xToZy1).toOption
  }

  /**
    * Executes a query operation on a given `Value` using the provided `QueryFunctions`.
    * The query functions allow processing of the value based on its type (Int, Rational, or Double),
    * returning an optional result of type `T`.
    *
    * @param v         the `Value` to be queried.
    * @param functions an instance of `QueryFunctions[T]`, which provides type-specific functions
    *                  for querying integer, rational, and double values.
    * @return an `Option[T]` containing the result of applying the appropriate query function, or `None` if the query fails.
    */
  def doQuery[T](v: Value, functions: QueryFunctions[T]): Option[T] = {
    val (fInt, fRational, fDouble) = (functions.fInt, functions.fRat, functions.fDouble) // CONSIDER improve this (what's the problem?) (#271)
    val xToZy0: Option[Double] => Try[T] = {
      case Some(n) =>
        fDouble(n)
      case None =>
        Failure(new NoSuchElementException())
    }
    import com.phasmidsoftware.number.core.inner.Converters.*
    val xToZy1: Either[Option[Double], Rational] => Try[T] = y => tryMap(y)(x => fRational(x), xToZy0)
    tryMap(v)(x => fInt(x), xToZy1).toOption
  }
}

case class OperationsException(msg: String) extends Exception(msg)