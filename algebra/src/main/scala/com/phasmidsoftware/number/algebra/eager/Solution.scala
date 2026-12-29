/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps
import com.phasmidsoftware.number.algebra.util.{AlgebraException, LatexRenderer}
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core.inner.{PureNumber, Rational, Representation, Value}
import com.phasmidsoftware.number.core.inner.Notation.sI
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.numerical.*
// NOTE Complex is declared in Complex.scala since 1.16.0 (#1089), so without this the wildcard above would give core's.
import com.phasmidsoftware.number.algebra.eager.Complex
import com.phasmidsoftware.number.{algebra, core}

import scala.annotation.unused
import scala.util.{Failure, Success, Try}

/**
  * A `Complex` that wraps core's `Complex`, whose parts are `FuzzyNumber`s.
  *
  * NOTE until 1.16.0 this was the case class `Complex` itself (#1089). An exact complex value made from
  * algebra's own types is an `ExactComplex`; this is for a value whose parts are fuzzy, or that core
  * computed, such as a polar value or a complex function's result.
  *
  * @see com.phasmidsoftware.number.core.numerical.Complex
  */
case class FuzzyComplex(complex: numerical.Complex)(val maybeName: Option[String] = None) extends Complex {

  /**
    * Determines if the current number is equal to zero.
    *
    * @return true if the number is zero, false otherwise
    */
  def isZero: Boolean = complex.isZero

  /**
    * Determines if the current `Complex` number is both real and of unity magnitude.
    *
    * A `Complex` number is considered to have unity magnitude if its modulus equals one.
    * Additionally, the number must lie on the real axis to satisfy the condition of being real.
    *
    * @return true if the `Complex` number is real and has unity magnitude, false otherwise.
    */
  def isUnity: Boolean = complex.isReal && complex.isUnity

  /**
    * Determines the sign of the Structure value represented by this instance.
    * Returns an integer indicating whether the value is positive, negative, or zero.
    *
    * @return 1 if the value is positive, -1 if the value is negative, and 0 if the value is zero
    */
  def signum: Int = complex.signum

  /**
    * Normalizes the `Complex` instance represented by the current object.
    *
    * This method computes a normalized form of the underlying complex structure,
    * converting it to either a `Complex` or `Eager` representation, depending on the resulting value.
    * If the normalized value is of type `numerical.Complex`, it is converted into a `Complex` instance.
    * Otherwise, if the normalized value is a `Field`, it is wrapped in an `Eager` instance.
    *
    * @return an `Eager` instance that encapsulates the normalized value, either as a `Complex` or another `Eager` representation.
    */
  lazy val normalize: Eager = complex.normalize match {
    case c: numerical.Complex => FuzzyComplex(c)
    case x: Field             => Eager(x)
  }

  /**
    * Multiplies this Complex by a pure number.
    *
    * This method multiplies the internal representation of the Complex number
    * by the specified Rational value, returning a new Solution instance that represents
    * the resulting value.
    *
    * @param factor the Rational by which to multiply the Complex number
    * @return a Complex instance representing the product
    */
  infix def *(factor: Rational): Solution = FuzzyComplex(complex.numberProduct(FuzzyNumber(Value.fromRational(factor), PureNumber, None)))

  /**
    * Computes and returns the complex conjugate of this `Complex`: the other root of its
    * minimal polynomial.
    *
    * @return a new `Solution` instance representing the conjugate of the current instance
    */
  def conjugate: Solution = copy(complex = complex.conjugate)(None)

  /**
    * Method to render this `Valuable` for presentation to the user.
    *
    * @return a String
    */
  // NOTE in the form the plain grammar reads, as 2i, -3i, (1+2i) and (1-i), where core's own notation writes
  // the i before its coefficient, i2 (#1080). A polar value at exactly ±½𝛑 is a multiple of i, so 2·i, which
  // is held as 2e∧i½𝛑, renders as 2i. Any other polar value renders in core's form.
  lazy val render: String = maybeName getOrElse {
    def imaginary(y: FuzzyNumber): String =
      (if y.signum < 0 then "-" else "") + (if y.abs.isUnity then "" else y.abs.render) + sI
    def cartesian(x: FuzzyNumber, y: FuzzyNumber): String =
      if y.isZero then x.render
      else if x.isZero then imaginary(y)
      else s"(${x.render}${if y.signum < 0 then "" else "+"}${imaginary(y)})"
    complex match {
      case ComplexCartesian(x, y) => cartesian(x, y)
      case ComplexPolar(r, theta, 1) if theta == FuzzyNumber.piBy2 => cartesian(FuzzyNumber.zero, r)
      case ComplexPolar(r, theta, 1) if theta == FuzzyNumber.negate(FuzzyNumber.piBy2) => cartesian(FuzzyNumber.zero, FuzzyNumber.negate(r))
      case _ => complex.render
    }
  }

  /**
    * Determines whether this `Valuable` is exact, i.e., has no approximation.
    *
    * CONSIDER it may be possible that there are non-approximatable entities that are not exact either. (#498)
    *
    * The method returns `true` if there is no approximate representation
    * available (i.e., `approximation` is `None`), indicating that the
    * entity is exact. Otherwise, it returns `false`.
    *
    * @return a `Boolean` indicating whether the entity is exact (`true`)
    *         or has an approximation (`false`).
    */
  def isExact: Boolean = complex.isExact

  /**
    * Optionally retrieves a representation associated with this `Valuable` if one exists (this is a Scalar).
    *
    * A `Representation` says how the nominal value is to be interpreted (for example, `PureNumber` or `Radian`).
    * If no such representation exists or is applicable, the result will 
    * be `None`.
    *
    * @return an `Option` containing the `Representation` if available, otherwise `None`.
    */
  def maybeRep(context: Context): Option[Representation] = complex.maybeRep

  /**
    * If this `Solution` can be represented as a `Structure`, return it wrapped in `Some`, otherwise return `None`.
    * TODO implement imaginary cases. (#573)
    *
    * @return an `Option[Structure]`.
    * NOTE: an imaginary number yields `None` until #573 is done; it used to throw (#921).
    */
  def toMonotone: Option[Structure] =
    if complex.isReal
    then complex.asReal flatMap (x => Eager(x).maybeStructure)
    else None

  /**
    * Returns the negation of this `Complex` number.
    *
    * The negation operation inverts both the real and imaginary components
    * of the `Complex` instance. This is equivalent to rotating the complex
    * number by 180 degrees in the complex plane.
    *
    * @return a new `Solution` representing the negated value of this `Complex` instance
    */
  lazy val negate: Solution =
    FuzzyComplex(complex.rotate.rotate)()

  def +(other: Solution): Solution = other match {
    case c: Complex => FuzzyComplex((complex + c.complex).asInstanceOf[numerical.Complex])()
    case _          => throw new UnsupportedOperationException(s"Complex.+(Solution): unexpected input: $this and $other")
  }

  override def eqv(that: Eager): Try[Boolean] = that match {
    case c: Complex => Success(complex.normalize == c.complex.normalize)
    case _          => Failure(AlgebraException(s"Complex.eqv: unexpected input: $this and $that"))
  }

  override def fuzzyEqv(confidence: Double)(that: Eager): Try[Boolean] = that match {
    // NOTE confidence used to be dropped here, so isSame always used its default, oneSigma (#574).
    case c: Complex => Success(complex.isSame(c.complex, confidence))
    case _          => Failure(AlgebraException(s"Complex.fuzzyEqv: unexpected input: $this, $that"))
  }

  /**
    * @return this `Eager`.
    */
  override val fuzzy: Eager = this

  /**
    * Attempts to compute an approximate representation of the current value.
    *
    * This method provides an optional approximation of the value represented by
    * the implementing class. The approximation may account for uncertainties or
    * computational limitations. By default, this method does not force computation
    * of the approximation unless explicitly requested.
    *
    * @param force a boolean flag indicating whether to force computation of
    *              the approximation. If `true`, the method will attempt to
    *              generate an approximation even if such computation
    *              is resource-intensive or not strictly necessary.
    *
    * @return an `Option` containing the approximate value as a `Real` if available,
    *         or `None` if no approximation can be computed.
    */
  def approximation(force: Boolean): Option[eager.Real] =
    FP.whenever(complex.isReal) {
      val modulus: FuzzyNumber = complex.modulus
      Structure.createStructure(modulus.nominalValue, modulus.rep, modulus.fuzz).approximation(force)
    }

  /**
    * @return true if core's value is complex.
    */
  def isComplex: Boolean = complex.isComplex

  /**
    * Rotate this Complex number by pi/2 counter-clockwise (i.e. multiply by i).
    *
    * @return the value of this * i.
    */
  def rotate: Complex = FuzzyComplex(complex.rotate)()

  /**
    * Method to determine what `Representation`, if there is such, this `NumberLike` object is based on.
    *
    * TODO it's more complicated than this! (#232)
    * CONSIDER having a Complex sub-type of Representation. (#232)
    *
    * @return an optional `Representation`.
    */
  def maybeRep: Option[Representation] = complex.maybeRep
}

/**
  * Represents a `Solution`: a value, such as a root of an equation, that is `Eager` and
  * `Negatable[Solution]`, and that may or may not be expressible as a `Structure` (see `toMonotone`).
  *
  * NOTE a `Solution` is not `Branched` and carries no `branch` (#810). `Complex` and `LinearSolution`
  * each declare a `branches` count of their own.
  */
trait Solution extends Eager with Negatable[Solution] {

  /**
    * Computes and returns the conjugate of the current `Solution` instance.
    *
    * The conjugate is the other root of this value's minimal polynomial: the complex
    * conjugate for a `Complex`, the same base with the opposite `coefficient` for a
    * `QuadraticSolution`, and the value itself for a `LinearSolution`, whose polynomial has one root.
    *
    * @return a new `Solution` instance representing the conjugate of the current instance
    */
  def conjugate: Solution

  /**
    * If this `Solution` can be represented as a `Structure`, return it wrapped in `Some`, otherwise return `None`.
    *
    * @return an `Option[Structure]`.
    */
  def toMonotone: Option[Structure]

  /**
    * Adds another `Solution` instance to the current instance, combining their effects or values
    * based on the implementation of the `+` operation in the `Solution` trait.
    *
    * CONSIDER this should be defined in `CanAdd[Solution]` rather than `Solution`. (#575)
    * Maybe we could achieve that by defining `Can` as a subtype of `Eager`, rather than of `Structure`.
    *
    * @param other the `Solution` instance to add to the current instance
    * @return a new `Solution` instance representing the result of the addition
    */
  def +(other: Solution): Solution

  /**
    * Multiplies this `Solution` by a pure number, yielding a new `Solution`.
    *
    * NOTE: this was `scale(Rational)` until #525/#528/#576, which asked in three places
    * whether a `Solution` needed both that and `*`. It did not. The distinction worth
    * drawing is between multiplying by a pure number and multiplying two members of an
    * algebra together, and the codebase draws it by the ARGUMENT type rather than by the
    * method name: compare `*(other: Solution)` below. `scale` was a second spelling of the
    * first of those, and on `QuadraticSolution` it was literally `def scale(r) = *(r)`,
    * while on `LinearSolution` it was a second copy of the same body. See also #569, which
    * settled the same question for `Scalar`.
    *
    * @param factor the `Rational` by which to multiply this `Solution`
    * @return a new `Solution` representing the product
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the
    *       operation is not supported for this implementation.
    */
  infix def *(factor: Rational): Solution
}

/**
  * Object containing functionality related to `Solution`, including mathematical computations
  * and rendering solutions as LaTeX.
  */
object Solution {

  /**
    * Computes the quadratic offset coefficient for a given index within a cyclic structure.
    *
    * The method maps the index `k` within the range {0, 1, ..., n-1} to an odd position
    * in a `2n`-cycle and calculates a corresponding rational coefficient.
    *
    * @param k the index to map, where `k` is an integer in the range {0, 1, ..., n-1}
    * @param n the total number of branches in the cycle, representing the size of the range
    * @return the quadratic offset coefficient as a `Rational` value
    */
  def quadraticOffsetCoefficient(k: Int, @unused n: Int): Int = if (k == 0) 1 else -1
  // NOTE that I wanted to use something like below but that doesn't actually give the right answers.
//  {
// Map k ∈ {0, 1, ..., n-1} to odd positions in 2n cycle
//    val position = 2 * k + 1  // gives {1, 3, 5, ..., 2n-1}
//    Rational(position, 2 * n) - 1 // gives {-1/2, +1/2, ...}
//  }

  /**
    * LatexRenderer for Solution (general case).
    *
    * Attempts to render based on the concrete type.
    */
  implicit val solutionLatexRenderer: LatexRenderer[Solution] = LatexRenderer.instance {
    case c: Complex   => c.toLatex
    case a: Algebraic => a.toLatex
    case s            => s.render // Fallback to render method
  }

}

/**
  * Companion object for `FuzzyComplex`.
  */
object FuzzyComplex {
  /**
    * Constructs a new `FuzzyComplex` from a given `numerical.Complex`.
    *
    * @param x the core value.
    * @return a new `FuzzyComplex`.
    */
  def apply(x: numerical.Complex): FuzzyComplex = new FuzzyComplex(x)()
}
