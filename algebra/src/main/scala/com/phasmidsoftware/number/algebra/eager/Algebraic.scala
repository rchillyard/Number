/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import cats.implicits.catsSyntaxEq
import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager.RationalNumber.rationalLatexRenderer
import com.phasmidsoftware.number.algebra.util.LatexRenderer.{LatexRendererOps, latexCdot, latexPhi, latexPsi}
import com.phasmidsoftware.number.algebra.util.{AlgebraException, LatexRenderer}
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core
import com.phasmidsoftware.number.core.inner.Operations.doComposeValueDyadic
import com.phasmidsoftware.number.core.inner.Value.fromRational
import com.phasmidsoftware.number.core.inner.Notation.{sMiddleDot, sPhi, sPsi}
import com.phasmidsoftware.number.core.inner.{Composite, DyadicOperationPlus, PureNumber, Rational, Representation}
import com.phasmidsoftware.number.core.numerical
import org.slf4j.{Logger, LoggerFactory}

import scala.math.Fractional.Implicits.infixFractionalOps
import scala.util.{Failure, Success, Try}
import scala.language.implicitConversions

/**
  * Trait to model the behavior of a solution to an equation.
  * All such solutions are exact.
  * Typically, however, such solutions cannot be represented exactly as pure numbers.
  * The four parameters of a Algebraic are: base, offset, coefficient, and representation.
  * Solutions are subject to various operations such as addition, scaling, and number conversions.
  * Extends the `NumberLike` trait, inheriting behavior common to number-like entities.
  *
  * CONSIDER why is there so much dependence on the core module here? We shouldn't need that at all! (#521)
  */
sealed trait Algebraic extends Solution with Unitary with Scalable[Algebraic] {
  /**
    * Retrieves the base value of the solution.
    *
    * @return the base value of type Value
    */
  def base: Structure

  // NOTE offset and coefficient were declared here until 1.14.0, which made LinearSolution define them
  // as constants (#526). They describe a quadratic's surd term, so only QuadraticSolution has them.

  /**
    * Determines whether the solution is a pure number, that is, one with no representation
    * such as a root or an angle.
    *
    * @return true if the solution is a pure number, false otherwise
    */
  def isPureNumber: Boolean

  /**
    * Adds a `Rational` value to the current solution and returns a new `Algebraic` as the result.
    *
    * @param addend the `Rational` value to be added to the current solution
    * @return a new `Algebraic` instance representing the sum of the current solution and the given `addend`
    */
  def add(addend: Rational): Algebraic

  /**
    * Method to determine if this NumberLike object is exact.
    * For instance, Number.pi is exact, although if you converted it into a PureNumber, it would no longer be exact.
    *
    * @return true if this NumberLike object is exact in the context of No representation, else false.
    */
  def isExact: Boolean = true

  /**
    * Multiplies this `Algebraic` by another `Algebraic` and returns the result.
    *
    * @param other the other `Algebraic` to be multiplied with this
    * @return a new `Algebraic` resulting from the multiplication
    */
  def *(other: Algebraic): Algebraic

  /**
    * Performs a fuzzy equivalence comparison between the current solution and another solution.
    * The comparison allows for a degree of tolerance specified by the parameter `p`.
    *
    * @param confidence the tolerance level for the fuzzy equivalence comparison; smaller values impose stricter equality conditions
    * @param that the other solution to compare against, which must be of type `Eager`
    * @return a `Try[Boolean]` indicating whether the two solutions are approximately equivalent
    *         within the specified tolerance, or an error if the comparison cannot be performed
    */
  override def fuzzyEqv(confidence: Double)(that: Eager): Try[Boolean] = (this, that) match {
    case (a: LinearSolution, b: LinearSolution) =>
      a.value.fuzzyEqv(confidence)(b.value)
    case (a: QuadraticSolution, b: QuadraticSolution) =>
      if (a.coefficient != b.coefficient)
        Success(false)
      else
        for
          baseEq <- a.base.fuzzyEqv(confidence)(b.base)
          offsetEq <- a.offset.fuzzyEqv(confidence)(b.offset)
        yield baseEq && offsetEq
    case _ =>
      super.fuzzyEqv(confidence)(that)
  }
}

/**
  * Represents a mathematical solution, which can be either linear or quadratic in nature.
  * This object provides factory methods for creating instances of `Algebraic`.
  */
object Algebraic {
  /**
    * Creates an `Algebraic` from a given `Rational` value.
    *
    * @param r the rational value used to construct the solution
    * @return an `Algebraic` instance constructed from the given rational value
    */
  def apply(r: Rational): Algebraic =
    LinearSolution(RationalNumber(r))

  /**
    * Constructs an `Algebraic` based on the provided `base` and `offset` monotone values
    * and a specified `coefficient` for the offset. If the `offset` is zero, a `LinearSolution`
    * is returned; otherwise, a `QuadraticSolution` is returned.
    *
    * @param base   the base monotone component of the solution
    * @param offset the offset monotone component used to determine whether the solution
    *               is linear or quadratic
    *
    * @param coefficient an integer used in cases where a quadratic solution is required
    * @return an `Algebraic` instance, which is either a `LinearSolution` or a `QuadraticSolution`
    */
  def apply(base: Structure, offset: Structure, coefficient: Int): Algebraic =
    if offset.isZero
    then LinearSolution(base)
    else QuadraticSolution(base, offset, coefficient, false)

  given DyadicOperator[Algebraic] = new DyadicOperator[Algebraic] {
    def op[B <: Algebraic, Z](f: (Algebraic, B) => Try[Z])(x: Algebraic, y: B): Try[Z] =
      f(x, y)
  }

  given Eq[Algebraic] = Eq.instance {
    (x, y) =>
      summon[DyadicOperator[Algebraic]].op((x: Eager, y: Eager) => x.eqv(y))(x, y).getOrElse(false)
  }

  given FuzzyEq[Algebraic] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || x.fuzzyEqv(p)(y).getOrElse(false)
  }

  /**
    * LatexRenderer for Algebraic (general case).
    *
    * Attempts to render based on the concrete type.
    */
  implicit val algebraicLatexRenderer: LatexRenderer[Algebraic] = LatexRenderer.instance {
    case q: QuadraticSolution => q.toLatex
    case l: LinearSolution => l.toLatex
  }
}

/**
  * Represents a root of a monic quadratic x&#94;2 + px + q = 0, with rational p and q.
  *
  * The value is `base + coefficient * offset` when `imaginary` is false, and
  * `base + coefficient * i * offset` when it is true. By the quadratic formula the root is
  * -p/2 ± √(p&#94;2/4 - q), so `base` is -p/2, `offset` is the square root, and `coefficient`
  * picks the branch.
  *
  * What each part can be:
  *
  *  - `base` is an exact rational number, a `RationalNumber` or a `WholeNumber`. The type
  *    is `Structure`, but `add` and `*` match only an `eager.Number` base, and an inexact
  *    base under an exact surd is not an algebraic number (#805).
  *  - `offset` takes one of three forms:
  *    1. a surd, `InversePower(2, r)` with r a positive rational that is not a perfect
  *       square, such as √(5/4) in `QuadraticSolution.phi`;
  *    2. a rational number, when the radicand is a perfect square. `QuadraticSolution.squareRoot`
  *       reduces √(1/4) to 1/2, so x&#94;2 - 3x + 2 = 0 gives the roots 3/2 ± 1/2 (#914);
  *    3. zero, for a repeated root, or once arithmetic has cancelled the surd.
  *
  *    The offset is never negative. An `InversePower` is a principal root, so the sign is
  *    carried by `coefficient`, never by the offset (#655). When `imaginary` is true, the offset
  *    is the magnitude of the imaginary part, and is again a surd, a rational or zero.
  *  - `coefficient` is +1 or -1 for the two branches, or 0 when the offset has been
  *    cancelled. Any `Int` is accepted and rendered as a multiplier, but arithmetic produces
  *    only these three.
  *  - `imaginary` is true for the roots of a negative discriminant. `QuadraticEquation.solve`
  *    returns those as `Complex`, so only direct construction makes an imaginary instance.
  *
  * The companion's `apply` normalizes `base` and `offset`. When both reduce to a `Scalar` it
  * keeps the reduced forms, so a surd whose radicand is a perfect square becomes a rational.
  * The case-class constructor stores them as given.
  *
  * @constructor Creates a new instance of QuadraticSolution, storing `base` and `offset` as given.
  * @param base        the rational part, -p/2.
  * @param offset      the square-root part: a surd, a rational, or zero; never negative.
  * @param coefficient the sign of the offset term: +1 or -1, or 0 when it has been cancelled.
  * @param imaginary   true if the offset term is imaginary.
  * @param maybeName   an optional name used for rendering, such as φ.
  */
case class QuadraticSolution(base: Structure, offset: Structure, coefficient: Int, imaginary: Boolean = false)(val maybeName: Option[String] = None) extends Algebraic {

  /**
    * Normalizes this `Valuable` to its simplest equivalent form.
    * This may change the type (e.g., RationalNumber → WholeNumber, Complex(5,0) → WholeNumber(5)).
    *
    * For Expression types, this will attempt to simplify and materialize if the result is exact.
    * For Eager types, this will reduce to the simplest type representation.
    *
    * @return the simplest `Valuable` representation of this value
    */
  lazy val normalize: Eager = (base.normalize, offset.normalize) match {
    // NOTE every case below this one reads the offset term as real. Until 1.14.0 an imaginary
    // solution fell into them too, so `0 + i·1` normalized to the real 1 (#915). It reduces only
    // when its offset term vanishes; otherwise it has no simpler form here.
    // NOTE an imaginary value that is exact is an ExactComplex, whether it is held with the imaginary flag or with a
    // negative radicand in its offset: 1 + √-3 is 1 + i√3 (#1089). Until 1.16.0 it stayed a QuadraticSolution.
    case (x, y) if imaginary =>
      if (y.isZero || coefficient == 0) x else ExactComplex.lift(this).map(_.normalize).getOrElse(this)
    case _ if ExactComplex.NotReal.unapply(this).isDefined =>
      ExactComplex.lift(this).map(_.normalize).getOrElse(this)
    case (x: eager.Number, y: eager.Number) =>
      x.add(y * coefficient).getOrElse(this)
    // NOTE the sign is applied by negating, not by scaling (#655). `Scalable.*` on an
    // `InversePower` scales the radicand by factor^n, so for a square root a negative factor
    // cancels with itself: `√5 * -1` is `√5`. An InversePower is a principal root and cannot be
    // negative, so only the magnitude may be folded in.
    case (x: Structure, y: Scalar) if x.isZero =>
      val magnitude: Scalar = y * Rational(math.abs(coefficient))
      if (coefficient < 0) magnitude.negate else magnitude
    case (x, y: Structure) if y.isZero =>
      x
    // NOTE this used to return `y` bare, dropping the coefficient entirely (#655), so
    // `QuadraticSolution(0, √5, -1)` normalized to `√5`. Only a coefficient of 1 can be dropped.
    // A negative one cannot be pushed into the offset either: an `InversePower` is a principal
    // root, its `negate` throws, and `Scalable.*` would square the sign away. So `-√5` has no
    // monotone form and this stays a QuadraticSolution, which is what `this` says. See #523.
    case (x: Structure, y: Structure) if x.isZero =>
      if coefficient == 1 then y else this
    case _ =>
      this
  }

  /**
    * If this `Solution` can be represented as a `Structure`, return it wrapped in `Some`, otherwise return `None`.
    *
    * @return an `Option[Structure]`.
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the conversion is not supported.
    */
  def toMonotone: Option[Structure] = (base, offset) match {
    case (b, o) if o.isZero => Some(b)
    // NOTE the coefficient used to be dropped here (#655), so `QuadraticSolution(0, √5, -1)`
    // came back as `√5`. Only a coefficient of 1 may be dropped; anything else cannot be folded
    // into a principal root without losing it, so there is no monotone form. See #523.
    // NOTE an imaginary offset is not a real Structure, so it cannot be returned as one (#915).
    case (b, o) if b.isZero && coefficient == 1 && !imaginary => Some(o)
    // NOTE this threw "not yet implemented" until 1.14.0 (#914): a pure-number offset can be added in.
    case _ if isPureNumber => realSum.flatMap(_.maybeStructure)
    case _ => None
  }

  /**
    * Method to render this NumberLike in a presentable manner.
    * CONSIDER improve this in the event that offset itself is negative (as opposed to imaginary). (#523)
    * However, that scenario is unlikely, I believe.
    *
    * @return a String
    */
  lazy val render: String = maybeName getOrElse (this match {
    // NOTE the second disjunct used to be simply `base.isZero`, but `normalize` no longer
    // reduces a zero-base solution whose coefficient is not 1 (it would have to drop the
    // coefficient to do so, which is #655), so it returns `this` and we would recurse forever.
    // Such a solution has a case of its own below, rendering as e.g. `-√5`.
    case q@QuadraticSolution(base, offset, c, false) if offset.isZero || (base.isZero && c == 1) =>
      q.normalize.render
    case QuadraticSolution(base, _, 0, _) =>
      base.render
    // NOTE a zero base is not shown, as in the LaTeX: -√¾ rendered as "(0 - √¾)", the value of cos(5𝛑/6) (#1070).
    case QuadraticSolution(base, offset, coefficient, false) if base.isZero =>
      val sign = if coefficient < 0 then "-" else ""
      val magnitude = math.abs(coefficient)
      val factor = if magnitude == 1 then "" else s"$magnitude$sMiddleDot"
      s"$sign$factor${offset.render}"
    case QuadraticSolution(base, offset, coefficient, false) =>
      s"(${base.render} ${QuadraticSolution.renderTerm(offset, coefficient)})"
    case QuadraticSolution(base, offset, coefficient, true) =>
      s"Complex quadratic solution: ${base.render} ${QuadraticSolution.renderTerm(offset, coefficient)}"
  })

  /**
    * Computes the conjugate of the current quadratic solution.
    *
    * The conjugate is calculated by inverting the coefficient of the solution,
    * effectively toggling between the two branches of the quadratic equation.
    *
    * @return a new QuadraticSolution instance representing the conjugate of the current solution
    */
  def conjugate: QuadraticSolution =
    copy(coefficient = -coefficient)(None)

  /**
    * The reciprocal of a real quadratic value, exactly: 1/(b + n√p) is the conjugate over the norm,
    * (b - n√p)/(b² - p). So 1/𝛗 is 𝛗 - 1, however 𝛗 arrived (#1091).
    *
    * @return the reciprocal, if this is a real quadratic value with an exact, rational base and a
    *         surd as its offset, and a non-zero norm; otherwise `None`.
    */
  def reciprocal: Option[Algebraic] = this match
    case QuadraticSolution(b: eager.Number, InversePower(2, p), _, false) if b.isExact && p.isExact =>
      for
        norm <- Try(b * b - p).toOption.collect { case e: ExactNumber if !e.isZero => e.toRational }
        result <- Try(conjugate * norm.invert).toOption
      yield result
    case _ =>
      None

  /**
    * Negates the current quadratic solution by applying a negation
    * operation to its `offset` component and then computing the conjugate.
    *
    * The negation is accomplished by using the `Value.negate` function on
    * the solution's `offset`, and the resulting solution's conjugate
    * is returned as a new instance of `QuadraticSolution`.
    *
    * NOTE a base that is not a `Scalar` (an `InversePower` or an `Exponential`) has no negation of its
    * own kind, so its `Real` approximation is negated instead: -(√2 + 1) is -1.4142135623730951≈ - 1, the
    * right value, fuzzy in the base. Until 1.15.0 the base's own `negate` threw for it, and in 1.15.0 this
    * method did (#1011). The base is -p/2 by the quadratic formula, so it is a `Scalar` wherever the
    * library builds one; only `Algebraic.apply` and the constructor can give it another kind of base.
    *
    * @return a new QuadraticSolution instance that represents the negation and conjugation
    *         of the current quadratic solution
    */
  lazy val negate: QuadraticSolution = base match {
    case b: Scalar =>
      copy(base = b.negate)(None).conjugate
    case b =>
      b.approximation(force = true) match {
        case Some(r) =>
          copy(base = r.negate)(None).conjugate
        case None =>
          throw AlgebraException(s"QuadraticSolution.negate: the base $b has no Real approximation to negate (#1011)")
      }
  }

  /**
    * Checks if the solution represented by this instance is equivalent to zero.
    *
    * NOTE until 1.14.0 this was `base.isZero && isPureNumber`, and `isPureNumber` is also true for an
    * offset that is itself a pure number, so `0 + 3` was zero (#914).
    *
    * @return true if `base + coefficient * offset` is zero, otherwise false.
    */
  lazy val isZero: Boolean =
    if (offsetVanishes) base.isZero else realSum.exists(_.isZero)

  /**
    * Determines the representation associated with this solution based on certain conditions.
    * If the solution is a pure number, it returns `Some(PureNumber)`.
    * If the base value of the solution is zero, it returns `Some(representation)`.
    * Otherwise, it returns `None`.
    *
    * CONSIDER invoke `normalize` and then apply `maybeRep` to the result. (#522)
    *
    * @return an `Option` of type `Representation`, where `Some` may contain the representation
    *         depending on the conditions, or `None` if no representation is applicable
    */
  def maybeRep(context: Context): Option[Representation] =
    (base, offset) match {
      case (x, y) if x.isZero && y.isZero =>
        Some(PureNumber)
      case (x, y) if y.isZero =>
        x.maybeRep(context)
      // NOTE until 1.14.0 an imaginary offset took its representation from this case, so `i·√2`
      // was described as a real square root (#915).
      case (x, y) if x.isZero && !imaginary =>
        y.maybeRep(context)
      // NOTE until 1.14.0 a rational root such as 2 - 1 fell through to Composite (#915).
      case _ if realSum.isDefined =>
        realSum.flatMap(_.maybeRep(context))
      case _ =>
        Some(Composite)
    }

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
  def approximation(force: Boolean): Option[Real] =
    FP.whenever(!isExact || !offset.isZero || force)(
      for
        x <- base.convert(Real.one)
        y <- offset.convert(Real.one)
        z <- (y * coefficient).convert(Real.one)
      yield x + z
    )

  /**
    * Adds a `Rational` value to the current solution and returns a new `Algebraic` as the result.
    * NOTE this only affects the `base` of this `Algebraic`.
    *
    * @param addend the `Rational` value to be added to the current solution
    * @return a new `Algebraic` instance representing the sum of the current solution and the given `addend`
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the addition with the specified solution is unsupported or leads to an error
    */
  def add(addend: Rational): Algebraic = {
    val zo: Option[Structure] = for
      case numerical.RealField(n) <- Eager.valuableToMaybeField(base) if n.rep == PureNumber
      value <- doComposeValueDyadic(n.nominalValue, fromRational(addend))(DyadicOperationPlus.functions)
      field = numerical.RealField(numerical.FuzzyNumber(value, PureNumber, None))
      case m: Structure <- Some(Eager(field))
    yield m
    FP.recover(zo.map(z => copy(base = z)(None)))(AlgebraException(s"QuadraticSolution: add($addend) not supported"))
  }

  /**
    * Adds the specified solution to this quadratic solution, producing a new solution as a result.
    *
    * This method supports the addition of solutions of type `Algebraic`. If the provided solution
    * is of an unsupported type, an `AlgebraException` is thrown. When the solution is an instance
    * of `Algebraic`, the addition is attempted using the `add` method, and any potential errors
    * are recovered into an exception.
    *
    * @param other the solution to be added to this quadratic solution
    * @return a new `Solution` representing the sum of this quadratic solution and the specified solution
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the addition with the specified solution is unsupported or leads to an error.
    *       `add(Eager)` is the form that returns a `Failure` instead (#945).
    */
  def +(other: Solution): Solution = other match
    case algebraic: Algebraic =>
      add(algebraic).getOrElse(throw AlgebraException(s"QuadraticSolution: +($other) not supported"))
    case _ =>
      throw AlgebraException(s"QuadraticSolution: +($other) not supported")

  /**
    * Adds the specified solution to the current solution and returns an optional new solution
    * that represents the result of the addition. The addition occurs only when
    * the `offset`, `representation`, and `negative` properties of both solutions match the
    * specified conditions.
    *
    * CONSIDER rewriting this method in the style of its cousins. (#524)
    *
    * @param solution the solution to be added to the current solution
    * @return an Option containing the resulting solution after the addition if the conditions are met, or None otherwise
    */
  override def add(solution: Eager): Try[Algebraic] = (this, solution) match {
    // NOTE special case where we add two different branches of the same pair of solutions, so
    // that the surd parts cancel and the result is rational.
    //
    // NOTE the `cx + cy == 0` guard is load-bearing and was missing until 1.12.0 (#655). The body
    // discards the offset, which is only sound when the two coefficients cancel; without the
    // guard this case also caught sums where they reinforce, and threw the surd away. The visible
    // symptom was that `Root.phi - Root.psi` came out as 0 rather than √5, because negating a
    // root conjugates it, so phi and -psi are two solutions with the SAME offset and the SAME
    // coefficient, and 1 + 1 = 2 was written into a QuadraticSolution whose offset had just been
    // set to zero. That is also why `Fibonacci` could not be made to work by Binet's formula:
    // its denominator is exactly phi - psi. The old body passed `cx + cy` as the coefficient
    // while zeroing the offset, which multiplied it by nothing; with the guard it is 0 either
    // way, so it is written as 0. Sums that reinforce now fall through to the InversePower case
    // below, which folds `nx + ny` into the offset instead of discarding it.
    case (QuadraticSolution(bx: eager.Number, ox, cx, ix), QuadraticSolution(by: eager.Number, oy, cy, iy)) if ox === oy && ix == iy && cx + cy == 0 =>
      Success(QuadraticSolution(bx + by, eager.Number.zero, 0, ix)(None))
    case (QuadraticSolution(bx: eager.Number, ox: Scalar, nx, ix), QuadraticSolution(by: eager.Number, oy: Scalar, ny, iy)) if ix == iy =>
      val basePart: eager.Number = bx + by
      val qx = ox * Rational(nx)
      val qy = oy * Rational(ny)
      (qx, qy) match {
        case (q: RationalNumber, r: RationalNumber) if q.isZero && r.isZero =>
          Success(QuadraticSolution(basePart, q + r, 1, ix)(None))
        case _ =>
          Failure(AlgebraException(s"QuadraticSolution.add($solution)"))
      }
    // NOTE the surds reinforce rather than cancel, so the multiplier folds into the offset.
    //
    // NOTE two things here were wrong until 1.12.0 (#655), and neither had been noticed because
    // the case above used to swallow every pair this one can see, making this unreachable.
    //
    // First, the SIGN. `InversePower.*(factor)` scales the radicand by factor^n, so for a square
    // root a negative factor cancels with itself and `√1.25 * -2` returns `√5`, not `-√5`. An
    // InversePower is a principal root and cannot be negative, so the sign has to be carried by
    // the coefficient. Only the magnitude is folded in. Without this, `Root.psi - Root.phi` came
    // out as `+√5`.
    //
    // Second, the COEFFICIENT. It used to be written as 0, having folded the multiplier into the
    // offset; but the rest of this class reads a QuadraticSolution as `base + coefficient *
    // offset`, so a coefficient of 0 discards the offset again at evaluation time. The symbolic
    // answer looked right while every numeric one was the base alone. It is now the sign, which
    // is ±1, and the magnitude is in the offset.
    case (QuadraticSolution(bx: eager.Number, ox: InversePower, nx, ix), QuadraticSolution(by: eager.Number, oy: InversePower, ny, iy)) if ox == oy && ix == iy =>
      val basePart: eager.Number = bx + by
      val n = nx + ny
      if (n == 0)
        Success(QuadraticSolution(basePart, eager.Number.zero, 0, ix)(None))
      else {
        val offsetPart: InversePower = ox.*(Rational(math.abs(n)))
        Success(QuadraticSolution(basePart, offsetPart, math.signum(n), ix)(None))
      }
    // NOTE an inexact addend, such as gamma, would leave a fuzzy base under an exact surd, which is
    // not an algebraic number, so it falls through to the Failure and the caller approximates (#805).
    case (QuadraticSolution(bx: eager.Number, ox: Scalable[eager.Number] @unchecked, nx, ix), y: eager.Number) if y.isExact =>
      Success(QuadraticSolution(bx + y, ox, nx, ix)(None))
    // TODO add more cases (see commented code below) (#507)
    // Issue #147
    case _ =>
      Failure(AlgebraException(s"QuadraticSolution.add($solution)"))
  }

  /**
    * Determines if the current quadratic solution represents a pure number: its base is a pure number,
    * and its offset term either vanishes or is a real pure number.
    *
    * NOTE until 1.14.0 the base was not examined, so an angle base made a pure number, and an
    * imaginary offset could too (#914).
    *
    * @return true if the solution is a pure number, otherwise false.
    */
  lazy val isPureNumber: Boolean = {
    def isPure(x: Structure): Boolean = x.maybeRep(RestrictedContext(PureNumber)).isDefined
    isPure(base) && (offsetVanishes || (!imaginary && isPure(offset)))
  }

  /**
    * Determines if the current QuadraticSolution instance represents unity (1).
    *
    * NOTE until 1.14.0 this was `isPureNumber && base.isUnity`, so `1 + 3` was unity (#914).
    *
    * @return true if `base + coefficient * offset` is one, otherwise false.
    */
  lazy val isUnity: Boolean =
    if offsetVanishes then base.isUnity else realSum.exists(_.isUnity)

  /**
    * Determines the "sign" of the current quadratic solution.
    *
    * This method utilizes the `signum` method from the `asField` representation
    * of the solution to evaluate its sign. The sign can indicate whether the
    * solution is positive, negative, or zero based on its position relative to
    * the origin in the Field domain.
    *
    * @return +1 if the solution is positive, -1 if negative, or 0 if it is at the origin.
    */
  lazy val signum: Int = toDouble.sign.toInt // CHECK

  /**
    * Determines whether the offset term contributes nothing: its coefficient or the offset itself is zero.
    */
  private lazy val offsetVanishes: Boolean = coefficient == 0 || offset.isZero

  /**
    * The value of a real solution whose base and offset are both numbers, that is, whose offset is
    * not a surd: `Some(base + coefficient * offset)`. Otherwise `None`: a surd offset, which cannot
    * cancel a rational base, or an imaginary offset, which cannot cancel a real one (#914).
    */
  private lazy val realSum: Option[Eager] =
    if (imaginary) None
    else (base.normalize, offset.normalize) match {
      case (x: eager.Number, y: eager.Number) => x.add(y * coefficient).toOption
      case _ => None
    }

  /**
    * Computes the square of the current instance by multiplying it with itself.
    *
    * @return The result of squaring the current instance.
    */
  def square: Eager = this * this

  def *(other: QuadraticSolution): Eager = (this, other) match {
    // ASIDE Special case where both ox terms are SquareRoots
    // NOTE the two surds need not be the same, only rational multiples of one another: √11.25 is 3√1.25, so
    // (3.5 + √11.25)·(1.5 + √1.25) is exact (#1069). With √px = k·√py, this is the same-surd product with nx·k for nx.
    case (QuadraticSolution(bx: eager.Number, InversePower(2, px), nx, false), QuadraticSolution(by: eager.Number, InversePower(2, py), ny, false)) if QuadraticSolution.surdRatio(px, py).nonEmpty =>
      val rx = QuadraticSolution.surdRatio(px, py).get * RationalNumber(nx)
      val ry = RationalNumber(ny)
      val bb = bx * ry + by * rx
      val o: Structure = eager.Number.zero match {
        case s: Structure if bb.isZero => s
        case _ => InversePower(2, bb * bb * py)
      }
      val pr = py * rx * ry
      QuadraticSolution(bx * by + pr, o, bb.signum, false).normalize
    case (QuadraticSolution(bx: eager.Number, ox: eager.Number, nx, false), QuadraticSolution(by: eager.Number, oy: eager.Number, ny, false)) =>
      val rx = RationalNumber(nx)
      val ry = RationalNumber(ny)
      val t1: eager.Number = bx * by
      val t2: eager.Number = bx * ry * oy + by * rx * ox
      val t3: eager.Number = rx * ry * ox * oy
      QuadraticSolution(t1 + t2 + t3, eager.Number.zero, 1, false).normalize
    case _ =>
      throw AlgebraException(s"QuadraticSolution: $this*$other not supported")
  }

  // TODO this needs more work and testing. (#507)
  def multiply(solution: Algebraic): Option[Eager] = (this, solution) match {
    case (x: QuadraticSolution, y: QuadraticSolution) =>
      Try(x * y).toOption // x * y throws for the pairs it doesn't support (#921)
    // CONSIDER add more cases (#507)
    case _ =>
      None
  }

  /**
    * Multiplies this `Algebraic` by another `Algebraic` and returns the result.
    *
    * @param other the other `Algebraic` to be multiplied with this
    * @return a new `Algebraic` resulting from the multiplication
    */
  def *(other: Algebraic): Algebraic = multiply(other) match {
    case Some(result: Algebraic) => result
    case _ => throw AlgebraException(s"QuadraticSolution: $this*$other is not an Algebraic")
  }

  /**
    * Scales the quadratic solution using a given rational factor.
    *
    * This method computes a new quadratic solution by scaling the current
    * solution's components (`base` and `offset`) with a specified rational
    * multiplier. If any intermediate calculation fails, it returns `None`.
    *
    * @param r the scaling factor as a Rational value
    * @return an Option containing the scaled quadratic solution if calculations succeed, otherwise None
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the scaling operation is not supported.
    */
  def *(r: Rational): Algebraic = (base, offset) match {
    case (b: Scalar, o: Scalar) =>
      QuadraticSolution(b * r, o * r, coefficient, imaginary)
    case (b: Scalar, InversePower(2, x)) =>
      val number = RationalNumber(r)
      val br: Int = if (number.signum < 0) -coefficient else coefficient
      val offsetValue: Structure = if (number.isZero) WholeNumber.zero else InversePower(2, x * number * number)
      val value = QuadraticSolution(b * r, offsetValue, br, imaginary)
      value
    case _ =>
      throw AlgebraException(s"QuadraticSolution: *($r) not supported for $base, $offset")
  }

  // NOTE: scale(Rational) is gone (#525). It was literally `def scale(r) = *(r)`, and the
  // `*(r: Rational)` above now implements Solution's own `*`.

  /**
    * Determines equivalence between the current `Eager` instance and another `Eager` instance.
    *
    * This method checks if the current instance and the provided instance represent equivalent
    * quadratic solutions. It performs a specific comparison for instances of `QuadraticSolution`,
    * verifying equality of their `base`, `offset`, and `coefficient` components. For other cases,
    * it delegates the equivalence check to the superclass implementation.
    *
    * @param that the other `Eager` instance to be compared for equivalence
    * @return `Try[Boolean]` indicating either the result of the equivalence comparison or an
    *         error if the comparison cannot be performed
    */
  override def eqv(that: Eager): Try[Boolean] = (this, that) match {
    case (a: QuadraticSolution, b: QuadraticSolution) =>
      Success(a.base === b.base && a.offset === b.offset && a.coefficient == b.coefficient)
    case (a: QuadraticSolution, b: eager.ExactNumber) =>
      Success(a.base === b && a.offset.isZero)
    case (a: QuadraticSolution, b: eager.InversePower) =>
      Success(a.offset === b && a.base.isZero)
    // TODO we need the inverses of these cases implemented. (#507)
    case _ =>
      super.eqv(that)
  }

  /**
    * Performs a fuzzy equivalence comparison between the current solution and another solution.
    * The comparison allows for a degree of tolerance specified by the parameter `p`.
    *
    * @param confidence the tolerance level for the fuzzy equivalence comparison; smaller values impose stricter equality conditions
    * @param that the other solution to compare against, which must be of type `Eager`
    * @return a `Try[Boolean]` indicating whether the two solutions are approximately equivalent
    *         within the specified tolerance, or an error if the comparison cannot be performed
    */
  override def fuzzyEqv(confidence: Double)(that: Eager): Try[Boolean] =
    (this, that) match {
      case (a: QuadraticSolution, b: QuadraticSolution) =>
        for {
          baseEqv <- a.base.fuzzyEqv(confidence)(b.base)
          offsetEqv <- a.offset.fuzzyEqv(confidence)(b.offset)
        } yield baseEqv && offsetEqv && a.coefficient == b.coefficient
      // NOTE a real quadratic value is compared with anything else through its Real approximation. Until #1069 this
      // fell through to Eager's unimplemented case, so the exact 1 + √3 was never ~= 2.732….
      case (a: QuadraticSolution, b) if !a.imaginary =>
        a.approximation(true).fold(super.fuzzyEqv(confidence)(that))(_.fuzzyEqv(confidence)(b))
      case _ =>
        super.fuzzyEqv(confidence)(that)
    }
}

/**
  * Object containing predefined solutions to a quadratic equation and utilities.
  *
  * The object includes two specific solutions (`phi` and `psi`) that are parametrized
  * using the `QuadraticSolution` class, demonstrating the representation of roots
  * of a quadratic equation. These roots are computed using predefined rational
  * coefficients and specified root indices.
  */
object QuadraticSolution {

  /**
    * The rational k for which √px = k·√py, if there is one: px / py must be the square of a rational (#1069).
    * The surds are both of non-negative radicands; a zero py has no such k.
    */
  private[eager] def surdRatio(px: eager.Number, py: eager.Number): Option[eager.Number] =
    if px == py then Some(eager.Number.one)
    else if !px.isExact || !py.isExact || py.isZero || px.signum < 0 || py.signum < 0 then None
    else {
      // NOTE the root is computed, not looked up: InversePower.normalize knows the squares only up to 100² (#270),
      // and the surds of 𝛗^10 have a ratio of 275².
      def exactRoot(b: BigInt): Option[BigInt] = Option(b.bigInteger.sqrt()).map(BigInt(_)).filter(r => r * r == b)
      for {
        q <- Try(px / py).toOption.collect { case e: ExactNumber => e.toRational }
        n <- exactRoot(q.n)
        d <- exactRoot(q.d)
      } yield RationalNumber(Rational(n, d))
    }

  /**
    * Creates a new instance of `QuadraticSolution` using the provided base monotone,
    * offset monotone, and coefficient index.
    *
    * @param base   the base component of the quadratic solution, represented as a `Structure`
    * @param offset the offset component of the quadratic solution, represented as a `Structure`
    * @param coefficient an integer specifying the coefficient of the solution
    * @return a new `QuadraticSolution` instance constructed from the provided parameters
    */
  def apply(base: Structure, offset: Structure, coefficient: Int, imaginary: Boolean): QuadraticSolution =
    (base.normalize, offset.normalize) match {
      case (b: Scalar, o: Scalar) =>
        new QuadraticSolution(b, o, coefficient, imaginary)(None)
      case _ =>
        new QuadraticSolution(base, offset, coefficient, imaginary)(None)
    }

  /**
    * Renders the `coefficient * offset` term of a `QuadraticSolution`, with its sign.
    *
    * NOTE: the magnitude is shown only when it is not 1, so the ordinary ±1 cases read as
    * before. Arithmetic on a `QuadraticSolution` should not produce any other magnitude, but
    * `apply` takes an arbitrary `Int`, so rendering does not assume one.
    *
    * @param offset      the offset component
    * @param coefficient the coefficient by which the offset is multiplied
    * @return a String such as "+ √1.25", "- √1.25" or "+ 3·√1.25"
    */
  def renderTerm(offset: Structure, coefficient: Int): String = {
    val sign = if coefficient < 0 then "-" else "+"
    val magnitude = math.abs(coefficient)
    val factor = if magnitude == 1 then "" else s"$magnitude$sMiddleDot"
    s"$sign $factor${offset.render}"
  }

  /**
    * Represents the value `phi`, which is a solution of a quadratic equation
    * derived using `QuadraticSolution`. The solution is constructed from:
    * - The first coefficient provided by converting `1/2` into a `Value` using `Value.fromRational`.
    * - The second coefficient provided by converting `5/4` into a `Value` using `Value.fromRational`.
    * - The root type specified as `SquareRoot`.
    * - The root index specified as `0`, which identifies this as one of the possible roots.
    */
  val phi: QuadraticSolution = new QuadraticSolution(RationalNumber.half, InversePower(2, RationalNumber(5, 4)), 1)(Some(sPhi))
  /**
    * Represents a specific quadratic solution characterized by its parameters.
    *
    * @see QuadraticSolution
    * @see Value.fromRational
    */
  val psi: QuadraticSolution = new QuadraticSolution(RationalNumber.half, InversePower(2, RationalNumber(5, 4)), -1)(Some(sPsi))

  /**
    * Calculates the square root of a given rational number as a monotone function.
    *
    * @param r the rational number for which the square root is to be computed.
    * @return a monotone representation of the square root of the given rational number.
    */
  def squareRoot(r: RationalNumber): Structure =
    InversePower(2, r).normalize

  private val logger: Logger = LoggerFactory.getLogger(getClass)

  given Eq[QuadraticSolution] = Eq.instance {
    (x, y) =>
      FP.toOptionWithLog(logger.warn("Eq[QuadraticSolution]", _))(x.eqv(y)).getOrElse(false)
  }

  given FuzzyEq[QuadraticSolution] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || FP.toOptionWithLog(logger.warn("FuzzyEq[QuadraticSolution]", _))(x.fuzzyEqv(p)(y)).getOrElse(false)
  }

  /**
    * LatexRenderer for QuadraticSolution.
    *
    * Renders as:
    * - Named constants (φ, ψ) use their LaTeX symbols
    * - Real roots: base ± offset
    * - Complex roots: base ± i·offset
    * - Normalizes when appropriate (zero offset or zero base)
    */
  implicit val quadraticSolutionLatexRenderer: LatexRenderer[QuadraticSolution] = LatexRenderer.instance {
    case QuadraticSolution.phi =>
      latexPhi

    case QuadraticSolution.psi =>
      latexPsi

    case QuadraticSolution(base, offset, _, false) if offset.isZero =>
      base.toLatex

    // NOTE until #969 a cancelled offset was rendered anyway, so ½ + 0·√2 came out as "\tfrac{1}{2} - \sqrt{2}".
    case QuadraticSolution(base, _, 0, _) =>
      base.toLatex

    case QuadraticSolution(base, offset, coefficient, false) if base.isZero =>
      if (coefficient == 1) {
        offset.toLatex
      } else if (coefficient == -1) {
        s"-${offset.toLatex}"
      } else {
        s"${Rational(coefficient).toLatex} $latexCdot ${offset.toLatex}"
      }

    // NOTE until #969 these gave the sign alone, so a coefficient of 2 rendered as a coefficient of -1;
    // render shows the magnitude when it is not 1, and so does this.
    case QuadraticSolution(base, offset, coefficient, imaginary) =>
      val signStr = LatexRenderer.sign(coefficient > 0)
      val magnitude = math.abs(coefficient)
      val factor = if (magnitude == 1) "" else s"$magnitude $latexCdot "
      val i = if (imaginary) "i " else ""
      s"${base.toLatex} $signStr $factor$i${offset.toLatex}"
  }

}

/**
  * Represents a linear solution characterized by a single `value`.
  * Implements the `Algebraic` trait where the `base` is equal to the `value`.
  *
  * @param value the base value of the solution
  */
case class LinearSolution(value: Structure)(val maybeName: Option[String] = None) extends Algebraic {
  /**
    * Returns the number of branches in `this`.
    *
    * @return 1.
    */
  def branches: Int = 1

  /**
    * The conjugate: the other root of this value's minimal polynomial.
    *
    * A linear polynomial has one root, so a `LinearSolution` is its own conjugate, just as a real
    * number is its own complex conjugate. This is the defined value, not a placeholder (#527).
    *
    * @return this `LinearSolution`.
    */
  def conjugate: Solution = this

  /**
    * Normalizes the current instance of `LinearSolution` to its simplest equivalent form.
    * The normalization process reduces the representation while maintaining the same value.
    *
    * This may simplify complex expressions or adjust the type to a more precise representation.
    *
    * @return the simplest `Valuable` representation of this value.
    */
  lazy val normalize: Eager = value.normalize

  /**
    * Retrieves the base value of the solution.
    *
    * @return the base value of type Value
    */
  def base: Structure = normalize.maybeStructure.getOrElse(value)

  /**
    * If this `Solution` can be represented as a `Structure`, return it wrapped in `Some`, otherwise return `None`.
    *
    * @return an `Option[Structure]`.
    */
  def toMonotone: Option[Structure] = Some(value)

  /**
    * Determines whether the solution is a pure number: whether its value has a representation
    * in a context restricted to `PureNumber`.
    *
    * NOTE this was the constant `true` until 1.14.0, which was wrong for a value such as an angle (#526).
    *
    * @return true if the value is a pure number, false otherwise
    */
  def isPureNumber: Boolean = value.maybeRep(RestrictedContext(PureNumber)).isDefined

  /**
    * Determines the representation of this solution: `PureNumber` if it is zero, otherwise that of its value.
    *
    * @return an `Option` of type `Representation`.
    */
  def maybeRep(context: Context): Option[Representation] =
    if base.isZero then Some(PureNumber) else base.maybeRep(context)

  // NOTE: scale(Rational) is gone (#528, which asked for exactly this merge). Its body was a
  // second copy of `*(r: Rational)` below, differing only in the exception message.

  /**
    * Determines whether the solution is zero.
    *
    * @return true if the solution is zero, false otherwise.
    */
  def isZero: Boolean = value.isZero

  /**
    * Determines whether the solution represents unity.
    *
    * @return true if the solution represents unity, false otherwise
    */
  override def isUnity: Boolean = value.isUnity

  /**
    * Determines the sign of the solution.
    *
    * @return an integer representing the sign of the solution: 0 if the solution is zero,
    *         a positive value if the solution is positive, or a negative value if the solution is negative.
    */
  def signum: Int = value.signum

  /**
    * Negates this solution: a `LinearSolution` of the negated value when the value is a `Scalar`,
    * otherwise the `QuadraticSolution` 0 + (-1)·value.
    *
    * NOTE until 1.15.0 this was typed `LinearSolution`, and threw for an `InversePower` or an `Exponential`
    * value, whose `negate` could only throw (#497).
    *
    * @return the negation of this solution.
    */
  lazy val negate: Algebraic = value match {
    case x: Scalar =>
      LinearSolution(x.negate)
    // NOTE an `InversePower` or an `Exponential` has no negation of its own kind; -x is 0 + (-1)·x (#497).
    case x =>
      QuadraticSolution(WholeNumber.zero, x, -1, false)
  }

  /**
    * Adds the specified `Solution` to the current `LinearSolution` and returns a new `Solution`
    * representing the result of the addition. The operation is only supported for instances of
    * `LinearSolution`. If the addition is unsupported for the given `Solution`, an exception may
    * be thrown.
    *
    * @param other the `Solution` to add to the current `LinearSolution`
    * @return the resulting `Solution` of the addition if supported
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the operation is not valid for the given `Solution`.
    *       `add(Eager)` is the form that returns a `Failure` instead (#945).
    */
  def +(other: Solution): Solution = other match {
    case linear: LinearSolution =>
      add(linear).getOrElse(throw AlgebraException(s"LinearSolution: +($other) not supported"))
    case _ =>
      throw AlgebraException(s"LinearSolution: +($other) not supported")
  }

  /**
    * Adds the specified solution to the current solution and returns
    * a new solution that represents the result of the addition.
    *
    * TODO implement me (#507)
    *
    * @param addend the Eager to be added to the current solution
    * @return an optional solution representing the sum of the current solution
    *         and the given solution, or None if the operation is not valid
    */
  override def add(addend: Eager): Try[Algebraic] = addend match {
    // NOTE these used to match the value as a CanAdd[Number] @unchecked, which an Angle also is once
    // erased, so LinearSolution(Angle.pi) + LinearSolution(1) threw a ClassCastException from a method
    // typed Try (#945). Structure.add decides each pair of types, and fails where it cannot.
    case LinearSolution(x) =>
      value.add(x).map(LinearSolution(_))
    case y: Structure =>
      value.add(y).map(LinearSolution(_))
    case _ =>
      Failure(AlgebraException(s"LinearSolution.add($addend)"))
  }

  /**
    * Adds a `Rational` value to the current solution and returns a new `Algebraic` as the result.
    *
    * @param addend the `Rational` value to be added to the current solution
    * @return a new `Algebraic` instance representing the sum of the current solution and the given `addend`
    */
  def add(addend: Rational): Algebraic =
    add(RationalNumber(addend)) match {
      case Success(a) => a
      case Failure(e) => throw e
    }

  /**
    * Multiplies this `Algebraic` by another `Algebraic` and returns the result.
    *
    * @param other the other `Algebraic` to be multiplied with this
    * @return a new `Algebraic` resulting from the multiplication
    */
  def *(other: Algebraic): Algebraic = other match {
    case q: QuadraticSolution =>
      q * this
    case LinearSolution(x) =>
      value.multiply(x) match {
        case Success(s) => LinearSolution(s)
        case Failure(_) => throw AlgebraException(s"Algebraic: *($other) not successful")
      }
  }

  /**
    * Multiplies this LinearSolution with another Solution instance.
    * Supports multiplication only with another LinearSolution.
    * Throws an exception if the provided Solution type is not supported or if the operation fails.
    *
    * @param other the Solution instance to multiply with
    * @return a new Solution resulting from the multiplication
    */
  def *(other: Solution): Solution =
    other match {
      case LinearSolution(x) =>
        val triedSolution = value.multiply(x).map(LinearSolution(_))
        triedSolution.getOrElse(throw AlgebraException(s"LinearSolution: *($other) not successful"))
      case _ =>
        throw AlgebraException(s"LinearSolution: *($other) not supported")
    }


  /**
    * Scales the given rational value using the current value to produce an optional solution.
    *
    * @param r the rational value used as a multiplier during scaling
    * @return the `Algebraic` result of the scaling
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] where the value is not a `Scalar`,
    *       as for an exponential: twice e is not a `Structure`, so there is no exact answer (#945).
    */
  def *(r: Rational): Algebraic = value match {
    case b: Scalar =>
      LinearSolution(b * r)
    case _ =>
      throw AlgebraException(s"LinearSolution: *($r) not supported")
  }

  /**
    * Renders the solution as a string representation.
    * It attempts to use a rational representation of the value if available;
    * otherwise, it falls back to the default string representation of the solution.
    *
    * @return a string representation of the solution
    */
  lazy val render: String =
    maybeName.getOrElse(value.render)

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
    * @return      an `Option` containing the approximate value as a `Real` if available,
    *              or `None` if no approximation can be computed.
    */
  def approximation(force: Boolean): Option[Real] =
    Some(Real(value.toDouble))

  /**
    * Determines if the current instance of `LinearSolution` is equivalent to another `Eager` instance.
    * The equivalence check is specific to the type of the `Eager` instance.
    *
    * @param that the `Eager` instance to compare for equivalence
    * @return a `Try[Boolean]` indicating the result of the equivalence check
    *         - `Success(true)` if the instances are considered equivalent
    *         - `Success(false)` if the instances are not equivalent
    *         - `Failure` if the operation is not supported or if an error occurs during the comparison
    */
  override def eqv(that: Eager): Try[Boolean] = (this, that) match {
    case (a: LinearSolution, b: LinearSolution) =>
      a.value.eqv(b.value)
    case _ =>
      Failure(AlgebraException(s"LinearSolution: eqv($that) not supported"))
  }
}

/**
  * The `LinearSolution` object provides utility functions for creating and manipulating instances
  * of `LinearSolution`. It includes methods and typeclass instances for operations such as equality
  * comparison and fuzzy equality checks.
  *
  * The object also initializes the logger and defines givens for specific typeclass operations
  * such as `DyadicOperator`, `Eq`, and `FuzzyEq`, allowing more advanced handling of `LinearSolution` instances.
  */
object LinearSolution {


  /**
    * Constructs a new instance of `LinearSolution` using the provided `Structure` value.
    *
    * @param value the `Structure` instance used to initialize the `LinearSolution`
    * @return a new `LinearSolution` instance corresponding to the given `Structure`
    */
  def apply(value: Structure): LinearSolution =
    value.normalize match {
      case s: Structure => new LinearSolution(s)()
      case _ => new LinearSolution(value)()
    }

  private val logger: Logger = LoggerFactory.getLogger(getClass)

  given Eq[LinearSolution] = Eq.instance {
    (x, y) =>
      FP.toOptionWithLog(logger.warn("Eq[LinearSolution]", _))(x.eqv(y)).getOrElse(false)
  }

  given FuzzyEq[LinearSolution] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || FP.toOptionWithLog(logger.warn("FuzzyEq[LinearSolution]", _))(x.fuzzyEqv(p)(y)).getOrElse(false)
  }

  /**
    * LatexRenderer for LinearSolution.
    *
    * Simply renders the value.
    */
  implicit val linearSolutionLatexRenderer: LatexRenderer[LinearSolution] = LatexRenderer.instance { ls =>
    ls.value.toLatex
  }
}