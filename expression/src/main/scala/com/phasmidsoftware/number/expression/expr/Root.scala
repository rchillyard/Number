/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.core.numerical.FuzzyNumber.rationalToNumber

import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager.*
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core.inner.{PureNumber, Rational, Representation}
import com.phasmidsoftware.number.core.inner.Notation.{sPhi, sPsi, sSquareRoot}
import com.phasmidsoftware.number.expression.algebraic.QuadraticEquation.squareRootEquation
import com.phasmidsoftware.number.expression.algebraic.{Equation, LinearEquation, QuadraticEquation}
import com.phasmidsoftware.number.expression.expr.Expression.{em, matchSimpler}

import java.util.Objects
import scala.annotation.unused
import scala.language.implicitConversions

/**
  * The `Root` trait represents a mathematical root derived from a specific equation.
  * It corresponds to a solution of a multivalued mathematical expression
  * that is typically associated with a monic polynomial equation.
  * Each root is uniquely identified by its underlying equation and a branch index
  * that represents a specific solution when multiple solutions are possible.
  */
sealed trait Root extends AtomicExpression with Branched[Root] with Zeroable {
  /**
    * Retrieves the `Equation` associated with this `Root`.
    *
    * @return an `Equation`, which represents a mathematical relationship, typically
    *         defined by a monic polynomial and may have multiple branches of solutions.
    */
  def equation: Equation

  /**
    * Retrieves the branch index for this `Root`. A branch represents a specific solution
    * or interpretation of an associated multivalued mathematical expression, typically
    * derived from an underlying `Equation`.
    *
    * @return the index of the branch as an integer. This value is typically
    *         within the range `0` to `branches - 1`, where `branches` is the
    *         total number of solution branches for the corresponding `Equation`.
    */
  def branch: Int

  /**
    * Determines whether this `Valuable` is exact, i.e., has no approximation.
    *
    * CONSIDER it may be possible that there are non-approximatable entities that are not exact either. (#393)
    *
    * The method returns `true` if there is no approximate representation
    * available (i.e., `approximation` is `None`), indicating that the
    * entity is exact. Otherwise, it returns `false`.
    *
    * @return a `Boolean` indicating whether the entity is exact (`true`)
    *         or has an approximation (`false`).
    */
  def isExact: Boolean = true

  /**
    * Adds another `Root` to this `Root`, resulting in a new `Root` that
    * represents the sum of the two roots. If the addition is not valid or
    * cannot be performed, returns `None`.
    *
    * @param other the `Root` to be added to the current `Root`.
    *              This parameter represents another mathematical root to
    *              combine with the current `Root`.
    * @return an `Option[Root]` containing the resulting `Root` if the addition
    *         is successful, or `None` if the addition is not valid.
    */
  infix def add(other: Root): Option[Root]

  /**
    * Computes the result of raising the current `Root` to the power of the provided `Rational` value.
    *
    * @param r the `Rational` exponent to which the current `Root` is raised.
    *          It represents the power operation to apply to the `Root`.
    * @return an `Expression` representing the result of the operation,
    *         where the current `Root` is raised to the specified `Rational` power.
    */
  def power(r: Rational): Expression

  /**
    * Computes the square of the current `Expression`.
    * This method raises the current `Root` to the power of 2, which is equivalent to squaring it.
    *
    * @return an `Expression` representing the square of the current `Root`.
    */
  def square: Expression = power(Rational.half)

  /**
    * Computes the square of the current `Expression`.
    * If the current equation is quadratic, it computes the result of the operation: this * -p + q.
    * If the current equation is linear, it computes the result of the operation: this * -r.
    * Otherwise, it returns the square of this expression by performing this * this.
    *
    * @return the result of squaring the current `Expression`, evaluated according to the type of the equation.
    */
  def reciprocal: Expression

  /**
    * Creates a new `Expression` that represents the negation of the current `Expression`.
    * This operation is equivalent to multiplying the current `Expression` by -1.
    *
    * @return an `Expression` representing the negation of the current `Expression`.
    */
  def negate: Expression

  /**
    * Computes the square root of this `Root`.
    * For a `Quadratic` equation, this method calculates one of its roots based on the specified parameter.
    * If the `Expression` is not quadratic, an `ExpressionException` is thrown.
    *
    * @param plus a boolean value that determines which square root (positive or negative root) to compute:
    *             if true, compute the positive root; if false, compute the negative root.
    * @return an `Expression` representing the computed square root of the current `Expression`.
    * @note Throws com.phasmidsoftware.number.expression.expr.ExpressionException if the square root computation is not supported for the current `Expression`.
    */
  def squareRoot(plus: Boolean): Expression

  /**
    * Provides an approximation of this number, if applicable.
    *
    * This method attempts to compute an approximate representation of the number
    * in the form of a `Real`, which encapsulates uncertainty or imprecision
    * in its value. If no meaningful approximation is possible for the number, it
    * returns `None`.
    *
    * @return an `Option[Real]` containing the approximate representation
    *         of this `Number`, or `None` if no approximation is available.
    */
  def approximation(force: Boolean): Option[Real]
}

/**
  * Represents the root of an equation, associated with a specific branch.
  *
  * This class models the concept of a mathematical root, where an equation
  * is solved for a specific branch index, yielding a solution that adheres to
  * the constraints defined in the `Algebraic` trait. It extends `AtomicExpression`
  * to integrate with the broader mathematical expression framework.
  *
  * @param equ    the mathematical equation whose solution is represented by this root
  * @param branch the branch index used to solve the equation
  */
sealed abstract class AbstractRoot(equ: Equation, branch: Int, @unused maybeName: Option[String]) extends Root {

  /**
    * This indicates whether this `Root` is protected from evaluation during simplification.
    * Such roots as the golden ratio are kept as is during simplification.
    * A `Root` instance is only protected if it also has a defined name.
    */
  override val protectedName: Boolean = true

  /**
    * Computes and returns a `Root` associated with the given `Equation` and branch.
    *
    * @param equ    the `Equation` for which the `Root` is to be computed.
    * @param branch an integer value representing the specific branch of the `Equation`.
    * @return the `Root` corresponding to the provided `Equation` and branch.
    */
  def pure(equ: Equation, branch: Int): Root

  /**
    * Represents the solution of an equation for a specific branch in the context of a mathematical expression.
    * The solution is computed by invoking the `solve` method of the `equation` with the provided branch index.
    * The resulting solution is exact and adheres to the constraints described in the `Algebraic` trait.
    */
  lazy val solution: Solution = equ match {
    case QuadraticEquation.goldenRatioEquation if branch == 0 => QuadraticSolution.phi
    case QuadraticEquation.goldenRatioEquation if branch == 1 => QuadraticSolution.psi
    case _ => equ.solve(branch)
  }

  /**
    * Determines whether this object represents unity.
    *
    * @return true if the object represents unity, false otherwise
    */
  def isUnity: Boolean = solution.isUnity

  /**
    * Determines if the current number is equal to zero.
    *
    * @return true if the number is zero, false otherwise
    */
  def isZero: Boolean = solution.isZero

  /**
    * Determines the sign of the Structure value represented by this instance.
    * Returns an integer indicating whether the value is positive, negative, or zero.
    *
    * @return 1 if the value is positive, -1 if the value is negative, and 0 if the value is zero
    */
  def signum: Int = solution.signum

  /**
    * Represents an optional value for the current `AbstractRoot` instance, resulting from a numerical
    * transformation of its associated solution if the solution is exact.
    *
    * The value is computed by invoking the `whenever` method with a predicate that checks whether
    * the associated solution is exact (`solution.isExact`). If the predicate is true, the `asField` method
    * of the solution is accessed, and its value is converted to a real number and subsequently mapped to a
    * `Double`. If the predicate is false */
  lazy val maybeDouble: Option[Double] =
    FP.whenever(solution.isExact && solution.maybeRep(RestrictedContext(PureNumber)).isDefined)(solution.maybeDouble)

  /**
    * Method to determine what `Representation`, if there is such, this `Structure` object is based on.
    *
    * @return an optional `Representation`.
    */
  def maybeRep(context: Context): Option[Representation] = solution match {
    case QuadraticSolution(base, offset, _, false) if offset.isZero =>
      base.maybeRep(context)
    case QuadraticSolution(base, offset, _, false) if base.isZero =>
      offset.maybeRep(context)
    case QuadraticSolution(base, offset, _, false) =>
      for {
        baseRepresentation <- base.maybeRep(context)
        combinedRepresentation <- offset.maybeRep(RestrictedContext(baseRepresentation))
      } yield combinedRepresentation
    case LinearSolution(value) =>
      value.maybeRep(context)
    case _ =>
      None // TODO implement complex solutions (#464)
  }

  /**
    * Evaluates this `Expression` in the context of `AnyContext` without simplification or representation-based conversion.
    * This allows obtaining a direct evaluation of the `Expression` as a `Field`, if possible.
    * NOTE: no simplification or representation-based conversion occurs here.
    *
    * @return an `Option[Eager]` containing the evaluated value if evaluation is successful, or `None` otherwise.
    */
  override lazy val evaluateAsIs: Option[Eager] =
    evaluate(AnyContext)
  //    maybeRep(AnyContext) flatMap (f => evaluate(RestrictedContext(f)))

  /**
    * Attempts to simplify an atomic expression, for example,
    * we replace `Literal(Eager.pi)` with `Pi`.
    *
    * @return an `em.AutoMatcher[Expression]` representing
    *         the process of handling or matching the atomic expression.
    */
  def simplifyAtomic: em.AutoMatcher[Expression] =
    em.Matcher[Expression, Expression]("Root:simplifyAtomic") {
      case n: Nameable if n.keepSymbolic =>
        em.Miss(s"Root.simplifyAtomic: named: $n", this)
      case QuadraticRoot(QuadraticEquation(p, q), _, _) if p.isZero =>
        // This is a simple square root: x² + q = 0, i.e., x = √(-q)
        // Only evaluate if the root is exact
        this.evaluateAsIs match {
          case Some(x: Exact) =>
            em.Match(Literal(x)) `flatMap` matchSimpler
          case _ =>
            em.Miss("Root.simplifyAtomic: square root is not exact", this)
        }

      case QuadraticRoot(e@QuadraticEquation(p, _), branch, _) if e.discriminant >= Rational.zero =>
        // The roots are -p/2 ± √(D/4). When D/4 is the square of a rational (zero included,
        // the double root), the root itself is rational, as for φ + ψ, a root of (x - 1)² (#849).
        (e.discriminant / 4).root(2) match {
          case Some(s) =>
            val root = -p / 2 + s * Solution.quadraticOffsetCoefficient(branch, 2)
            em.Match(Literal(RationalNumber(root))) `flatMap` matchSimpler
          case None =>
            em.Miss("Root.simplifyAtomic: root is irrational", this)
        }

      case _ =>
        // Keep algebraic constants (like φ) symbolic
        em.Miss("Root.simplifyAtomic: not a simple square root", this)
    }
  //  def simplifyByEvaluation: em.AutoMatcher[Expression] =
  //    em.Matcher[Expression, Expression]("Root.simplifyByEvaluation") {
  //      case _: QuadraticRoot =>
  //        // Try to evaluate the quadratic root
  //        this.evaluateAsIs match {
  //          case Some(x: Exact) =>
  //            // Root evaluates to exact value, replace with it
  //            em.Match(Literal(x)) `flatMap` matchSimpler
  //          case _ =>
  //            // Root is fuzzy/irrational or can't evaluate, keep symbolic
  //            em.Miss("Root.simplifyByEvaluation: quadratic root is not exact", this)
  //        }
  //
  //      case _ =>
  //        em.Miss("Root.simplifyByEvaluation: not a quadratic root", this)
  //    }

  /**
    * Action to evaluate this `Expression` as a `Valuable`, if possible.
    * NOTE: no simplification or representation-based conversion occurs here.
    *
    * Evaluation only occurs if the solution is exact and it has a representation that qualifies in the given context.
    *
    * @return an optional `Valuable`.
    */
  def evaluate(context: Context): Option[Eager] =
    Option.when[Eager](solution.isExact && solution.maybeRep(context).isDefined)(solution)

  /**
    * Provides an approximation of this number, if applicable.
    *
    * This method attempts to compute an approximate representation of the number
    * in the form of a `Real`, which encapsulates uncertainty or imprecision
    * in its value. If no meaningful approximation is possible for the number, it
    * returns `None`.
    *
    * @param force see `approximateUnlessExact`. A `Root` is always exact, so it declines unless
    *              forced; its solution is forced either way.
    * @return an `Option[Real]` containing the approximate representation
    *         of this `Number`, or `None` if no approximation is available.
    */
  def approximation(force: Boolean): Option[Real] =
    approximateUnlessExact(force)(solution.approximation(true))

  // NOTE a real root is a complex number too; without this the default gave None, so a product or sum of
  // a root such as √2 with i could not be approximated at all, and materialize threw (#1100).
  override def approximationComplex(force: Boolean = false): Option[Eager] =
    solution.approximationComplex(force) orElse approximation(force)

  /**
    * Method to render this Structure in a presentable manner.
    *
    * @return a String
    */
  lazy val render: String = solution.render

  /**
    * Computes the power of the current `Expression` raised to the specified `Rational` exponent.
    *
    * @param r the `Rational` exponent to which the current `Expression` is to be raised.
    *          If the exponent is negative, the method computes the reciprocal of the positive power.
    *          If the exponent is zero, the result is the identity `One`.
    *          An exponent greater than two is reduced by squaring.
    *          Any other exponent gives the unsimplified power (#943).
    * @return an `Expression` representing the result of raising the current `Expression` to the power of `r`.
    */
  def power(r: Rational): Expression = r match {
    case Rational.zero =>
      One
    case Rational.one =>
      this
    case x if x < 0 =>
      power(-x).reciprocal
    case Rational.half =>
      // NOTE until #943 this was squareRoot(branch == 0), which negated the power of a second branch.
      squareRoot(true)
    case Rational.two =>
      squared
    case x if x > 2 =>
      import Expression.ExpressionOps
      squared :* power(x - 2)
    case _ =>
      // NOTE until #943 this threw, for 1/3 or 3/2, say; the result type is Expression, so the unsimplified power is the answer.
      BiFunction(this, Literal(RationalNumber(r)), Power)
  }

  /**
    * Computes the reciprocal of the current `Expression`.
    *
    * For a quadratic equation in the form Quadratic(p, q), the reciprocal is computed as:
    * (this / Literal(-q)) + Literal(-p / q).
    * Otherwise, the reciprocal is calculated as `One / this`.
    *
    * @return an `Expression` representing the reciprocal of the current `Expression`.
    */
  def reciprocal: Expression = equation match {
    case QuadraticEquation(p, q) =>
      import com.phasmidsoftware.number.expression.expr.Expression.ExpressionOps
      this / Literal(-q) :+ Literal(-p / q)
    case _ =>
      One / this
  }

  /**
    * Creates a new `Expression` that represents the negation of the current `Expression`.
    * This operation is equivalent to multiplying the current `Expression` by -1.
    *
    * @return an `Expression` representing the negation of the current `Expression`.
    */
  def negate: Expression = equation match {
    // NOTE the roots of x² - px + q are the negations of those of x² + px + q, in the other order (#465).
    case e: QuadraticEquation =>
      QuadraticRoot(e.transform((p, _) => -p, (_, q) => q), 1 - branch)
    case e: LinearEquation =>
      LinearRoot(LinearEquation(-e.r))
    case _ =>
      Literal(solution.negate)
  }

  /**
    * Computes the square root of this `Root`.
    *
    * The root of a linear equation is a rational, so the square root of one that is not negative
    * is the root of a quadratic equation.
    * The square root of a quadratic root is in general of degree four, as for the square root
    * of phi, so the result is the unsimplified power.
    *
    * NOTE until #943 a quadratic root gave the root of a quadratic equation with the wrong value:
    * 1/phi for the square root of phi, and infinity for that of the square root of 2.
    * A linear root threw.
    *
    * @param plus a boolean value that determines which square root (positive or negative root) to compute:
    *             if true, compute the positive root; if false, compute the negative root.
    * @return an `Expression` representing the computed square root of the current `Expression`.
    */
  def squareRoot(plus: Boolean): Expression = equation match {
    case LinearEquation(r) if r.signum <= 0 =>
      Root.squareRoot(r.negate, if plus then 0 else 1)
    case _ =>
      val root = BiFunction(this, Literal(RationalNumber(Rational.half)), Power)
      if plus then root else UniFunction(root, Negate)
  }


  /**
    * Compares this `AbstractRoot` instance with another object for equality.
    * The method checks if the other object is of a compatible type and
    * whether all relevant Valuables of both objects are equal.
    *
    * @param other the object to compare for equality with this instance
    * @return true if the given object is an instance of `AbstractRoot`,
    *         has `canEqual` compatibility with this instance, and
    *         if all relevant Valuables are equal; otherwise, false
    */
  override def equals(other: Any): Boolean =
    other match {
      case that: AbstractRoot =>
        that.canEqual(this) &&
          equ == that.equation &&
          branch == that.branch
      case _ =>
        false
    }

  /**
    * Generates a hash code for the instance based on its `equ` and `branch` Valuables.
    *
    * @return an integer hash code value obtained by hashing the `equ` and `branch` Valuables.
    */
  override def hashCode(): Int =
    Objects.hash(equ, branch)

  /**
    * Determines if the given object is of a type that can be compared for equality with this instance.
    *
    * @param other the object to compare with this instance
    * @return true if the given object is an instance of AbstractRoot, false otherwise
    */
  private def canEqual(other: Any): Boolean =
    other.isInstanceOf[AbstractRoot]

  /**
    * Computes the square of the current `Expression`.
    * If the current equation is quadratic, it computes the result of the operation: this * -p + q.
    * If the current equation is linear, it computes the result of the operation: this * -r.
    * Otherwise, it returns the square of this expression by performing this * this.
    *
    * @return the result of squaring the current `Expression`, evaluated according to the type of the equation.
    */
  def squared: Expression = {
    import com.phasmidsoftware.number.expression.expr.Expression.ExpressionOps
    equation match {
      case QuadraticEquation(Rational.negOne, Rational.zero) =>
        this
      case QuadraticEquation(Rational.negOne, q) =>
        this :+ Literal(-q)
      case QuadraticEquation(p, Rational.zero) =>
        this :* Literal(-p)
      case QuadraticEquation(p, q) =>
        this :* Literal(-p) :+ Literal(-q)
      //    case LinearEquation(r) =>
      //      this :* Literal(-r)
      case _ =>
        this :* this
    }
  }
}

/**
  * Represents a root of a quadratic equation with a specified branch.
  * This class is a case class extending the `AbstractRoot`, which models the root of an equation
  * and provides required functionality for specific implementations.
  *
  * The `QuadraticRoot` works specifically with quadratic equations, which have two branches corresponding
  * to their solutions. Each instance of `QuadraticRoot` is associated with one branch of the equation.
  *
  * @param equ    the equation whose root is being represented. It must be an instance of the `Equation` trait.
  * @param branch the branch index indicating the solution branch of the equation. This value should be within
  *               the valid range of branches supported by the equation, typically `0` or `1` for quadratic equations.
  */
case class QuadraticRoot(equ: Equation, branch: Int, maybeName: Option[String] = None) extends AbstractRoot(equ, branch, maybeName) {
  /**
    * Returns the number of branches in the quadratic solution.
    *
    * For a quadratic equation, the number of solution branches is typically 2,
    * corresponding to the two possible roots.
    *
    * @return the number of branches available for a quadratic equation.
    */
  def branches: Int = 2

  /**
    * The root on branch `index` (0 or 1) of the same equation, whichever branch this root is on.
    *
    * NOTE a name belongs to one root, so it is kept only when the branch is unchanged:
    * the other branch of √3 is -√3, not √3 (#466).
    *
    * @param index the branch index of the desired root of the equation, 0 or 1.
    * @return a `Root` representing the solution branch of the same quadratic equation.
    */
  def branched(index: Int): Root =
    if index == branch then this else QuadraticRoot(equ, index, None)

  /**
    * Constructs a `Root` for a given quadratic equation and its specific solution branch.
    *
    * @param equ    the quadratic equation for which the root is to be constructed. It must be
    *               an instance of the `Equation` trait.
    * @param branch the branch index corresponding to the desired root of the equation.
    *               Typically, for quadratic equations, this value is 0 or 1.
    * @return a `Root` representing the solution branch of the specified quadratic equation.
    */
  def pure(equ: Equation, branch: Int): Root = QuadraticRoot(equ, branch, None)

  /**
    * Adds another `Solution` to this instance, yielding an optional result of type `Root`.
    *
    * The method attempts to add the provided `Solution` to the current one
    * and evaluates whether the result can be represented as a quadratic solution.
    *
    * @param other the `Solution` instance to be added to the current `Solution`.
    *              This represents the operand to combine with the current instance.
    *
    * @return an `Option[Root]` where `Some(Root)` represents the resulting quadratic root
    *         if the addition produces a valid quadratic solution, or `None` if it does not.
    */
  infix def add(other: Solution): Option[Root] =
    solution + other match {
      case qq: QuadraticSolution =>
        Some(QuadraticRoot(qq))
      case _ =>
        None
    }

  /**
    * Adds another `Root` to this `Root`, yielding a new `Root` as a result.
    *
    * @param other the `Root` to be added to the current `Root`.
    *              This represents the operand added to this `Root`.
    * @return a new `Root` which is the sum of this `Root` and the provided `other` `Root`.
    */
  infix def add(other: Root): Option[Root] = other match {
    case q: QuadraticRoot =>
      add(q.solution)
    case _ =>
      None
  }

  /**
    * Returns the associated `Quadratic` equation for this instance.
    *
    * @return the `Quadratic` equation represented by this root.
    */
  def equation: QuadraticEquation = equ.asInstanceOf[QuadraticEquation]

  /**
    * Produces a string representation of this `QuadraticRoot` instance.
    * Depending on the equation and branch, the result may represent specific
    * notable constants (e.g., the golden ratio and its conjugate) or a general
    * description of the quadratic root.
    *
    * @return a string representation of the `QuadraticRoot` based on its equation
    *         and branch index.
    */
  override def toString: String = (equ, branch) match {
    case (QuadraticEquation.goldenRatioEquation, 0) =>
      sPhi
    case (QuadraticEquation.goldenRatioEquation, 1) =>
      sPsi
    case _ =>
      s"QuadraticRoot($equ, $branch)"
  }
}

/**
  * The `QuadraticRoot` object provides functionality to construct and manipulate roots of quadratic equations.
  * Basically, this method tries to reverse-engineer a QuadraticSolution into a QuadraticRoot.
  * We don't currently manage it for all possibilities (understatement!)
  * TODO complete more cases. (#467)
  *
  * This object acts as a factory for creating instances of `QuadraticRoot` using algebraic data,
  * and offers methods for working with quadratic equations and their solutions.
  */
object QuadraticRoot {
  def apply(solution: QuadraticSolution): QuadraticRoot = {
    solution match {
      case QuadraticSolution.phi =>
        QuadraticRoot(QuadraticEquation.goldenRatioEquation, 0)
      case QuadraticSolution.psi =>
        QuadraticRoot(QuadraticEquation.goldenRatioEquation, 1)
      case QuadraticSolution(base: Q, offset: Q, branch, false) =>
        QuadraticRoot(QuadraticEquation(base.toRational * -2, (base.toRational ∧ 2) - offset.toRational), branch, None)
      // NOTE this case is new in 1.12.0, and is one more of the cases #467 asks for. It was
      // needed by the fix for #655: with the sum of two branches working, `√2 + √2` now reduces
      // to QuadraticSolution(0, √8, 1), which is right because 2√2 is √8, where before it
      // reduced to QuadraticSolution(0, 0, 2) and came back here as a root of `x² = 0`.
      //
      // `base ± √r` is a root of `x² - 2·base·x + (base² - r) = 0`, which is the same equation
      // the rational case above builds — that case reads its offset as the radicand, and here
      // the radicand is explicit. A positive coefficient is the `+` branch, which is branch 0.
      // NOTE this subsumes the two named cases above rather than contradicting them: ½ ± √(5/4)
      // gives p = -1 and q = ¼ - 5/4 = -1, which is goldenRatioEquation.
      case QuadraticSolution(base: Q, InversePower(2, r: Q), coefficient, false) if math.abs(coefficient) == 1 =>
        val b = base.toRational
        QuadraticRoot(QuadraticEquation(b * -2, (b ∧ 2) - r.toRational), if (coefficient > 0) 0 else 1, None)
      case _ =>
        throw ExpressionException(s"apply($solution) is not yet supported")
    }
  }
}

/**
  * Represents the linear root of a given equation. A `LinearRoot` is an extension
  * of the `AbstractRoot` class, specialized for cases where the root corresponds
  * to a degree-1 (linear) polynomial equation.
  *
  * This implementation assumes the linear root is unique and thus corresponds
  * to the only solution available for a first-degree equation.
  *
  * @param equ the `Equation` instance associated with this root.
  *            Assumes the equation is linear (degree 1).
  */
case class LinearRoot(equ: Equation) extends AbstractRoot(equ, 0, None) {
  def branches: Int = 1

  def branched(index: Int): Root = this

  /**
    * @return 0.
    */
  def branch: Int = 0

  /**
    * Creates a new root instance corresponding to the specified equation and branch.
    * This method is used to produce a mathematical solution associated with the given input parameters.
    *
    * @param equ    the equation from which the root is derived. The equation represents a
    *               mathematical relationship, typically a monic polynomial.
    * @param branch the branch index associated with this root. It specifies a particular
    *               solution for the equation if multiple solutions exist.
    * @return a new `Root` instance corresponding to the provided equation and branch.
    */
  def pure(equ: Equation, branch: Int): Root = LinearRoot(equ)

  /**
    * Retrieves an optional name associated with the implementing class.
    *
    * The method returns an `Option` wrapping a `String`. If a name is available, it will be
    * contained within the `Option` as `Some(name)`. If no name is present, the method will return `None`.
    *
    * @return an `Option[String]` representing the optional name
    */
  val maybeName: Option[String] = None

  /**
    * Retrieves the `LinearEquation` associated with this `Root`.
    *
    * @return an `Equation`, which represents a mathematical relationship, typically
    *         defined by a monic polynomial and may have multiple branches of solutions.
    */
  def equation: LinearEquation = equ.asInstanceOf[LinearEquation]

  /**
    * Adds another `Root` to this `Root`, resulting in a new `Root` that
    * represents the sum of the two roots. If the addition is not valid or
    * cannot be performed, returns `None`.
    *
    * @param other the `Root` to be added to the current `Root`.
    *              This parameter represents another mathematical root to
    *              combine with the current `Root`.
    * @return an `Option[Root]` containing the resulting `Root` if the addition
    *         is successful, or `None` if the addition is not valid.
    */
  def add(other: Root): Option[Root] = (this, other) match {
    case (LinearRoot(e@LinearEquation(r)), LinearRoot(LinearEquation(s))) =>
      Some(copy(equ = e.copy(r = r + s)))
    case _ =>
      None
  }
}

/**
  * The `Root` object provides predefined mathematical constants or solutions to
  * well-known equations modeled as roots. These constants are instances of `QuadraticRoot`
  * or `LinearRoot` corresponding to specific root solutions of their respective equations.
  */
object Root {
  /**
    * Applies the given `Equation` instance and a branch index to determine the corresponding `Root`.
    * Depending on the type of the equation, the method computes and returns an appropriate `Root` representation.
    *
    * @param equation the `Equation` instance to process, which represents a mathematical relationship.
    *                 It may include multiple solutions or branches (e.g., quadratic or linear equations).
    * @param branch   an integer representing the branch index to compute. The branch identifies
    *                 a specific solution for equations with multiple branches.
    * @return a `Root` instance that corresponds to the given `Equation` and branch index.
    *         The returned `Root` is specialized for `Quadratic` or `LinearEquation` types.
    */
  def apply(equation: Equation, branch: Int): Root = equation match {
    case q: QuadraticEquation =>
      QuadraticRoot(q, branch, None)
    case l: LinearEquation =>
      LinearRoot(l)
  }

  /**
    * Extractor for Root expressions.
    * Matches Root(n, x) where n is the root degree and x is the radicand.
    */
  def unapply(expr: Expression): Option[(Equation, Int)] = expr match {
    case QuadraticRoot(q, b, _) =>
      Some((q, b))
    case LinearRoot(l) =>
      Some((l, 0))
    case _ =>
      None
  }

  /**
    * Represents the mathematical constant φ (phi), also known as the golden ratio.
    * The golden ratio is defined as the positive root of the quadratic equation `x² - x - 1 = 0`.
    * It is an irrational number approximately equal to 1.6180339887498948.
    *
    * This value is modeled using a `QuadraticRoot` instance, which takes the predefined golden ratio quadratic equation
    * (`Quadratic.goldenRatioEquation`) and specifies the branch `0`, representing the positive root.
    */
  val phi = QuadraticRoot(QuadraticEquation.goldenRatioEquation, 0, Some(sPhi))
  /**
    * Represents the conjugate root of the golden ratio equation (`x² + x - 1 = 0`),
    * commonly referred to as ψ (psi). This value is the second root of the quadratic equation,
    * distinct from the golden ratio (φ, phi). It is calculated using the `QuadraticRoot` constructor,
    * with the golden ratio equation as its basis and branch index set to 1.
    */
  val psi = QuadraticRoot(QuadraticEquation.goldenRatioEquation, 1, Some(sPsi))
  /**
    * Represents the constant root `1` of a quadratic equation.
    * This value is a particular solution of the quadratic equation `-2x + 1 = 0` on branch `0`.
    */
  val one = QuadraticRoot(QuadraticEquation(-2, 1), 0, Some("1"))
  /**
    * Represents the quadratic root when both the quadratic coefficients and the branch index are zero.
    * This constant corresponds to the simplest quadratic equation with all coefficients as zero and the solution at branch zero.
    */
  val zero = QuadraticRoot(QuadraticEquation(0, 0), 0, Some("0"))
  /**
    * Represents the root solution corresponding to the quadratic equation for ±√2.
    *
    * The `rootTwo` value is an instance of `QuadraticRoot` that is initialized with the predefined
    * quadratic equation `x² - 2 = 0` (`Quadratic.rootTwoEquation`) and specifies the primary root (`branch 0`).
    *
    * This root is a well-known mathematical constant (the square root of 2), widely used in
    * geometry, algebra, and various other mathematical applications.
    */
  val rootTwo = QuadraticRoot(QuadraticEquation.rootTwoEquation, 0, Some(s"${sSquareRoot}2"))
  /**
    * Represents the negative root of the quadratic equation `x² - 2 = 0`.
    * This equation defines the square root of 2, with the two roots being `±√2`.
    * The `branch` parameter set to 1 in this instance corresponds to the negative root (i.e., `-√2`).
    */
  val negRootTwo = QuadraticRoot(QuadraticEquation.rootTwoEquation, 1, Some(s"-${sSquareRoot}2"))

  val rootThree = QuadraticRoot(QuadraticEquation.rootThreeEquation, 0, Some(s"${sSquareRoot}3"))

  /**
    * Represents the value one-half as a linear root, constructed from a linear equation
    * with a negated half-rational coefficient.
    */
  val half = LinearRoot(LinearEquation(Rational.half.negate))

  /**
    * Computes the square root of a given rational number and selects a specific branch
    * of the solution.
    *
    * @param r      the `Rational` number for which the square root is to be calculated.
    *               The input represents a rational value that serves as the operand.
    * @param branch an integer representing the branch index to compute. The branch identifies
    *               a specific solution when there are multiple possible square root results.
    *               0 gives the positive root, 1 gives the negative root.
    * @return a `QuadraticRoot` instance representing the square root computation and branch selection.
    */
  def squareRoot(r: Rational, branch: Int = 0): Root = QuadraticRoot(squareRootEquation(r), branch, Some(s"$sSquareRoot$r"))

  /**
    * Computes the square root of a given integer and returns the corresponding `Root`.
    *
    * @param r the integer value for which the square root is to be calculated.
    *          This value is converted to a `Rational` before computing the square root.
    *
    * @return a `Root` instance representing the square root of the given integer.
    */
  def √(r: Int): Root = squareRoot(Rational(r), 0)
}