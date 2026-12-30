/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager
import com.phasmidsoftware.number.algebra.eager.*
import com.phasmidsoftware.number.core.inner.Representation
import com.phasmidsoftware.number.core.numerical.Field
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.expression.expr.Expression.{ExpressionOps, em}
import com.phasmidsoftware.number.expression.expr.ExpressionMatchers.componentsSimplifier
import com.phasmidsoftware.number.{algebra, expression}

import scala.language.implicitConversions
import scala.util.*

/**
  * Represents a composite expression that computes the total of a sequence of expressions.
  * The sequence must be non-empty.
  *
  * @constructor Constructs an Aggregate instance with a sequence of expressions.
  * @param xs A non-empty sequence of expressions to be totaled.
  */
case class Aggregate(function: ExpressionBiFunction, xs: Seq[Expression]) extends Multiple {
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
  lazy val isExact: Boolean = xs.forall(_.isExact)

  /**
    * A product with a repeated fuzzy factor keeps its operands as they are, so that the factor is
    * collected into a power before a neighbour is combined with it (#971).
    *
    * @return true if this is such a product, otherwise whatever `CompositeExpression` says.
    */
  override def leaveOperandsAsIs: Boolean = this match {
    case RepeatedFactors(_) =>
      true
    case _ =>
      super.leaveOperandsAsIs
  }

  /**
    * Checks if the given element is contained within the collection of expressions.
    *
    * @param elem the element of type `E` to be checked for presence in the collection.
    *             The type `E` must be a supertype of `Expression`.
    * @return `true` if the element is present in the collection, otherwise `false`.
    */
  def contains[E >: Expression](elem: E): Boolean = xs.contains(elem)

  /**
    * Renders the `CompositeExpression` as a string representation of the expression itself,
    * typically in a structured or human-readable mathematical format.
    *
    * @return a string representation of the `CompositeExpression` as an expression.
    */
  lazy val renderAsExpression: String = function match {
    // NOTE a product renders as ProductRendering describes: ln(i) is ½i𝛑 (#825).
    case Product =>
      ProductRendering.render(xs)
    // NOTE a sum has no parentheses of its own (#906); see `BiFunction.renderAsExpression`.
    case Sum =>
      CompositeExpression.renderSum(xs)
    case _ =>
      xs.map(ProductRendering.grouped).mkString("(", s" $function ", ")")
  }

  /**
    * Approximates this `Aggregate` as a complex value: the complex approximation of each operand,
    * combined by the aggregate's function, as `BiFunction.approximationComplex` does for two
    * operands.
    *
    * NOTE without this, an `Aggregate` fell back to the inherited default, which has no complex path
    * for an aggregate, so `materialize` on `ln(i)`, which simplifies to the aggregate `i * 𝛑 * ½`,
    * threw "materialize: logic error" (#825).
    *
    * @param force whether the approximation should be computed even if it might not otherwise be.
    * @return the approximated value, or `None` if an operand has none or the function is neither
    *         `Sum` nor `Product`.
    */
  override def approximationComplex(force: Boolean = false): Option[Eager] = {
    val combine: Option[(Field, Field) => Field] = function match {
      case Sum => Some(_ + _)
      case Product => Some(_ `multiply` _)
      case _ => None
    }
    for {
      op <- combine
      zs <- xs.foldRight(Option(List.empty[Eager]))((x, acc) => for (z <- x.approximationComplex(force); a <- acc) yield z :: a)
      fs = zs map (_.toField)
      result <- fs.reduceOption(op)
    } yield Eager(result)
  }

  /**
    * Simplifies the components of this `CompositeExpression` using a matching mechanism to identify
    * and transform sub-expressions into simpler forms if possible.
    *
    * @return the result of the simplification attempt encapsulated in a `MatchResult`, which either contains
    *         a simplified `Expression` or indicates that no simplification was possible.
    */
  lazy val operandsMatcher: em.AutoMatcher[Expression] =
    em.Matcher("Aggregate: simplifyOperands") {
      case Aggregate(f, xs) =>
        componentsSimplifier(xs, ys => Aggregate(f, ys))
    }

  /**
    * Simplifies a given `Expression` by removing trivial components or replacing grouped terms
    * with their corresponding higher-level mathematical function (if applicable).
    *
    * This method uses pattern matching to identify and transform instances of `Aggregate`:
    * - Removes identity elements for the aggregate function.
    * - Groups identical terms and replaces them with a new aggregate expression
    *   using the next higher mathematical function.
    *
    * @return an `AutoMatcher` for `Expression` capable of identifying and performing
    *         simplifications of trivial aggregates.
    */
  lazy val identitiesMatcher: em.AutoMatcher[Expression] =
    em.Matcher[Expression, Expression]("Aggregate: identitiesMatcher") {
      // Remove identity values
      case a@Aggregate(f, xs) =>
        val nonIdentity = xs filterNot (x => f.maybeIdentityL.contains(x))
        // NOTE we ensure that it only returns a Match when the result is smaller than the original
        em.MatchResult(nonIdentity.size < xs.size, a, Aggregate(f, nonIdentity))
    }

  /**
    * Simplifies a composite `Expression` by leveraging the `simplifyAggregate` method.
    * This is typically used to reduce composite mathematical expressions into their simplest form when possible.
    *
    * @return an `AutoMatcher` for `Expression` that applies the simplification logic defined in `simplifyAggregate`.
    */
  lazy val structuralMatcher: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("BiFunction: structuralMatcher") {
    case t: Aggregate =>
      em.simplifyAggregate(t)
    case x: Expression =>
      em.Miss[Expression, Expression]("Aggregate.structuralMatcher: not aggregate", x)
  }

  /**
    * Eliminates complementary terms from the current aggregate based on a specified predicate.
    *
    * The method identifies pairs of expressions within the aggregate that satisfy the provided
    * `complementaryPredicate` function and removes them, returning the remaining expressions.
    *
    * CONSIDER This is currently called only once so it could be converted to a lazy def by fixing the parameter. (#406)
    *
    * @param complementaryPredicate a function that determines whether two expressions within the
    *                               context of a provided aggregate function are complementary.
    *                               The predicate takes three arguments:
    *                               - The aggregate function (`ExpressionBiFunction`: e.g., Sum or Product).
    *                               - The first expression to evaluate (`Expression`).
    *                               - The second expression to evaluate (`Expression`).
    *                               It returns a `Boolean` indicating if the expressions are complementary.
    * @return a `Try[List[Expression]]` containing the list of expressions after removing complementary pairs
    *         identified by the predicate. If an error occurs (e.g., unsupported operation), a `Failure` is returned.
    */
  def eliminateComplementaryTerms(complementaryPredicate: (ExpressionBiFunction, Expression, Expression) => Boolean): Try[List[Expression]] = {
    val invertFunction: Double => Double = function match {
      case Sum =>
        x => Math.abs(x)
      case Product =>
        x => if x < 1 then 1 / x else x
      case _ =>
        throw new IllegalArgumentException("eliminateComplementaryTerms: Power function not supported")
    }

    // NOTE this ordering is really only appropriate when f is Sum.
    // TODO find a better way to find complementary elements. (#407)
    val magnitude: Expression => Double =
      x => invertFunction(FP.recover(x.approximation.map(_.toDouble))(ExpressionException(s"Cannot approximate $x for complementary term elimination")))

    // NOTE a term with a cell reference is not sorted by its value, which simplification does not use
    // (#1042), and which an unresolved reference does not have: it goes after the others, next to its
    // negation, so that A4 and -A4 are compared whatever A4 is (#1047).
    def withReferencesLast(x: Expression): (Int, Double, String) =
      if (x.references.isEmpty) (0, magnitude(x), "")
      else (1, 0, ExpressionMatchers.negationOf(x).getOrElse(x).render)

    val expressions = xs.sortBy(withReferencesLast)
    Try(expressions) map (sorted => Bumperator[Expression](sorted) { (x, y) => complementaryPredicate(function, x, y) }.toList)
  }

  /**
    * Attempts to retrieve a representation based on the provided context.
    * This method evaluates whether there is an applicable representation within the given context.
    *
    * @param context the context in which the representation is evaluated.
    * @return an optional `Representation` if one qualifies under the provided context; otherwise, `None`.
    */
  def maybeRep(context: Context): Option[Representation] =
    evaluate(context) flatMap (v => v.maybeRep(context))

  /**
    * Evaluates the given context to produce an optional field, leveraging the aggregate function
    * and associated evaluation logic. The method employs an iterative process to evaluate a sequence
    * of terms within the provided context while considering identity elements and context transformation rules.
    *
    * @param context the context in which the evaluation should take place. This defines the constraints
    *                and qualifications for the terms involved in the evaluation process.
    * @return an `Option[Field]` representing the result of the evaluation. Returns `None`
    *         if the evaluation cannot produce a valid field or if an invalid context is encountered.
    */
  def evaluate(context: Context): Option[Eager] = {
    val vo = xs.foldLeft(function.maybeIdentityL) {
      (ao, x) =>
        for (a <- ao; b <- x.evaluateAsIs; c <- function.applyExact(a, b)) yield c
    }
    context.qualifyingEagerValue(vo)
  }

  /**
    * Appends a new expression to the current aggregate.
    *
    * NOTE this was called `add` until 1.14.0, when `Lazy.add`, which sums, was introduced (#520):
    * for a product aggregate, appending a term multiplies.
    *
    * @param x the expression to be appended
    * @return a new Aggregate instance with the updated list of expressions
    */
  def append(x: Expression): Aggregate =
    copy(xs = xs :+ x)

  /**
    * Appends a sequence of expressions to the current aggregate.
    *
    * NOTE this was called `addAll` until 1.14.0 (#520).
    *
    * @param ys the sequence of expressions to be appended
    * @return a new Aggregate instance with the updated list of expressions
    */
  def appendAll(ys: Seq[Expression]): Aggregate =
    copy(xs = xs ++ ys)

  /**
    * Provides the terms that comprise this `CompositeExpression`.
    *
    * @return xs.
    */
  lazy val terms: Seq[Expression] = xs

  /**
    * Method to determine the depth of this Expression.
    *
    * @return the depth (an atomic expression has depth of 1, and so has an empty aggregate).
    */
  lazy val depth: Int =
    // NOTE until #944 this was max + 1, which threw for an empty aggregate.
    xs.map(_.depth).maxOption.fold(1)(_ + 1)

  /**
    * Provides an approximation of this Aggregate, if applicable.
    *
    * This method attempts to compute an approximate representation of the number
    * in the form of a `Real`, which encapsulates uncertainty or imprecision
    * in its value. If no meaningful approximation is possible for the number, it
    * returns `None`.
    *
    * @param force see `approximateUnlessExact`: an exact `Aggregate` declines unless forced,
    *              while its terms are forced either way. Forcing the terms is what keeps a mixed
    *              `Aggregate` answerable at all: `FP.sequence` fails on a single `None`, so while
    *              the terms were asked with `force` an aggregate holding one exact term declined
    *              whatever its own exactness (#731).
    * @return an `Option[Real]` containing the approximate representation
    *         of this `Number`, or `None` if no approximation is available.
    */
  def approximation(force: Boolean): Option[eager.Real] =
    approximateUnlessExact(force) {
      val identity: Eager = function.maybeIdentityL.getOrElse(Eager.zero) // NOTE should never require the default
      val vos: Seq[Option[eager.Real]] = xs map (x => x.approximation(true)) // NOTE an empty one is no real approximation, not an error: 2 + √-1 has none, yet materializes to (2+i) (#408)
      // NOTE: this used to end in `.asInstanceOf[eager.Real]`, with a TODO (#394). It threw:
      // `function.apply` is `(Eager, Eager) => Eager` and nothing obliges it to return a `Real`.
      // Aggregate(Sum, 2, 3) is the case -- the fold stays a `WholeNumber` all the way. Asking the
      // result for its own approximation is the same cure BiFunction already applies (#731).
      FP.sequence(vos) flatMap (ys => ys.foldLeft[Eager](identity)(function.apply) match {
        case r: eager.Real => Some(r)
        case e => e.approximation(true)
      })
    }

  /**
    * Method to render this Structure in a presentable manner.
    *
    * @return a String
    */
  override lazy val toString: String =
    xs.map(_.show).mkString(s"Aggregate{${function.toString},", ",", "}")
}

/**
  * Companion object for the `Aggregate` class.
  */
object Aggregate {

  /**
    * Creates an empty `Aggregate` instance using the provided binary function.
    * The resulting `Aggregate` will have an empty sequence of expressions.
    *
    * @param function the binary function used to compose the `Aggregate`.
    * @return an empty `Aggregate` instance.
    */
  def empty(function: ExpressionBiFunction): Aggregate =
    new Aggregate(function, Seq.empty)

  /**
    * Creates an instance of `Aggregate` using the given binary function and sequence of expressions.
    * Throws an `IllegalArgumentException` if the sequence of expressions is empty.
    *
    * @param function the binary function used to compose the `Aggregate`.
    * @param xs       a sequence of `Expression` objects to be aggregated.
    * @return an `Aggregate` instance composed of the binary function and the sequence of expressions.
    * @note Throws java.lang.IllegalArgumentException if the sequence of expressions is empty.
    */
  def create(function: ExpressionBiFunction, xs: Seq[Expression]): Aggregate =
    if xs.nonEmpty then
      new Aggregate(function, xs)
    else
      throw new IllegalArgumentException("total requires at least one argument (use empty if necessary)")

  /**
    * Constructs an `Aggregate` expression that applies the `Sum` operation
    * to a variable number of input expressions.
    *
    * @param xs a sequence of `Expression` instances that will be aggregated by the `Sum` operation.
    * @return an `Expression` representing the sum of the input expressions.
    */
  def total(xs: Expression*): Aggregate =
    create(Sum, xs)

  /**
    * Constructs an `Aggregate` expression that applies the `Product` operation
    * to a variable number of input expressions.
    *
    * @param xs a sequence of `Expression` instances that will be aggregated by the `Product` operation.
    * @return an `Expression` representing the product of the input expressions.
    */
  def product(xs: Expression*): Aggregate =
    create(Product, xs)

  /**
    * Processes a sequence of expressions and separates them into angles, reciprocal angles,
    * and other non-angle expressions. The method applies specific transformations to recognize
    * angles and reciprocal angles, and combines the results into a single sequence.
    *
    * @param xs the sequence of expressions (`Seq[Expression]`) to be analyzed and processed.
    *           The expressions may include angles, reciprocal angles, or other types.
    *
    * @return a sequence of processed expressions, including angles, reciprocal angles,
    *         and other non-angle expressions.
    */
  def getAnglesEtc(xs: Seq[Expression]): Seq[Expression] = {
    val angles: Seq[Expression] = xs.collect { case IsEager(Angle(n, _)) => Seq(Literal(n), Pi) }.flatten
    val others = xs.filterNot {
      case IsEager(_: Angle) => true
      case _ => false
    }
    val reciprocalAngles = others.collect { case UniFunction(IsEager(Angle(n, _)), Reciprocal) => Seq(Literal(n).reciprocal, Pi.reciprocal) }.flatten
    val nonAngles = others.filterNot {
      case UniFunction(IsEager(_: Angle), Reciprocal) => true
      case _ => false
    }
    angles ++ reciprocalAngles ++ nonAngles
  }

  /**
    * Determines whether the given sequence of expressions contains at least one
    * expression that represents a reciprocal angle.
    *
    * @param xs the sequence of `Expression` objects to analyze.
    *           Each `Expression` may represent an angle, a reciprocal angle,
    *           or another type of mathematical expression.
    *
    * @return `true` if the sequence contains a reciprocal angle, otherwise `false`.
    */
  def hasReciprocalAngles(xs: Seq[Expression]): Boolean =
    xs.exists {
      case UniFunction(IsEager(_: Angle), Reciprocal) => true
      case _ => false
    }

  /**
    * Determines whether the given sequence of expressions contains at least one
    * expression that represents an angle.
    *
    * @param xs the sequence of `Expression` objects to analyze. Each `Expression`
    *           may represent an angle or another type of mathematical expression.
    *
    * @return `true` if the sequence contains at least one expression that represents an angle,
    *         otherwise `false`.
    */
  def hasAngles(xs: Seq[Expression]): Boolean =
    xs.exists {
      // NOTE this must say as Literal: do not replace with IsEager.
      case Literal(_: Angle, _) => true
      case _ => false
    }
}
