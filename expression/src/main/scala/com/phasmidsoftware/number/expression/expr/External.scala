/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.core.CellReference.Resolver
import com.phasmidsoftware.number.algebra.core.{CellReference, Context, RestrictedContext, Valuable}
import com.phasmidsoftware.number.algebra.eager.Approximate
import com.phasmidsoftware.number.algebra.eager.{Eager, Real}
import com.phasmidsoftware.number.core.inner.{PureNumber, Representation}
import com.phasmidsoftware.number.expression.expr.Expression.em

import scala.util.Try

/**
  * A value defined outside the expression, such as the spreadsheet cell "A2" or "Sheet2!A2" (#1037).
  *
  * The expression does not hold the value. It holds the reference and the `resolve` function
  * that whoever parsed the formula supplied, and it asks `resolve` for the value when it is
  * evaluated. The value may be eager, or it may be lazy, such as the formula in another cell.
  *
  * NOTE equality and hashing see only the reference, because `resolve` is in a second parameter
  * list. So two parses of "A1 - A1" are equal, and the difference simplifies to zero, whatever
  * `resolve` each was given.
  *
  * NOTE a reference is named and protected, so a composite that contains one stays symbolic:
  * simplification leaves "A1 + 1" as it is rather than replacing it with the value it has now.
  * The value is used only when the expression is evaluated or materialized.
  *
  * NOTE `evaluateAsIs`, like every lazy value of an `Expression`, is computed once. A tree does not
  * see a change to the value it refers to after it has been evaluated, so a spreadsheet should
  * parse a formula again to recalculate it.
  *
  * NOTE the library does not detect a circular reference. A resolver that can be asked for a cell
  * whose formula refers back to it must keep track of what it is resolving and answer `None`.
  *
  * @param reference the reference.
  * @param resolve   how to look up the value of the reference.
  */
case class External(reference: CellReference)(resolve: Resolver) extends AtomicExpression {

  /**
    * The value of the reference now, if it has one.
    *
    * @return `Some` value, or `None` if the reference does not resolve.
    */
  def resolved: Option[Valuable] = resolve(reference)

  /**
    * Evaluates the value the reference resolves to.
    * An eager value must qualify for the context; a lazy one is simplified and evaluated in it.
    *
    * @param context the context in which to evaluate.
    * @return `Some` value, or `None` if the reference does not resolve, or its value does not qualify.
    */
  def evaluate(context: Context): Option[Eager] = resolved.flatMap {
    case x: Eager =>
      Option.when(context.valuableQualifies(x))(x)
    case x: Expression =>
      x.simplify.evaluate(context)
    case x =>
      Try(x.materialize).toOption.collect { case e: Eager if context.valuableQualifies(e) => e }
  }

  /**
    * The approximation of the value the reference resolves to.
    *
    * @param force true if an exact value must be approximated too.
    * @return `Some` approximation, or `None` if the reference does not resolve or its value cannot be approximated.
    */
  def approximation(force: Boolean): Option[Real] = resolved.flatMap {
    case x: Approximate => x.approximation(force)
    case _ => None
  }

  // NOTE these properties describe the value the reference has now, as a composite's do, and are
  // false (or `None`) where it has none. Until #1051 they were always false, which stood for "do not
  // simplify with this value"; that is asked of `references` now, in the rules that rewrite a formula
  // on the strength of a value: the `IsZero` and `IsUnity` extractors among them.

  /**
    * @return true if the reference has a value now and it is exact.
    */
  def isExact: Boolean = evaluateAsIs.exists(_.isExact)

  /**
    * @return true if the reference has a value now and it is zero.
    */
  def isZero: Boolean = evaluateAsIs.exists(_.isZero)

  /**
    * @return true if the reference has a value now and it is one.
    */
  def isUnity: Boolean = evaluateAsIs.exists(_.isUnity)

  /**
    * The sign of the value, or 0 where it is not known, as a composite answers.
    */
  lazy val signum: Int = evaluateAsIs.map(_.signum).getOrElse(0)

  /**
    * The representation of the value, as a composite answers.
    *
    * @param context the context.
    * @return `Some` representation, or `None` if the reference has no value that qualifies for `context`.
    */
  def maybeRep(context: Context): Option[Representation] =
    evaluate(context).flatMap(_.maybeRep(context))

  /**
    * The value as a `Double`, where it is exact and a pure number, as a composite answers.
    */
  def maybeDouble: Option[Double] =
    Option.when(isExact)(evaluate(RestrictedContext(PureNumber)).flatMap(_.maybeDouble)).flatten

  /**
    * @return the reference as it is written, such as "Sheet2!A2".
    */
  lazy val render: String = reference.render

  /**
    * @return the reference as it is written, such as "Sheet2!A2".
    */
  lazy val maybeName: Option[String] = Some(reference.render)

  /**
    * @return true: the name is what the formula says, so it is kept.
    */
  override def protectedName: Boolean = true

  /**
    * A reference never simplifies.
    */
  def simplifyAtomic: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("External:simplifyAtomic") {
    e => em.Miss[Expression, Expression]("External: a reference does not simplify", e)
  }
}

object External {

  /**
    * A reference that resolves to nothing, as the parser builds where it was given no resolver.
    *
    * @param reference the reference.
    * @return an unresolved `External`.
    */
  def unresolved(reference: CellReference): External = External(reference)(CellReference.unresolved)

  /**
    * A copy of `x` with each reference that resolves replaced by its value, for evaluation only (#1059).
    *
    * The formula itself keeps its references, so it stays symbolic and its `references` come from
    * the parsed tree. The copy is simplified as the written-out formula would be: with A5 = A6 = e,
    * `A5 - A6` becomes `e - e`, which cancels, where the two references could not.
    *
    * NOTE an eager value goes in through `Expression.apply`, so e becomes the constant `E` and 𝛑 `Pi`,
    * as the parser writes them. A lazy value, such as another cell's formula, goes in as it is, with
    * its own references substituted. A reference that does not resolve stays, so evaluation fails and
    * names it, as before. A value that a rule might read is never seen by simplification of the
    * formula itself, so #1051's concern (A1 * B2 with A1 = 0 dropping B2) does not arise.
    *
    * @param x the expression.
    * @return `x` itself where it has no references, otherwise the copy.
    */
  private[expr] def substitute(x: Expression): Expression = x match {
    case e: External =>
      e.resolved match {
        case Some(v: Eager) => Expression(v)
        case Some(v: Expression) => substitute(v)
        case Some(v) => Try(v.materialize).toOption.collect { case m: Eager => Expression(m) }.getOrElse(e)
        case None => e
      }
    case _ if x.references.isEmpty =>
      x
    case UniFunction(y, f) =>
      UniFunction(substitute(y), f)
    case BiFunction(a, b, f) =>
      BiFunction(substitute(a), substitute(b), f)
    case Aggregate(f, xs) =>
      Aggregate(f, xs.map(substitute))
    case Euler(r, θ) =>
      Euler(substitute(r), substitute(θ))
    case _ =>
      x
  }
}
