/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.core.CellReference.Resolver
import com.phasmidsoftware.number.algebra.core.{Approximate, CellReference, Context, Valuable}
import com.phasmidsoftware.number.algebra.eager.{Eager, Real}
import com.phasmidsoftware.number.core.inner.Representation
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
      Try(x.materialize).toOption.filter(context.valuableQualifies)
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

  /**
    * @return false: a reference is a formula's name for a value, not a value the formula knows.
    */
  def isExact: Boolean = false

  /**
    * @return false, so that no identity rule replaces the reference with what it refers to now.
    */
  def isZero: Boolean = false

  /**
    * @return false, so that no identity rule replaces the reference with what it refers to now.
    */
  def isUnity: Boolean = false

  /**
    * The sign of the value, or 0 where it is not known, as a composite answers.
    */
  lazy val signum: Int = evaluateAsIs.map(_.signum).getOrElse(0)

  /**
    * @return `None`: the representation is the value's, which is not known until evaluation.
    */
  def maybeRep(context: Context): Option[Representation] = None

  /**
    * @return `None`, as for any value that is not exact.
    */
  def maybeDouble: Option[Double] = None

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
}
