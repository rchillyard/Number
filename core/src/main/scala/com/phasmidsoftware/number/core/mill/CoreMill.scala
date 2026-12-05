/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.mill

import com.phasmidsoftware.number.core.mill.{MillParser, ShuntingYardParser}

import scala.util.Try

/**
  * Trait to define the behavior of a "mill."
  *
  * NOTE the rename half of #286 is done: `Stack` is `ListMill`, since it is a `CoreMill` backed by a
  * `List` and the stack-like thing is the trait it implements, not the implementation. The other
  * half -- extracting push, pop and isEmpty as a shared `Stack[A]` -- is left, because it is not a
  * rename: this file and `expression.mill.Mill` are near-duplicates differing almost only in their
  * item type, so the extraction is the decision about THAT, which #396 investigated and recorded.
  *
  */
trait CoreMill extends Iterable[CoreMillItem] {
  self =>

  /**
    * Method to create a new Mill with x on the "top".
    *
    * @param x an Item.
    * @return a Mill with the top = x and the rest the same as this.
    */
  def push(x: CoreMillItem): CoreMill

  /**
    * Method to remove an element from the top of this Mill.
    *
    * @return a tuple consisting of the top element wrapped in Some, and the new Mill without that element.
    */
  def pop: (Option[CoreMillItem], CoreMill)

  /**
    * Method to evaluate this Mill.
    *
    * @return a tuple consisting of an Expression wrapped in Some, and the new Mill that's left behind.
    */
  def evaluate: Option[CoreMillExpression]

  /**
    * Method required by Iterable[Item].
    *
    * @return an Iterator[Item].
    */
  lazy val iterator: Iterator[CoreMillItem] = {
    // NOTE using a var here, but the entire concept of an iterator pretty much requires mutability.
    var mill = this

    new Iterator[CoreMillItem] {
      /**
        * @return the value of mill.nonEmpty
        */
      def hasNext: Boolean = mill.nonEmpty

      /**
        * @return the next item and update the mill variable.
        */
      def next(): CoreMillItem = {
        val (xo, m) = mill.pop
        mill = m
        xo.get // NOTE this call to get is protected by the hasNext method. That's the way iterators are.
      }
    }
  }
}

/**
  * A case class to represent a stack of Items, providing behavior of Mill.
  *
  * @param stack a List[Item] which will represent the stack.
  */
case class ListMill(stack: List[CoreMillItem]) extends CoreMill {
  /**
    * Method to push an Item on to this ListMill.
    *
    * @param x an Item.
    * @return a Mill with the top = x and the rest the same as this.
    */
  def push(x: CoreMillItem): CoreMill = ListMill(x :: stack)

  /**
    * Method to pop an Item from this ListMill.
    *
    * @return a tuple consisting of the top element wrapped in Some, and the new Mill without that element.
    */
  lazy val pop: (Option[CoreMillItem], CoreMill) = stack match {
    case Nil => (None, Empty) // NOTE: in practice, this will never occur
    case h :: Nil => (Some(h), Empty)
    case h :: t => (Some(h), ListMill(t))
  }

  /**
    * @return false.
    */
  override lazy val isEmpty: Boolean = false

  /**
    * Method to evaluate this Mill.
    *
    * @return an Option[Expression]: Some(x) assuming this Mill is not empty and that there are no irregularities.
    * @note Throws MillException logic error when the Mill is not fully consumed or the optional expression is None.
    */
  lazy val evaluate: Option[CoreMillExpression] = evaluateInternal match {
    case (xo, Empty) => xo
    case (_, m) => throw MillException(s"evaluate: logic error: remaining stack is not empty: $m")
  }

  /**
    * Evaluate this ListMill recursively.
    * We pop the top element from this Mill.
    * If it yields an Expression x with an empty Mill,
    * then we return the expression, appropriately wrapped, together with an empty Mill;
    * if it yields Item x with a non-empty Mill, then we invoke evaluate1(x) on the mill.
    *
    * Typically, the mill returned will be empty when a fully-formed (legal) stack is fully evaluated.
    *
    * @return a tuple consisting of an Expression wrapped in Some, and the new Mill that's left behind.
    * @note Throws MillException this Mill is empty or some other logic error occurred.
    */
  lazy val evaluateInternal: (Option[CoreMillExpression], CoreMill) = pop match {
    case (Some(Expr(e)), Empty) => (Some(e), Empty)
    case (Some(x), m: ListMill) => m.evaluate1(x)
    case (None, _) => throw MillException(s"evaluate: this stack is empty")
    case (_, _) => throw MillException(s"evaluate: logic error: $this") // NOTE: improbable
  }

  /**
    * Evaluate this Mill with one additional parameter (x).
    *
    * @param x any Item.
    * @return if x is Dyadic, then we pop the next expression from this Mill, and invoke evaluate2;
    *         if x is Monadic, then we evaluate this Mill and apply x to it;
    *         if x is an expression, then we return it, wrapped in Some, along with this;
    *         otherwise, we throw an exception.
    *
    * @note Throws MillException x is not supported.
    */
  private def evaluate1(x: CoreMillItem): (Option[CoreMillExpression], CoreMill) =
    x match {
      case d: Dyadic => evaluateDyadic(d)
      case o: Monadic => evaluateMonadic(o)
      case Expr(e) => (Some(e), this)
      case Clr => (None, Empty)
      case Noop => evaluateInternal
      case Swap => evaluateSwap
      case x => throw MillException(s"evaluate1: $x not a supported CoreMillItem")
    }

  /**
    * Method to evaluate this Mill by applying the monadic operator f to its value.
    *
    * @param f the monadic operator to apply to this Mill.
    * @return a tuple of optional expression and a Mill which is the same as this Mill but with the top
    *         item replaced by the f(top).
    *
    * @note Throws MillException this Mill is empty.
    */
  private def evaluateMonadic(f: Monadic): (Option[CoreMillExpression], CoreMill) = evaluateInternal match {
    case (Some(e), m) =>
      val expression = calculateMonadic(f, e)
      m.push(Expr(expression)).asInstanceOf[ListMill].evaluateInternal
    case (None, _) => throw MillException(s"evaluateMonadic: $this is empty")
  }

  /**
    * Method to evaluate this Mill by applying the monadic operator f to its value.
    * Pops the next expression e (may not be an operator) from this Mill and invokes
    * evaluate2(f, e) on the remaining Mill.
    *
    * @param f the dyadic operator to apply to this Mill.
    * @return a tuple of optional expression and a Mill which is the same as this Mill but with the top two items
    *         replaced by the f(top, next).
    *
    * @note Throws MillException malformed stack.
    */
  private def evaluateDyadic(f: Dyadic): (Option[CoreMillExpression], CoreMill) = {
    def inner(e: CoreMillExpression, m: CoreMill) = m match {
      case Empty => throw MillException(s"evaluateDyadic: malformed stack (expression should be followed by non-empty stack): $this")
      case m: ListMill => m.evaluate2(f, e)
    }

    pop match {
      case (Some(Expr(e)), m) => inner(e, m)
      case (Some(i), m) => m.push(i) match {
        case n: ListMill => n.evaluateInternal match {
          case (Some(e), m) => inner(e, m)
          case _ => throw MillException(s"evaluateDyadic: logic error): $f, $n")
        }
        case Empty => throw MillException(s"evaluateDyadic: malformed stack (expression should be followed by non-empty stack): $this")
      }
      case _ => throw MillException(s"evaluateDyadic: malformed stack (expression should be followed by non-empty stack): $this")
    }
  }

  /**
    * Evaluate this Mill with two additional parameters: f and x.
    * The expression formed by applying f and x to this Mill is pushed onto this Mill and
    * the result is (recursively) evaluated.
    *
    * @param f a Dyadic operator.
    * @param x an Expression.
    * @return this Mill is evaluated and, assuming a valid result, calculateDyadic is invoked on f, x, and the resulting expression
    *         is pushed to this and the resulting Mill is (recursively) evaluated;
    *         if the result of evaluating this is not valid, we throw an exception.
    *
    * @note Throws MillException this did not evaluate to an expression.
    */
  private def evaluate2(f: Dyadic, x: CoreMillExpression): (Option[CoreMillExpression], CoreMill) =
    evaluateInternal match {
      case (Some(e), m) =>
        val expression = calculateDyadic(f, x, e)
        m.push(Expr(expression)).asInstanceOf[ListMill].evaluateInternal
      case (None, _) =>
        throw MillException(s"evaluate2: logic error: $this did not evaluate to an expression")
    }

  /**
    * Calculate the Expression based the Monadic operator applied to x.
    *
    * @param f the monadic operator.
    * @param x the expression to be operated on.
    * @return an Expression which is f(x).
    * @note Throws MillException operator f is not supported.
    */
  private def calculateMonadic(f: Monadic, x: CoreMillExpression) = f match {
    case Chs => x * TerminalExpression(-1)
    case Inv => x.reciprocal
    case Sqrt => x.sqrt
    case Ln => x.ln
    case Exponent => x.exp
    case Sin => x.sin
    case Cos => x.cos
    case _ => throw MillException(s"calculateMonadic: $f not supported")
  }

  /**
    * Calculate the Expression based the Dyadic operator f applied to x1 and x2.
    *
    * NOTE the operands are applied in the order f(x2, x1), not f(x1, x2). This mill is an RPN
    * stack, so `x1` is the operand popped first, which is the one written second: in "42 37 -",
    * x1 is 37 and x2 is 42, and the answer is 42 - 37. Every case below follows that, which is
    * why the non-commutative ones read back-to-front (#287).
    *
    * @param f  the dyadic operator.
    * @param x1 the expression popped first, written second in the input.
    * @param x2 the expression popped second, written first in the input.
    * @return an Expression which is f(x2, x1)
    */
  private def calculateDyadic(f: Dyadic, x1: CoreMillExpression, x2: CoreMillExpression) = f match {
    case Multiply => x2 * x1
    case Add => x2 + x1
    case Subtract => x2 + x1.negate
    case Divide => x2 * x1.reciprocal
    case Power => x2 ∧ x1
  }

  private def evaluateSwap = {
    val (zo, m) = pop
    val (yo, n) = m.pop
    val result: Option[(Option[CoreMillExpression], CoreMill)] = (for (z <- zo; y <- yo; x = n.push(z).push(y)) yield x).map {
      case mill: ListMill => mill.evaluateInternal
      case _ => throw MillException(s"evaluateSwap: logic error")
    }
    result match {
      case Some((eo, m)) => eo -> m
      case None => throw MillException(s"evaluateSwap: logic error")
    }
  }

  override lazy val toString: String = s"""ListMill(${stack.mkString(", ")})"""
}

/**
  * Empty Mill definition.
  */
case object Empty extends CoreMill {
  /**
    * Create a new ListMill with x on it.
    *
    * @param x an Item.
    * @return a ListMill with just one element (x).
    */
  def push(x: CoreMillItem): CoreMill = ListMill(List(x))

  /**
    * @return (None, Empty)
    */
  lazy val pop: (Option[CoreMillItem], CoreMill) = (None, Empty)

  /**
    * Overriding the isEmpty method of IterableOnceOps.
    * NOTE: don't worry about Codacy complaint: it's just that this object is called "Empty."
    *
    * @return true.
    */
  override lazy val isEmpty: Boolean = true

  /**
    * @return None.
    */
  lazy val evaluate: Option[CoreMillExpression] = None
}

object CoreMill {
  /**
    * Empty Mill value.
    *
    * @return Empty
    */
  val empty: CoreMill = Empty

  /**
    * Method to take a sequence of Items and create an appropriate Mill.
    *
    * @param xs a comma-separated sequence of Item.
    * @return an appropriate Mill.
    */
  def apply(xs: CoreMillItem*): CoreMill = if (xs.isEmpty) Empty else ListMill(xs.reverse.to(List))

  /**
    * Alternative method of creating a Mill from a list of Items.
    *
    * @param items sequence of Item.
    * @return a new Mill.
    */
  def create(items: Seq[CoreMillItem]): CoreMill = items.foldLeft(CoreMill.empty)((m, x) => m.push(x))

  /**
    * Method to parse a String in RPN (may extend over multiple lines) into a Mill.
    *
    * @param w the input String.
    * @return a Mill, wrapped in Try.
    */
  def parse(w: String): Try[CoreMill] = MillParser.parseMill(w)

  /**
    * Method to parse a String in infix notation (may extend over multiple lines) into a Mill.
    *
    * @param w the input String.
    * @return a Mill, wrapped in Try.
    */
  def parseInfix(w: String): Try[CoreMill] = ShuntingYardParser.parseInfix(w)
}

case class MillException(s: String) extends Exception(s)