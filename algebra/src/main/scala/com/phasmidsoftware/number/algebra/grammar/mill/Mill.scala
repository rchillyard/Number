/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar.mill

import com.phasmidsoftware.number.algebra.eager.Structure
import com.phasmidsoftware.number.algebra.grammar.MathAlgebra
import com.phasmidsoftware.number.core.misc.Stack

import scala.util.Try

/**
  * Trait to define the behavior of a "mill."
  *
  * NOTE #286 is complete in both halves: `Stack` is `ListMill` (the rename), and `push`, `pop`,
  * `isEmpty` and `iterator` are declared once, on `core.misc.Stack` (the extraction).
  *
  * NOTE this is the ONLY mill now. It used to have a near-duplicate, `core.mill.CoreMill`, which
  * differed almost only in `CoreMillItem` for `Item`; #700 asked what to do about that and #760
  * answered it, by removing the other copy. Nothing in the library had called it, and both
  * defects #700 found -- a memoized `iterator` and a test that asserted nothing -- were in it.
  *
  * NOTE the mill is the RPN grammar's machine, and it is generic over what it builds (#768): it
  * evaluates through a `MathAlgebra[E]`, as `PlainGrammar` and `LaTeXGrammar` parse through one.
  * It used to build a small tree of its own, `mill.Expression`, which `Expression.parse`
  * converted into a real `Expression`; now `evaluate[Expression]` builds that directly, and
  * `evaluate[Double]` or `evaluate[Rendering]` build something else from the same mill. That is
  * also what let it move down from `expression` to `algebra`, which untied the old
  * `expression.mill`/`expression.parse` cycle: the parsers and the mill are one package now.
  */
trait Mill extends Iterable[Item] with Stack[Item] {
  self =>

  /**
    * Method to create a new Mill with x on the "top".
    *
    * @param x an Item.
    * @return a Mill with the top = x and the rest the same as this.
    */
  def push(x: Item): Mill

  /**
    * Method to remove an element from the top of this Mill.
    *
    * @return a tuple consisting of the top element wrapped in Some, and the new Mill without that element.
    */
  def pop: (Option[Item], Mill)

  /**
    * Method to evaluate this Mill, through the given algebra.
    *
    * The items are taken in the order they were written, from the bottom of the stack to the top,
    * as an RPN calculator takes its keystrokes.
    *
    * @param algebra the constructors for the result.
    * @tparam E the type of the result.
    * @return the one value left on the stack, wrapped in Some; or None if there is none.
    * @note Throws MillException if an operator lacks operands, or more than one value is left.
    */
  def evaluate[E](using algebra: MathAlgebra[E]): Option[E] =
    Mill.evaluate(iterator.toList.reverse)

  // NOTE `iterator`, which is what Iterable[Item] requires, is inherited from Stack: it needs
  // nothing but pop, so there was no reason for each mill to carry its own.
}

/**
  * A case class to represent a stack of Items, providing behavior of Mill.
  *
  * @param stack a List[Item] which will represent the stack.
  */
case class ListMill(stack: List[Item]) extends Mill {
  /**
    * Method to push an Item on to this ListMill.
    *
    * @param x an Item.
    * @return a Mill with the top = x and the rest the same as this.
    */
  def push(x: Item): Mill = ListMill(x :: stack)

  /**
    * Method to pop an Item from this ListMill.
    *
    * @return a tuple consisting of the top element wrapped in Some, and the new Mill without that element.
    */
  def pop: (Option[Item], Mill) = stack match {
    case Nil =>
      (None, Empty) // NOTE: in practice, this will never occur
    case h :: Nil =>
      (Some(h), Empty)
    case h :: t =>
      (Some(h), ListMill(t))
  }

  /**
    * @return false.
    */
  override def isEmpty: Boolean = false

  override def toString: String = s"""ListMill(${stack.mkString(", ")})"""
}

/**
  * Empty Mill definition.
  */
case object Empty extends Mill {
  /**
    * Create a new ListMill with x on it.
    *
    * @param x an Item.
    * @return a ListMill with just one element (x).
    */
  def push(x: Item): Mill = ListMill(List(x))

  /**
    * @return (None, Empty)
    */
  def pop: (Option[Item], Mill) = (None, Empty)

  /**
    * Overriding the isEmpty method of IterableOnceOps.
    * NOTE: don't worry about Codacy complaint: it's just that this object is called "Empty."
    *
    * @return true.
    */
  override def isEmpty: Boolean = true
}

object Mill {
  /**
    * Empty Mill value.
    *
    * @return Empty
    */
  val empty: Mill = Empty

  /**
    * Method to take a sequence of Items and create an appropriate Mill.
    *
    * @param xs a comma-separated sequence of Item.
    * @return an appropriate Mill.
    */
  def apply(xs: Item*): Mill =
    if (xs.isEmpty) Empty else ListMill(xs.reverse.to(List))

  /**
    * Alternative method of creating a Mill from a list of Items.
    *
    * @param items sequence of Item.
    * @return a new Mill.
    */
  def create(items: Seq[Item]): Mill =
    items.foldLeft(Mill.empty)((m, x) => m.push(x))

  /**
    * Evaluate a sequence of items, in the order they were written, through the given algebra.
    *
    * Each operand is pushed; each operator pops what it needs and pushes its result; Swap
    * exchanges the top two values, Clr discards them all, and Noop does nothing.
    *
    * NOTE this replaces a recursive evaluation that popped from the top of the mill, pushed each
    * intermediate result back on as an item, and needed two casts to do it (#394). Taken bottom
    * up, the values have a stack of their own, of E, and the items never have to hold one.
    *
    * NOTE the dyadic operators take their operands in the order f(x2, x1): x1 is the value popped
    * first, which is the one written second. In "42 37 -", x1 is 37 and x2 is 42, and the answer
    * is 42 - 37 (#287, #396).
    *
    * @param items   the items, first-written first.
    * @param algebra the constructors for the result.
    * @tparam E the type of the result.
    * @return the one value left, wrapped in Some; or None if there is none.
    * @note Throws MillException if an operator lacks operands, or more than one value is left.
    */
  private def evaluate[E](items: List[Item])(using algebra: MathAlgebra[E]): Option[E] = {
    def monadic(f: Monadic, x: E): E = f match {
      case Chs => algebra.negate(x)
      case Inv => algebra.reciprocal(x)
      case Sqrt => algebra.squareRoot(x)
      case Ln => algebra.ln(x)
      case Exponent => algebra.exp(x)
      case Sin => algebra.sine(x)
      case Cos => algebra.cosine(x)
      case _ => throw MillException(s"evaluate: $f not supported")
    }

    def dyadic(f: Dyadic, x1: E, x2: E): E = f match {
      case Multiply => algebra.product(x2, x1)
      case Add => algebra.sum(x2, x1)
      case Subtract => algebra.sum(x2, algebra.negate(x1))
      case Divide => algebra.product(x2, algebra.reciprocal(x1))
      case Power => algebra.power(x2, x1)
      case _ => throw MillException(s"evaluate: $f not supported")
    }

    def step(stack: List[E], item: Item): List[E] = (item, stack) match {
      case (Operand(x), _) => algebra.number(Structure(x)) :: stack
      case (f: Monadic, x :: rest) => monadic(f, x) :: rest
      case (f: Dyadic, x1 :: x2 :: rest) => dyadic(f, x1, x2) :: rest
      case (Swap, x1 :: x2 :: rest) => x2 :: x1 :: rest
      case (Clr, _) => Nil
      case (Noop, _) => stack
      case (f@(_: Monadic | _: Dyadic | Swap), _) =>
        throw MillException(s"evaluate: malformed stack: $f needs more operands than the ${stack.size} it has")
      case (x, _) =>
        throw MillException(s"evaluate: $x not a supported Item")
    }

    items.foldLeft(List.empty[E])(step) match {
      case Nil => None
      case x :: Nil => Some(x)
      case xs => throw MillException(s"evaluate: logic error: ${xs.size} values remain on the stack: ${xs.reverse.mkString(", ")}")
    }
  }

  /**
    * Method to parse a String in RPN (may extend over multiple lines) into a Mill.
    *
    * @param w the input String.
    * @return a Mill, wrapped in Try.
    */
  def parse(w: String): Try[Mill] =
    MillParser.parseMill(w)

  /**
    * Method to parse a String in infix notation (may extend over multiple lines) into a Mill.
    *
    * @param w the input String.
    * @return a Mill, wrapped in Try.
    */
  def parseInfix(w: String): Try[Mill] =
    ShuntingYardParser.parseInfix(w)
}

case class MillException(s: String) extends Exception(s)