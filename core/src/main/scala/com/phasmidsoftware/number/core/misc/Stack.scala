/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.misc

/**
  * The behavior of an immutable LIFO stack of `A`.
  *
  * This is the second half of #286: `push`, `pop` and `isEmpty` are declared here once, rather
  * than separately on `core.mill.CoreMill` and `expression.mill.Mill`, which are near-duplicates
  * differing almost only in their item type.
  *
  * It lives in `core.misc` because that is the dependency-free utility layer and because
  * `expression` must be able to see it: the module graph is `core <- algebra <- expression`, so
  * shared code belongs in the lowest module that needs it (the principle #396 settled on).
  *
  * `push`, `pop` and `isEmpty` are the contract; `iterator` is concrete, because it needs nothing
  * but `pop` and so had no business being written twice.
  *
  * NOTE beyond `iterator` this is a contract rather than a reduction of the duplication: both
  * mills still carry their own copy of the RPN evaluator. Whether those should become one
  * parameterised implementation, or whether one of the two should be retired, is the larger
  * question that #700 records.
  *
  * @tparam A the element type.
  */
trait Stack[A] {

  /**
    * Method to create a new Stack with x on the "top".
    *
    * @param x an element.
    * @return a Stack with the top = x and the rest the same as this.
    */
  def push(x: A): Stack[A]

  /**
    * Method to remove an element from the top of this Stack.
    *
    * @return a tuple consisting of the top element wrapped in Some, and the new Stack without
    *         that element; for an empty Stack, the element is None.
    */
  def pop: (Option[A], Stack[A])

  /**
    * Method to determine if this Stack has no elements.
    *
    * @return true if there is nothing to pop.
    */
  def isEmpty: Boolean

  /**
    * Method to iterate over this Stack from the top down, which is also what `Iterable[A]`
    * requires of the two mills that implement this trait. It is concrete here because it needs
    * nothing but `pop`: unfold the stack until `pop` has nothing left to give.
    *
    * NOTE both mills built an anonymous `Iterator` around a `var`, under a comment saying that
    * "the entire concept of an iterator pretty much requires mutability". It does not:
    * `Iterator.unfold` carries the state. The `.get` each copy needed went with it, and so did
    * the obligation to keep `hasNext` and `next()` agreeing about emptiness -- here the empty
    * case IS the `None` branch.
    *
    * NOTE it must be a `def`. `Iterable` asks for a FRESH iterator on each traversal, so a
    * `lazy val` memoizes one and hands every traversal after the first an exhausted iterator.
    * `CoreMill` declared it that way and `Mill` did not, which is the kind of divergence two
    * copies of one method produce: measured on the two mills before this was extracted,
    * `CoreMill(a, b).toList` was `List(b, a)` the first time and `List()` the second, and
    * `.size` was 0 (#700).
    *
    * @return an Iterator[A] which yields the elements in last-in-first-out order.
    */
  def iterator: Iterator[A] =
    Iterator.unfold[A, Stack[A]](this) {
      s =>
        s.pop match {
          case (Some(x), t) => Some(x -> t)
          case (None, _) => None
        }
    }
}
