/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.misc

/**
  * The behavior of an immutable LIFO stack of `A`.
  *
  * `push`, `pop` and `isEmpty` are the contract; `iterator` is concrete, because it needs nothing
  * but `pop`.
  *
  * This was the second half of #286, which extracted all four from two near-duplicate mills,
  * `core.mill.CoreMill` and `expression.mill.Mill`. **#760 then removed `core.mill`**, so
  * `Mill` (in `algebra.grammar.mill` since #768) is the only implementation left, and the duplication this trait was
  * lifted out of no longer exists. It stays because it is the honest statement of what a mill is
  * underneath, and because the obligation runs the other way now: anything that would be a second
  * mill has a contract to implement rather than a file to copy.
  *
  * It lives in `core.misc` because that is the dependency-free utility layer and because
  * `expression` must be able to see it: the module graph is `core <- algebra <- expression`, so
  * shared code belongs in the lowest module that needs it (the principle #396 settled on). With
  * `core.mill` gone that placement is no longer forced, but it is still where a container that
  * depends on nothing belongs.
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
    * requires of `Mill`. It is concrete here because it needs nothing but `pop`: unfold the
    * stack until `pop` has nothing left to give.
    *
    * NOTE both mills built an anonymous `Iterator` around a `var`, under a comment saying that
    * "the entire concept of an iterator pretty much requires mutability". It does not:
    * `Iterator.unfold` carries the state. The `.get` each copy needed went with it, and so did
    * the obligation to keep `hasNext` and `next()` agreeing about emptiness -- here the empty
    * case IS the `None` branch.
    *
    * NOTE it must be a `def`. `Iterable` asks for a FRESH iterator on each traversal, so a
    * `lazy val` memoizes one and hands every traversal after the first an exhausted iterator.
    * `core.mill.CoreMill` declared it that way and `Mill` did not, which is the kind of
    * divergence two copies of one method produce: measured on the two mills while they both
    * existed, `CoreMill(a, b).toList` was `List(b, a)` the first time and `List()` the second,
    * and `.size` was 0 (#700). `CoreMill` was removed by #760, and it is worth knowing that
    * BOTH of the defects #700 turned up were in that copy rather than in this one.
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
