/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.core

import cats.Show

/**
  * Trait representing a renderable entity that can be presented to the user as a string.
  * Any class or trait that extends `Renderable` should provide an implementation of `render`
  * to define how the entity will be rendered.
  *
  * NOTE that `render` differs from `toString` in that the latter is intended to be used for debugging
  * purposes, whereas the former is intended to be used for presentation to the user.
  *
  * NOTE that there is also a `render` method declared in `NumberLike` (`core` module).
  */
trait Renderable {

  /**
    * Method to render this `Valuable` for presentation to the user.
    * NOTE to implementors: never ever invoke `this.toString` in your implementation lest you get a StackOverflow.
    *
    * @return a String
    */
  def render: String
}

/**
  * Companion object of `Renderable`, which exists to declare the `Show` rule for this module in
  * ONE place (#755).
  *
  * #732 established the rule -- every `cats.Show` goes through `render`, because `render` parses
  * back and `show` does not -- and left it declared once per type, sixteen times, each of them the
  * same line. Two declarations of one rule are what #732 was: `InversePower` had two `Show`
  * instances that agreed, which left it with none the compiler would accept, and `NumberLike` and
  * `Number` had two that disagreed. A rule declared once cannot do either.
  */
object Renderable {

  /**
    * The one `Show` instance for every `Renderable` in this module. `render` dispatches, so each
    * type still shows itself.
    *
    * NOTE why this is PARAMETERIZED rather than a plain `Show[Renderable]`: `cats.Show[T]` is
    * INVARIANT. The variance lives on `Show.ContravariantShow[-T]`, which `Show` extends without
    * inheriting it, so a `Show[Renderable]` is not a `Show[WholeNumber]` and `summon` fails with
    * "No given instance of type cats.Show[WholeNumber]". That was measured, after assuming the
    * opposite; it is the reason the seven per-type instances in this module looked necessary.
    *
    * NOTE this coexists with a more specific instance, which wins on specificity without
    * ambiguity -- measured with `showAngle` still live. So a type that one day needs to show
    * itself differently can simply declare its own, and nothing here has to change.
    *
    * @tparam A any `Renderable`, including `Renderable` itself.
    * @return a `Show` that renders.
    */
  given showRenderable[A <: Renderable]: Show[A] = Show.show(_.render)
}
