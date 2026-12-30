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
trait Renderable:

  /**
    * Method to render this `Valuable` for presentation to the user.
    * NOTE to implementors: never ever invoke `this.toString` in your implementation lest you get a StackOverflow.
    *
    * @return a String
    */
  def render: String

  /**
    * Render this value in at most `width` characters: the method for a table, or any other place
    * where every entry must fit the same space (#950).
    *
    * Everything counts toward the width: the sign, the decimal point, an exponent such as `E-07`,
    * and the fuzz, whether marked (`*`) or stated (`(15)`, `±0.66%`). The result is never padded:
    * alignment is the table's business.
    *
    * - With `decimal`, an exact rational is written as its exact decimal where that fits, its repeating
    *   digits in angle brackets: 22/7 in 20 characters is `3.<142857>` (#1079). The plain grammar reads it back.
    * - The value's own rendering is used where it fits: `render` if `decimal` is false, else the
    *   rendering of `approximate`.
    * - Otherwise a Gaussian fuzz is stated in brackets, with the digits `Fuzziness.statedUncertainty` gives
    *   or else one, the value rounded to match: 3.1415927(12) in 12 characters is `3.141593(1)` (#1073). Only where the
    *   bracket follows a decimal place, since `68(1)` would read back as a product.
    * - Otherwise it is written as a decimal with as many significant digits as fit, positionally or
    *   in scientific notation, whichever keeps more: 123456789 in eight characters is `1.2*E+08`. Where
    *   both keep the same digits, the notation `Notation.useScientific` would choose is used.
    * - A decimal that is not the exact value is marked with an asterisk, which claims a `Box` of half
    *   a unit in the last place shown. So a fuzzy value is never shown to more places than its fuzz
    *   allows, `Fuzziness.markedPlaces` of its half-width; a Gaussian's half-width is taken to be
    *   that of the `Box` with the same σ, σ√3 (#203).
    * - A value with no decimal form, such as `i` or `(1+2i)`, is shown as it renders, where that fits (#1080),
    *   and otherwise without its outer parentheses: `(1+2i)` in 5 characters is `1+2i`.
    * - Where nothing fits, the result is `width` hash signs, as a spreadsheet shows a cell too narrow
    *   for its number.
    * - A width counts characters, not UTF-16 units: `⅓𝛑` is two characters.
    *
    * NOTE this is what `Approximate` implements, and every eager value and every `Expression` is one. The
    * default here, for a value that is neither, has only `render` to go on: it shows that where it fits,
    * else without its outer parentheses, else hash signs. Until 1.16.0 the whole of it was here (#1026).
    *
    * {{{
    *   ⅓ in 8:          0.<3>
    *   1/97 in 8:       0.01031*     (its period of 96 digits does not fit)
    *   ⅓𝛑 in 4, symbolic (decimal = false): ⅓𝛑
    *   12345.678* in 10: 12345.678*   (positional keeps more digits here than 1.2345678*E+04)
    *   -1.2E+30 in 3:    ###
    * }}}
    *
    * @param width   the most characters the result may have; at least one.
    * @param decimal true (the default) for a decimal, as a table of numbers wants; false to allow a
    *                symbolic rendering such as `π/3` or `√2`, where it fits.
    * @return a String of at most `width` characters.
    */
  def render(width: Int, @scala.annotation.unused decimal: Boolean = true): String =
    require(width > 0, s"Renderable.render: width must be positive: $width")
    Renderable.fitting(render, width) orElse Renderable.unwrapped(render).flatMap(Renderable.fitting(_, width)) getOrElse "#" * width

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
object Renderable:

  /**
    * `s`, if it has at most `width` characters (#950).
    *
    * NOTE characters, not UTF-16 units: 𝛑 is one character but two units.
    */
  private[algebra] def fitting(s: String, width: Int): Option[String] = Option.when(s.codePointCount(0, s.length) <= width)(s)

  /**
    * `s` without its outer parentheses, if one pair encloses the whole of it: `(1+2i)` is `1+2i` (#1080).
    * The parentheses are there for the value inside an expression; standing alone, `1+2i` reads back as the same value.
    */
  private[algebra] def unwrapped(s: String): Option[String] =
    val inner = s.drop(1).dropRight(1)
    val depths = inner.scanLeft(0)((d, c) => if c == '(' then d + 1 else if c == ')' then d - 1 else d)
    Option.when(s.length > 2 && s.head == '(' && s.last == ')' && depths.forall(_ >= 0) && depths.last == 0)(inner)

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

