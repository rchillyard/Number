/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.Fuzziness
import com.phasmidsoftware.number.core.inner.{PureNumber, Representation, Value}

/**
  * Trait to define the behavior of things that are number-like.
  *
  * CONSIDER extending Ordered[NumberLike] (#359)
  *
  * NOTE: since 1.12.0 (#653) this trait has exactly one implementor, `trait Numerical`, so
  * `NumberLike` and `Numerical` now describe the same set of values. `Rational` was the other
  * one, and was the only `NumberLike` outside the numeric tower; nothing used it through this
  * trait. Whether the two should therefore be merged is a question in its own right and has
  * not been decided — see #653.
  */
trait NumberLike {

  /**
    * Method to determine what `Representation`, if there is such, this `NumberLike` object is based on.
    * Unlike context, a `None` result is not permissive.
    *
    * @return an optional `Representation`.
    */
  def maybeRep: Option[Representation]

  /**
    * Method to determine if this NumberLike object is exact.
    * For instance, Number.pi is exact, although if you converted it into a PureNumber, it would no longer be exact.
    *
    * @return true if this NumberLike object is exact in the context of No representation, else false.
    */
  def isExact: Boolean

  /**
    * Method to represent this `NumberLike` object as an optional Number.
    * The result will be defined if:
    * (1) we do not lose precision and
    * (2) this object is not complex.
    *
    * NOTE: to force this as a Number, use convertToNumber in the companion Object.
    *
    * NOTE this stays `Option[Number]`, which #360 asked to widen to `Option[Field]` or
    * `Option[RealField]`. It was declined in 1.13.0 after measuring: every caller in main code
    * goes on to use a method only `Number` has (`isRational`, `toBigInt`, `fuzz`, `atan`...), so
    * a wider type would only be unwrapped again at every call site.
    *
    * NOTE: this declaration was once described here as what ties `core.inner` to
    * `core.numerical`, because `Rational` extended `NumberLike` and so had to see `Number`.
    * That was measured in 1.12.0 and was wrong (#653): `Rational` no longer extends this trait,
    * and `{core.inner, core.numerical}` is a cycle regardless, because
    * `Rational.convertToNumber` returns a `Number` and is applied throughout the codebase.
    * So #360 should be decided on what `asNumber` ought to return and on nothing else; the
    * layering never did depend on it.
    *
    * @return a Some(x) if this is a Number; otherwise return None.
    */
  def asNumber: Option[FuzzyNumber]

  /**
    * Converts this `NumberLike` object into an optional `java.lang.Number` provided that the conversion can be
    * performed without loss of precision.
    *
    * The method determines whether the current `NumberLike` object can be represented as a `java.lang.Number`
    * by leveraging the `asNumber` method and further evaluating certain conditions:
    * - If the `NumberLike` object is an `ExactNumber` and its representation is `PureNumber`, the result
    * is converted using `Value.asJavaNumber`.
    * - If the `NumberLike` object is a `FuzzyNumber` with a `wiggle` value below a specified tolerance,
    * the result is also converted using `Value.asJavaNumber`.
    * - In all other cases, `None` is returned.
    *
    * @return an optional `java.lang.Number` representation of this object. The result is `Some(java.lang.Number)`
    *         if the conversion is successful under the stated conditions; otherwise, `None`.
    */
  def asJavaNumber: Option[java.lang.Number] =
    asNumber match {
      case Some(FuzzyNumber(x, PureNumber, None)) =>
        Value.asJavaNumber(x)
      // #361: the threshold is a RATIO, and `wiggle` is a ratio on a relative fuzz but a
      // half-width in the value's own units on an absolute one -- so this test used to compare
      // whichever of the two the fuzz happened to be written in against the one that is a ratio.
      // `relativeWiggleAt` normalizes at this number's value first, which is what carries the
      // units, so the comparison is now made in a stated dimension or not made at all. A fuzz
      // with no relative form -- a fuzz on an exact zero -- is no longer claimed to be exact,
      // which is the conservative answer for a conversion whose whole contract is losslessness.
      case Some(n@FuzzyNumber(x, PureNumber, Some(z))) if isRelativelyExact(n, z) =>
        Value.asJavaNumber(x)
      case _ => None
    }

  /**
    * True if `z`, read as a proportion of `n`, is below one assumed relative ULP -- that is, if
    * the fuzz is no larger than the noise a `Double` carries anyway, so that handing the value
    * out as a `java.lang.Number` loses nothing that was there to lose.
    *
    * @param n the number the fuzz belongs to, which is what carries the units.
    * @param z the fuzz.
    * @return true if the fuzz is negligible in relative terms; false if it is not, and false if
    *         it has no relative form at all.
    */
  private def isRelativelyExact(n: FuzzyNumber, z: Fuzziness[Double]): Boolean =
    n.toNominalDouble
            .flatMap(v => z.relativeWiggleAt(v))
            .exists(_ < Fuzziness.AssumedRelativeUlp)

  /**
    * Method to render this NumberLike in a presentable manner.
    *
    * @return a String
    */
  def render: String

  /**
    * Method to show this NumberLike in a human-friendly manner.
    * Subclasses may override for prettier output (vulgar fractions, dropped trailing zeros, etc.).
    * The default falls back to render.
    *
    * NOTE this is NOT what `cats.Show` uses; every `Show` instance in this library goes through
    * `render` (#732). The division is that **`render` is meant to be read back and `show` is
    * not**: measured over fourteen values, every `render` round-trips through `Number.apply`
    * while `show`'s percentage form -- `0.785±2%` for a value rendering `0.785(16)` -- does not
    * parse at all. That freedom is what `show` is FOR, and it is also why a typeclass that a
    * library reaches for when printing should not be routed here.
    *
    * @return a String
    */
  def show: String = render

  /**
    * Method to determine the NumberSet, if any, to which this NumberLike object belongs.
    * NOTE that we don't yet support H, the quaternions.
    *
    * NOTE a fuzzy number belongs to R, not to nothing. It is a measurement rather than a point,
    * so it cannot be claimed by Q, Z or N -- `Number("9.5*")` is no more 19/2 than it is 9.50 --
    * but R is the honest answer for it rather than None. Until #682 this read "None if it doesn't
    * belong to any (for example, it is fuzzy)", which the code has never done.
    *
    * @return Some(numberSet), or None if it belongs to none of C, R, Q, Z and N.
    */
  def memberOf: Option[NumberSet] =
    Seq(C, R, Q, Z, N).find(set => set.isMember(this))

  /**
    * Method to determine if this NumberLike object is a member of the given set.
    *
    * @param set the candidate NumberSet.
    * @return true if this is exact and belongs to set.
    */
  def memberOf(set: NumberSet): Boolean = set.isMember(this)
}

/**
  * Companion object for the `NumberLike` class.
  *
  * This object provides typeclass instances and utility methods for working with `NumberLike`.
  */
object NumberLike {

  import cats.Show

  /**
    * **Every `Show` instance in this library goes through `render`** (#732).
    *
    * This one went through `show` until #732, and it was the only one of sixteen that did, so the
    * string a call site got was decided by the STATIC TYPE of the value there rather than by the
    * value: `Show[NumberLike]` wins by implicit scope for anything typed as `NumberLike`, while
    * `Show[Number]` has to be imported from `CatsKernel`. `Number("0.785(16)")` showed as
    * `0.785±2%` through the first and `0.785(16)` through the second.
    *
    * **The rule is `render` rather than `show`, and the deciding fact is that `render` parses
    * back.** Measured over fourteen values: every `render` round-trips through `Number.apply`,
    * and `show`'s percentage form does not parse at all. `show` is free to be prettier precisely
    * because nothing has to read it again; `Show` is the typeclass a library reaches for when it
    * prints a value, so the output a library produces should be output this library can consume.
    * `show` remains available as a method for anyone who wants the friendlier form on purpose.
    *
    * **It is also the ONLY `Show` for a `NumberLike` now** (#757). `CatsKernel` declared five more
    * -- `exactNumberShow`, `numberShow`, `realShow`, `fieldShow`, `complexShow` -- each of them
    * this same line, and #755 did the same collapse for `algebra` in `Renderable`'s companion.
    * Nothing outside `core`'s own tests used any of the five: deleting them broke four lines in
    * `CatsKernelSpec` and nothing else in any module.
    *
    * NOTE why this is PARAMETERIZED rather than a plain `Show[NumberLike]`: `cats.Show[T]` is
    * INVARIANT. The variance lives on `Show.ContravariantShow[-T]`, which `Show` extends without
    * inheriting it, so a `Show[NumberLike]` is NOT a `Show[Number]` and `summon` fails. That is
    * the whole reason there were six of these; it was measured for #755 after assuming the
    * opposite. A more specific instance still wins, with no ambiguity, so a type that needs to
    * show itself differently may still declare its own.
    *
    * NOTE `Rational` keeps its own instance in `CatsKernel`, and must: it stopped being a
    * `NumberLike` at #653, so nothing here would serve it.
    *
    * @tparam A any `NumberLike`, including `NumberLike` itself.
    * @return a `Show` that renders.
    */
  given showNumberLike[A <: NumberLike]: Show[A] = Show.show(_.render)
}