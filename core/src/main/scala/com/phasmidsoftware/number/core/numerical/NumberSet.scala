/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{PureNumber, SquareRoot, Value}

/**
  * Trait to define the set in which a Number has membership.
  * Examples of sets are Z (the integers) and R (the real numbers).
  */
sealed trait NumberSet {
  /**
    * The super-set of this set, if any.
    *
    * NOTE this records the chain C ⊃ R ⊃ Q ⊃ Z ⊃ N and nothing consults it. `isMember` used to,
    * through `isMemberOfSuperSet`, which was removed in 1.13.0 (#682) because it never decided
    * anything -- see `isMember`.
    */
  val maybeSuperSet: Option[NumberSet]

  /**
    * The method to be used when trying to determine if x belongs to this set.
    *
    * NOTE on exactness. Until #682 this scaladoc promised an `isExact` conjunct that the code has
    * never had, and `Q.isMember(Number("9.5*"))` was true as a result. It is now false, but not
    * because a conjunct was added here: `Q`, `Z` and `N` are defined in terms of `isRational`,
    * `isInteger` and `toBigInt`, and a fuzzy Number no longer has an `Int` or `Rational` nominal
    * value for those to match. See the INVARIANT in `FuzzyNumber.apply`.
    *
    * So a fuzzy Number is a member of R and of no smaller set, which is the right answer for a
    * measurement. An outright `x.isExact &&` here would instead leave it in no set at all.
    *
    * NOTE on the super-set conjunct, removed in 1.13.0 (the second half of #682). This read
    * `isMemberOfSuperSet(x) && belongsToSetExclusively(x)`, and the first half never decided
    * anything: `isMemberOfSuperSet` was `maybeSuperSet forall (_.isMemberOfSuperSet(x))`, which
    * recursed into ITSELF rather than into `isMember`, so it walked up to C -- whose
    * `maybeSuperSet` is None -- and returned true for every value and every set. Recursing into
    * `isMember` instead would NOT have been the fix: it would ask `C.isMember(x)` of every number,
    * which is false for everything real, and nothing would belong to any set. The notion of a
    * super-set chain does not fit a partition into EXCLUSIVE sets, which is what C, R, Q, Z and N
    * are here, and `belongsToSetExclusively` already carries the whole decision. Removing it was a
    * binary break, which is why it waited for a release that could take one.
    *
    * @param x a NumberLike object.
    * @return true if it belongs to this set.
    */
  def isMember(x: NumberLike): Boolean = belongsToSetExclusively(x)

  /**
    * (Internal) method to determine if x is a member of this set, and of no subsets.
    *
    * @param x a NumberLike object.
    * @return true if it's a member of this set.
    */
  def belongsToSetExclusively(x: NumberLike): Boolean
}

/**
  * The set of complex numbers.
  */
case object C extends NumberSet {
  val maybeSuperSet: Option[NumberSet] = None

  def belongsToSetExclusively(x: NumberLike): Boolean =
    x.asNumber exists {
      x =>
        x.rep == SquareRoot && Value.signum(x.nominalValue) < 0 ||
            x.normalize.isComplex
    }
}

/**
  * The set of real numbers.
  */
case object R extends NumberSet {
  val maybeSuperSet: Option[NumberSet] = Some(C)

  def belongsToSetExclusively(x: NumberLike): Boolean = x.asNumber exists (x => !x.normalize.isComplex && !x.scale(PureNumber).isRational && !x.scale(PureNumber).isInteger)
}

/**
  * The set of Rational numbers.
  */
case object Q extends NumberSet {
  val maybeSuperSet: Option[NumberSet] = Some(R)

  def belongsToSetExclusively(x: NumberLike): Boolean = x.asNumber exists (_.isRational)
}

/**
  * The set of integers.
  */
case object Z extends NumberSet {
  val maybeSuperSet: Option[NumberSet] = Some(Q)

  def belongsToSetExclusively(x: NumberLike): Boolean = x.asNumber exists (x => x.isInteger && x <= Number(0))
}

/**
  * The set of natural numbers, aka the counting numbers.
  */
case object N extends NumberSet {
  val maybeSuperSet: Option[NumberSet] = Some(Z)

  def belongsToSetExclusively(x: NumberLike): Boolean = x.asNumber flatMap (_.toBigInt) exists (x => x > BigInt(0))
}
