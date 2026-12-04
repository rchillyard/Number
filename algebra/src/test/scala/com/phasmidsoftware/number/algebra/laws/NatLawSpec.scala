package com.phasmidsoftware.number.algebra.laws

import algebra.laws.RingLaws
import com.phasmidsoftware.number.algebra.eager.Nat
import org.scalacheck.{Arbitrary, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers
import org.typelevel.discipline.scalatest.FunSuiteDiscipline

/**
  * Discipline-based algebra-laws testing for `Nat`, which declares a `Semiring` -- the right
  * choice, since the naturals have no additive inverse.
  *
  * See `AngleLawSpec` for why there were no law specs in this module before 1.12.0 (#668).
  */
class NatLawSpec
  extends AnyFunSuite
  with Checkers
  with FunSuiteDiscipline {

  // NOTE the range is tiny on purpose. `Nat` is Peano-encoded as nested `Succ`, and its derived
  // case-class `toString` recurses once per unit, so a few thousand is enough to overflow the
  // stack merely by printing a counterexample -- and the multiplication laws square these values.
  // Twenty is ample to exercise a semiring; the representation is what limits it, not the laws.
  implicit val arbitraryNat: Arbitrary[Nat] = Arbitrary {
    Gen.chooseNum(0, 20).map(Nat(_))
  }

  // NOTE `Nat` declares a `Semiring`, but only its additive half can be checked, and that is a
  // fact about the representation rather than about the laws. `combineAllOption` multiplies a
  // generated list of values, and in Peano form the product is that many nested `Succ` objects:
  // a six-element list of values under 20 produced about 7.2 million of them and exhausted the
  // heap. No generator range fixes it, because the list length is generated too. Addition is
  // linear and stays small, so the additive monoid is checked in full.
  checkAll("Nat", RingLaws[Nat].additiveCommutativeMonoid)
}
