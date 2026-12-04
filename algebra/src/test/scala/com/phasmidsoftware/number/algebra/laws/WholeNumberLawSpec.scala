package com.phasmidsoftware.number.algebra.laws

import algebra.laws.RingLaws
import com.phasmidsoftware.number.algebra.eager.WholeNumber
import org.scalacheck.{Arbitrary, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers
import org.typelevel.discipline.scalatest.FunSuiteDiscipline

/**
  * Discipline-based algebra-laws testing for `WholeNumber`, which declares a `CommutativeRing`.
  *
  * See `AngleLawSpec` for why there were no law specs in this module before 1.12.0 (#668).
  */
class WholeNumberLawSpec
  extends AnyFunSuite
  with Checkers
  with FunSuiteDiscipline {

  implicit val arbitraryWholeNumber: Arbitrary[WholeNumber] = Arbitrary {
    Gen.chooseNum[Long](-1000000L, 1000000L).map(x => WholeNumber(BigInt(x)))
  }

  checkAll("WholeNumber", RingLaws[WholeNumber].commutativeRing)
}
