package com.phasmidsoftware.number.algebra.laws

import algebra.laws.RingLaws
import com.phasmidsoftware.number.algebra.eager.RationalNumber
import com.phasmidsoftware.number.core.inner.Rational
import org.scalacheck.{Arbitrary, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers
import org.typelevel.discipline.scalatest.FunSuiteDiscipline

/**
  * Discipline-based algebra-laws testing for `RationalNumber`, which declares a `Field`.
  *
  * See `AngleLawSpec` for why there were no law specs in this module before 1.12.0 (#668).
  *
  * NOTE the generator never produces a percentage. `RationalNumber` carries a `percentage` flag
  * that changes both rendering and `normalize`, and whether the field operations are meant to
  * preserve it is a separate question (#510), not one these laws should be deciding.
  */
class RationalNumberLawSpec
  extends AnyFunSuite
  with Checkers
  with FunSuiteDiscipline {

  implicit val arbitraryRationalNumber: Arbitrary[RationalNumber] = Arbitrary {
    val genWhole: Gen[RationalNumber] =
      Gen.chooseNum(-1000000, 1000000).map(i => RationalNumber(Rational(i)))

    val genFraction: Gen[RationalNumber] = for {
      n <- Gen.chooseNum[Long](-1000000L, 1000000L).map(BigInt(_))
      d <- Gen.chooseNum[Long](1L, 1000000L).map(BigInt(_))
    } yield RationalNumber(Rational(n, d))

    Gen.frequency(
      3 -> genWhole,
      7 -> genFraction
    )
  }

  checkAll("RationalNumber", RingLaws[RationalNumber].field)
}
