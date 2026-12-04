package com.phasmidsoftware.number.algebra.laws

import algebra.laws.RingLaws
import com.phasmidsoftware.number.algebra.eager.{Number, RationalNumber, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalacheck.{Arbitrary, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers
import org.typelevel.discipline.scalatest.FunSuiteDiscipline

/**
  * Discipline-based algebra-laws testing for `Number`, the trait over `WholeNumber`,
  * `RationalNumber` and `Real`. It declares an `AdditiveCommutativeMonoid` and a
  * `MultiplicativeGroup`.
  *
  * See `AngleLawSpec` for why there were no law specs in this module before 1.12.0 (#668).
  *
  * NOTE the generator mixes `WholeNumber` and `RationalNumber`, because `Number`'s whole job is
  * to dispatch across representations and the interesting failures live on the boundaries
  * between them -- that is what #512 was. `Real` is deliberately absent: a `Real` carries a
  * `Double` and optional fuzz, and the laws would then be asking a question about the fuzz model
  * rather than about `Number`'s algebra, which is #666.
  */
class NumberLawSpec
  extends AnyFunSuite
  with Checkers
  with FunSuiteDiscipline {

  implicit val arbitraryNumber: Arbitrary[Number] = Arbitrary {
    val genWhole: Gen[Number] =
      Gen.chooseNum[Long](-1000000L, 1000000L).map(x => WholeNumber(BigInt(x)))

    val genRational: Gen[Number] = for {
      n <- Gen.chooseNum[Long](-1000000L, 1000000L).map(BigInt(_))
      d <- Gen.chooseNum[Long](1L, 1000000L).map(BigInt(_))
    } yield RationalNumber(Rational(n, d))

    Gen.frequency(
      5 -> genWhole,
      5 -> genRational
    )
  }

  checkAll("Number", RingLaws[Number].additiveCommutativeMonoid)
  checkAll("Number", RingLaws[Number].multiplicativeGroup)
}
