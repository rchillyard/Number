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
  * between them -- that is what #512 was. `Real` is deliberately absent, and the reason has
  * changed twice, so it is worth stating precisely.
  *
  * It used to be that a `Real` carried a `Double`, so the laws would have been asking about the
  * fuzz model rather than about `Number`'s algebra -- #666, now fixed, and 1.13.0 also gave
  * `Real` a `Rational` value (#689). It was then measured again and blamed on #680. #680 is now
  * fixed too, and the branch was put back a third time. It still does not pass, and the reason
  * has split cleanly in two, which is worth recording because neither half is about `Number`.
  *
  * The MULTIPLICATIVE identities fail on STYLE, and will go on doing so:
  *
  * Real(-561.2739668882343 +- RelativeFuzz(8.908305560153733E-17, Box))
  *   ?== Real(-561.2739668882343 +- AbsoluteFuzz(5.0E-14, Box))
  *
  * the same uncertainty twice, since 8.9E-17 of 561.27 is 5.0E-14. #680 settled that a product is
  * stated in relative space and a sum in absolute space, and that both routes to a product agree;
  * what it does NOT do, and was never going to, is make a value's style independent of the last
  * operation applied to it. `x * one` is a product and `x` is whatever the generator made, so
  * `==` compares a relative fuzz with an absolute one. Making the laws pass therefore needs
  * equality to compare the QUANTITY rather than the representation, which is a question about
  * `Eq`, not about the fuzz model.
  *
  * ADDITIVE associativity fails on MAGNITUDE, which is a different thing again:
  *
  * Real(-263656246.94069247898164231611477523042 +- RelativeFuzz(1.3830568571526464E-17, Box))
  *   ?== Real(-263656246.940692473251003001461322 +- RelativeFuzz(1.3830568571526464E-17, Box))
  *
  * Same style, same fuzz, values differing by 5.7E-9 where the stated fuzz covers 3.6E-9. #666's
  * floor bounds a single result by its own representation; it does not accumulate over a chain of
  * operations, because a dyadic operation contributes nothing for its own rounding. That is #702.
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
