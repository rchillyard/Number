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
  * fixed too, and the branch was put back a third time. The reason it still did not pass split
  * cleanly in two, and one half has since been fixed.
  *
  * The MULTIPLICATIVE identities fail on STYLE, and will go on doing so until #704:
  *
  * Real(887.6071178026477 +- RelativeFuzz(5.633122920845831E-17, Box))
  *   ?== Real(887.6071178026477 +- AbsoluteFuzz(5.0E-14, Box))
  *
  * the same uncertainty twice, since 5.6E-17 of 887.6 is 5.0E-14. #680 settled that a product is
  * stated in relative space and a sum in absolute space, and that both routes to a product agree;
  * what it does NOT do, and was never going to, is make a value's style independent of the last
  * operation applied to it. `x * one` is a product and `x` is whatever the generator made, so
  * `==` compares a relative fuzz with an absolute one. Making the laws pass therefore needs
  * equality to compare the QUANTITY rather than the representation, which is a question about
  * `Eq`, not about the fuzz model. That is #704, and it is the only thing now keeping `Real` out
  * of the generator above.
  *
  * ADDITIVE associativity used to fail as well, and this NOTE blamed #702 for it. That was wrong,
  * and worth recording because the measurement that settled it is the one to repeat on the next
  * law failure. The two sides differed in the 12th digit while each claimed a fuzz of around
  * 1E-17, which looks like an understated accumulation -- but neither side was the exact rational
  * sum, and their difference lay far INSIDE the fuzz the operands already carried. So it was never
  * a magnitude failure: it was two different numbers. The cause was the conversion of an exact
  * `WholeNumber` or `RationalNumber` to a `Real` going through a `Double`, which truncated, so the
  * GROUPING decided where the truncation landed. #702 could not have fixed it, since `Real`'s ring
  * instance adds `Rational`s and never reaches `Fuzziness.dyadicFuzziness` at all. Fixed as #707,
  * and `NumberSpec` now pins that sum in both groupings.
  *
  * NOTE 2 the default `PropertyCheckConfiguration` is `minSuccessful = 10`. With a third branch in
  * the generator most properties would never draw a `Real` at all, so a green run here would mean
  * very little. The measurements quoted above were made at `minSuccessful = 200`, where the
  * additive laws pass every run and the multiplicative ones fail every run. Raise it before
  * believing this spec about a branch it samples thinly.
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
