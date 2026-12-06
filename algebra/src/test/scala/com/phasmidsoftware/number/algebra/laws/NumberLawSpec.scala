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
  * `Real` a `Rational` value (#689). Measured again with a fuzzy `Real` branch in the generator:
  * the ADDITIVE laws now pass, which is #666's floor doing its work, and five MULTIPLICATIVE ones
  * fail, including `leftIdentity`. The failure is not about magnitude:
  *
  * Real(-0.001 +- RelativeFuzz(1.0E-11, Box)) ?== Real(-0.001 +- AbsoluteFuzz(1.0E-14, Box))
  *
  * Those are the same uncertainty -- 1.0E-14 / 0.001 is 1.0E-11 -- written in different styles.
  * Multiplying by one changed the style and `==` compares styles literally. That is #680, the two
  * multiply routes leaving the fuzz in different shapes, so the branch stays out until #680 is
  * settled rather than because of anything about `Real`'s algebra.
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
