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
  * The branch has been put back and measured six times now, and it has failed for a DIFFERENT
  * reason each time. Five of those reasons are fixed; the one that remains is recorded below with
  * its counterexamples, because the standing lesson of this spec is that the obvious reading of a
  * law failure here has been wrong more often than it has been right.
  *
  * Fixed, in order: a `Real` carried a `Double` (#666, and 1.13.0 gave `Real` a `Rational` value,
  * #689); the two routes to a product left the fuzz in different styles (#680); a dyadic operation
  * contributed nothing for its own rounding (#702); converting an exact `WholeNumber` or
  * `RationalNumber` to a `Real` went through a `Double` and truncated, so the GROUPING decided
  * where the truncation landed (#707); and `Eq` compared how a fuzz was WRITTEN rather than what it
  * said, so `x * one` and `x` were unequal whenever the generator had made `x` absolute (#704, the
  * `AbsoluteFuzz(5.0E-14)` against `RelativeFuzz(5.63E-17)` of a value of 887.6 that this NOTE used
  * to quote); and scaling a `Real` by a pure number left an absolute fuzz unchanged while the
  * value moved (#710, below).
  *
  * The MULTIPLICATIVE laws now pass in full, which took one more fix after #704. `consistent
  * remove` and `consistent division` compare `div(a, b)` against `times(a, reciprocal(b))`, and
  * `div` by an exact divisor went through `Real.*(Rational)`, which was
  * `copy(value = value * factor)` -- the fuzz carried across a scaled value unchanged. For
  * `Real(905.3124821405427 +- AbsoluteFuzz(5.0E-14, Box)) / WholeNumber(174495)` that left the
  * result claiming 5.0E-14 where the other route said `RelativeFuzz(5.5229548897612455E-17)`,
  * i.e. 2.9E-19 -- wider by the divisor, 174495. Fixed as #710 by deleting the special case:
  * scaling by a pure number is a multiplication, and the ring's `times` already states a
  * product's fuzz correctly.
  *
  * ONE reason remains, and it is why `Real` is still absent from the generator above.
  * ADDITIVE associativity fails on about one run in three, and the two sides differ in the SHAPE
  * and in the fourth significant digit of the magnitude:
  *
  * Real(-399.01845702219275 +- AbsoluteFuzz(5.5E-13, Trapezoid(5.0E-14, 5.0E-13)))
  *   ?== Real(-399.01845702219275 +- AbsoluteFuzz(2.9011491975882014E-13, Gaussian))
  *
  * Real(-179.91377557513345 +- AbsoluteFuzz(4.0926763859362254E-14, Gaussian))
  *   ?== Real(-179.91377557513345 +- AbsoluteFuzz(4.08248290463863E-14, Gaussian))
  *
  * Convolution is associative; `Fuzziness.applyRules` is not. Its three tiers choose a different
  * branch depending on the RATIO of the two terms, so `(a+b)+c` and `a+(b+c)` meet different ratios
  * and come out as a Trapezoid one way and a Gaussian the other. That is #706's territory -- the
  * model is right and the rules on top of it are what is not. It is the LAST of the six reasons
  * this branch has been kept out; put `Real` back when it is fixed, and run this spec repeatedly
  * rather than once.
  *
  * NOTE 2 the default `PropertyCheckConfiguration` is `minSuccessful = 10`, which is too few to
  * mean anything here: with a third branch in the generator most properties would never draw a
  * `Real` at all. Every measurement quoted above was made at 200, and the additive one fails at
  * about two runs in three even there -- an earlier version of this NOTE said it passed every run,
  * on the strength of two runs. Raise it, and run it repeatedly, before believing this spec.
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

  // NOTE see NOTE 2 in the class scaladoc: the default of 10 is too few to mean anything here.
  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 200)

  checkAll("Number", RingLaws[Number].additiveCommutativeMonoid)
  checkAll("Number", RingLaws[Number].multiplicativeGroup)
}
