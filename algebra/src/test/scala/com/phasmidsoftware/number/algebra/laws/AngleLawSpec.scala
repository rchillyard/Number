package com.phasmidsoftware.number.algebra.laws

import algebra.laws.RingLaws
import com.phasmidsoftware.number.algebra.eager.Angle
import com.phasmidsoftware.number.core.inner.Rational
import org.scalacheck.{Arbitrary, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers
import org.typelevel.discipline.scalatest.FunSuiteDiscipline

/**
  * Discipline-based algebra-laws testing for `Angle`, which declares itself an
  * `AdditiveCommutativeGroup` -- the circle group, as its own scaladoc says.
  *
  * NOTE this is one of the first law specs in the `algebra` module (#668). Until 1.12.0 there were
  * none, and not because nobody wrote them: the module had no `scalacheck`,
  * `discipline-scalatest` or `algebra-laws` on its test classpath, because `.dependsOn(core)` is
  * compile-scoped. A `checkAll` here could not have compiled. See the NOTE beside the module in
  * `build.sbt`.
  *
  * NOTE the generator deliberately mixes the two representations an `Angle` can hold.
  * `Angle(Int)` gives a `WholeNumber`-backed angle and `Angle(Rational)` with a non-unit
  * denominator gives a `RationalNumber`-backed one, and it is addition ACROSS that boundary that
  * #512 got wrong: `Angle.pi + Angle.piBy2` threw while `Angle.piBy2 + Angle.pi` succeeded. A
  * generator drawing from one representation only would pass against the unfixed code. Measured
  * on the commit before that fix, this spec fails 11 of its 22 properties, the first counterexample
  * being `Angle(WholeNumber(0)) + Angle(RationalNumber(-4/3))`.
  */
class AngleLawSpec
  extends AnyFunSuite
  with Checkers
  with FunSuiteDiscipline {

  implicit val arbitraryAngle: Arbitrary[Angle] = Arbitrary {
    // Whole multiples of pi: these are WholeNumber-backed.
    val genWhole: Gen[Angle] =
      Gen.chooseNum(-8, 8).map(Angle(_))

    // Simple fractions of pi: these are RationalNumber-backed.
    val genRational: Gen[Angle] = for {
      n <- Gen.chooseNum[Long](-16L, 16L).map(BigInt(_))
      d <- Gen.oneOf(2, 3, 4, 6, 8, 12).map(BigInt(_))
    } yield Angle(Rational(n, d))

    // The wrap-around points, drawn often and on purpose. An angle is normalized onto a single
    // turn, so the interesting arithmetic is at the seam, and a uniform generator reaches it only
    // by luck: in one measured run the associativity property failed and in the next, on identical
    // code, it passed, because the seed happened not to produce a sum of exactly +/- pi.
    val genBoundary: Gen[Angle] =
      Gen.oneOf(Angle(1), Angle(-1), Angle(2), Angle(-2), Angle(0))

    Gen.frequency(
      2 -> genWhole,
      2 -> genRational,
      3 -> genBoundary
    )
  }

  checkAll("Angle", RingLaws[Angle].additiveCommutativeGroup)
}
