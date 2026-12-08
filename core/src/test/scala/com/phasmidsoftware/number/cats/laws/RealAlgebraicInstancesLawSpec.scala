package com.phasmidsoftware.number.cats.laws

import algebra.laws.RingLaws
import com.phasmidsoftware.number.cats.CatsKernel.*
import com.phasmidsoftware.number.cats.{RealAlgebraicInstances => RA}
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical.NumericField
import org.scalacheck.{Arbitrary, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers
import org.typelevel.discipline.scalatest.FunSuiteDiscipline

/**
  * Discipline-based algebra-laws testing: verify that the `algebra.ring` instances of `NumericField`
  * defined in `RealAlgebraicInstances` satisfy the laws they claim.
  *
  * NOTE until 1.12.0 this file checked **nothing**. Both `checkAll` calls were commented out, one
  * of them under a TODO about the field laws (#245), and with them commented the spec compiled and
  * ran zero properties, so nothing here was reporting that the laws were unverified. The
  * `commutativeRing` call below is live now and passes all 41 of its properties.
  *
  * Two things had to be true before it could be turned on, and both are worth recording.
  *
  * NOTE 1, the generator. It used to include a `genFuzzyReal` branch, one draw in ten, and with it
  * **additive associativity fails**: adding two exact integers to a fuzzy double moved the value
  * from about -6.8 to about 740558, and the fuzz stayed at the `AbsoluteFuzz(1.7E-14)` it was
  * given at the smaller magnitude -- some 7000 times finer than one ULP at the larger one. `(a+b)+c`
  * and `a+(b+c)` then landed on adjacent doubles and the stated uncertainty was far too small to
  * cover the gap. That is the same family of defect as #657: a fuzz that does not account for an
  * error it should. It is a question about the fuzz model and not about `NumericField`'s algebra, so the
  * generator is restricted to exactly-representable values and the question was filed as #666.
  *
  * #666 is fixed -- a fuzz can no longer be finer than half an ULP of the Double it is written in
  * -- and the branch was put back to prove it. It does NOT pass, and the measurement is worth
  * recording because the reason has moved. Over repeated runs the ADDITIVE laws hold and the
  * MULTIPLICATIVE ones fail intermittently, on seeds rather than every time, and never on width.
  * (The additive half holds HERE, where the values are small; the sibling spec in `algebra`
  * reaches values around 2.6E8 and sees additive associativity fail on magnitude, which is #702.)
  *
  *   466539 ?== FuzzyNumber(466539.00000000006, AbsoluteFuzz(3.79E-10, Trapezoid))
  *   FuzzyNumber(7.50511555737922E10,  AbsoluteFuzz(154330.7454806264))
  *     ?== FuzzyNumber(7.505115557379222E10, AbsoluteFuzz(154330.74548062644))
  *
  * In the first the fuzz is 3.79E-10 against a gap of 6E-11, and in the second it is 154330
  * against a gap of 2E-5: both are many times wider than the difference they are asked to cover.
  * What differs is the SHAPE of the two sides -- an exact Int against a FuzzyNumber in the first,
  * two fuzz magnitudes differing in their last bits in the second -- and `Eq` compares those
  * literally.
  *
  * #680 has since been fixed, and it is NOT what this branch was waiting for. #680 was about the
  * two routes to a product disagreeing on style; `CatsKernel.fuzzEq` is structural equality over
  * kind, shape and magnitude, so it separates values that differ in none of those ways that
  * matter and in every way that does not. What this needs is an `Eq` that compares the quantity,
  * which is the same conclusion the sibling `NumberLawSpec` reaches from the other direction.
  * The branch stays out for that reason rather than for #680's.
  *
  * NOTE 2, serialization. `GroupLaws` include a "can serialize and deserialize" property, and it
  * threw `InvalidClassException: ExactNumber; no valid constructor`: `GeneralNumber` is an abstract
  * class with constructor parameters and was not `Serializable`, so Java serialization had no
  * no-arg constructor to call on the first non-serializable superclass. `trait Number` now extends
  * `Serializable`, which is one word and is right on its own merits. `Rational` never had the
  * problem, being a plain case class, which is why the sibling spec for it was already passing.
  *
  * NOTE 3, the field laws. They were not checked at first, and not for want of an instance: 56 of
  * the 57 passed, and the one failure, `fromDouble`, was an arithmetic defect in `Number` (#665)
  * rather than anything about `NumericField` as a field. With #665 fixed, all 57 pass, so this spec now
  * checks `field` rather than `commutativeRing` -- 57 properties where it ran zero before 1.12.0
  * and 41 after the first half of this work. See the NOTE in `RealAlgebraicInstances`.
  */
class RealAlgebraicInstancesLawSpec
  extends AnyFunSuite
  with Checkers
  with FunSuiteDiscipline {

  private object instances extends RA
  implicit val algebraField: algebra.ring.Field[NumericField] = instances.realField

  implicit val arbitraryReal: Arbitrary[NumericField] = Arbitrary {
    // Small integers, and rationals with small denominators, both exactly representable.
    val genSmallInt: Gen[NumericField] = Gen.chooseNum(-1000000, 1000000).map(NumericField(_))

    val genSmallRational: Gen[NumericField] = for {
      n <- Gen.chooseNum[Long](-1000000L, 1000000L).map(BigInt(_))
      d <- Gen.chooseNum[Long](1L, 1000000L).map(BigInt(_))
    } yield NumericField(Rational(n, d))

    // See NOTE 1 in the class scaladoc for why there is still no fuzzy branch here.
    Gen.frequency(
      7 -> genSmallInt,
      3 -> genSmallRational
    )
  }

  checkAll("NumericField", RingLaws[NumericField].field)
}
