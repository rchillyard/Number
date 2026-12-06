package com.phasmidsoftware.number.cats.laws

import algebra.laws.RingLaws
import com.phasmidsoftware.number.cats.CatsKernel.*
import com.phasmidsoftware.number.cats.{RealAlgebraicInstances => RA}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, PureNumber, Rational, Value}
import com.phasmidsoftware.number.core.numerical.{FuzzyNumber, Real}
import org.scalacheck.{Arbitrary, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers
import org.typelevel.discipline.scalatest.FunSuiteDiscipline

/**
  * Discipline-based algebra-laws testing: verify that the `algebra.ring` instances of `Real`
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
  * error it should. It is a question about the fuzz model and not about `Real`'s algebra, so the
  * generator is restricted to exactly-representable values and the question is filed as #666.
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
  * rather than anything about `Real` as a field. With #665 fixed, all 57 pass, so this spec now
  * checks `field` rather than `commutativeRing` -- 57 properties where it ran zero before 1.12.0
  * and 41 after the first half of this work. See the NOTE in `RealAlgebraicInstances`.
  */
class RealAlgebraicInstancesLawSpec
  extends AnyFunSuite
  with Checkers
  with FunSuiteDiscipline {

  private object instances extends RA
  implicit val algebraField: algebra.ring.Field[Real] = instances.realField

  implicit val arbitraryReal: Arbitrary[Real] = Arbitrary {
    // Small integers, and rationals with small denominators, both exactly representable.
    val genSmallInt: Gen[Real] = Gen.chooseNum(-1000000, 1000000).map(Real(_))

    val genSmallRational: Gen[Real] = for {
      n <- Gen.chooseNum[Long](-1000000L, 1000000L).map(BigInt(_))
      d <- Gen.chooseNum[Long](1L, 1000000L).map(BigInt(_))
    } yield Real(Rational(n, d))

    // NOTE 1 in the class scaladoc records why this branch was taken out: without #666's ULP floor,
    // additive associativity failed here, on the fuzz rather than on the arithmetic. It is back.
    val genFuzzyReal: Gen[Real] = for {
      x <- Gen.chooseNum(-1000.0, 1000.0)
      m <- Gen.chooseNum(1E-14, 1E-3)
    } yield Real(FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, Some(AbsoluteFuzz(m, Box))))

    Gen.frequency(
      6 -> genSmallInt,
      3 -> genSmallRational,
      1 -> genFuzzyReal
    )
  }

  checkAll("Real", RingLaws[Real].field)
}
