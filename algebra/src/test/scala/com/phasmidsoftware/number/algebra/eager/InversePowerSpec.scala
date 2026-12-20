/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.core.AnyContext
import com.phasmidsoftware.number.algebra.eager.*
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Rational, RelativeFuzz, SquareRoot}
import org.scalatest.concurrent.TimeLimits.failAfter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import org.scalatest.time.{Seconds, Span}

import scala.util.Success

class InversePowerSpec extends AnyFlatSpec with should.Matchers {

  behavior of "InversePower"

  val two: InversePower = InversePower(1, 2)
  val three: InversePower = InversePower(1, 3)

  it should "compareTo" in {
    WholeNumber(4).squareRoot.compareTo(two) shouldBe 0
    WholeNumber(9).squareRoot.compareTo(three) shouldBe 0
    WholeNumber(4).squareRoot.compareTo(three) should be < 0
    WholeNumber(9).squareRoot.compareTo(two) should be > 0
    WholeNumber(8).cubeRoot.compareTo(two) shouldBe 0
  }

  it should "convert" in {
    WholeNumber(4).squareRoot.convert[RationalNumber](RationalNumber.zero).get shouldBe RationalNumber(2, 1)
    WholeNumber(9).squareRoot.convert[RationalNumber](RationalNumber.zero).get shouldBe RationalNumber(3, 1)
    WholeNumber(8).cubeRoot.convert[RationalNumber](RationalNumber.zero).get shouldBe RationalNumber(2, 1)
    WholeNumber(2).squareRoot.convert[Real](Real.zero).map(_.toDouble).get shouldBe math.sqrt(2.0) +- 1e-10
  }

  it should "toDouble" in {
    WholeNumber(4).squareRoot.toDouble shouldBe 2.0
    WholeNumber(9).squareRoot.toDouble shouldBe 3.0
    WholeNumber(8).cubeRoot.toDouble shouldBe 2.0
    WholeNumber(2).squareRoot.toDouble shouldBe math.sqrt(2.0) +- 1e-10
    WholeNumber(27).cubeRoot.toDouble shouldBe 3.0
  }

  it should "signum" in {
    WholeNumber(4).squareRoot.signum shouldBe 1
    WholeNumber(-8).cubeRoot.signum shouldBe -1
  }

  it should "approximation" in {
    WholeNumber(4).squareRoot.approximation should matchPattern { case Some(Real(r, None)) if r == Rational(2) => }
    WholeNumber(2).squareRoot.approximation.get.toDouble shouldBe math.sqrt(2.0)
    WholeNumber(27).cubeRoot.approximation.get.toDouble shouldBe 3.0
  }

  it should "asJavaNumber" in {
    WholeNumber(4).squareRoot.asJavaNumber.get shouldBe java.lang.Double.valueOf(2.0)
    WholeNumber(2).squareRoot.asJavaNumber.get.doubleValue() shouldBe math.sqrt(2.0) +- 1e-10
  }

  it should "maybeDouble" in {
    WholeNumber(4).squareRoot.maybeDouble shouldBe Some(2)
    WholeNumber(2).squareRoot.maybeDouble shouldBe Some(1.4142135623730951)
    WholeNumber(8).cubeRoot.maybeDouble shouldBe Some(2)
  }

  it should "scale" in {
    WholeNumber(4).squareRoot * Rational.two shouldBe WholeNumber(16).squareRoot
    WholeNumber(8).cubeRoot * Rational.two shouldBe WholeNumber(64).cubeRoot
  }

  // NOTE this was commented out as `WholeNumber(4).squareRoot * WholeNumber(3) shouldBe WholeNumber(6)`, and
  // it does not compile: `*` is `Scalable`'s, taking a Rational or an Int, not another Eager. The
  // arithmetic it asserts is right, so it is written here against the method that exists. Note
  // that the factor goes INSIDE the root — √4 scaled by 3 is √36, not 2×3 as a WholeNumber — so
  // the comparison has to be after `normalize`. The third line of the original,
  // `WholeNumber(2).squareRoot * WholeNumber(2).squareRoot`, is root-times-root, which `*` cannot express at all: there
  // is no multiplication of two InversePowers anywhere, so it is left out rather than faked (#677).
  it should "$times" in {
    WholeNumber(4).squareRoot * Rational(3) shouldBe WholeNumber(36).squareRoot
    (WholeNumber(4).squareRoot * Rational(3)).normalize shouldBe WholeNumber(6)
    (WholeNumber(9).squareRoot * Rational.two).normalize shouldBe WholeNumber(6)
  }

  // NOTE the commented-out `$div` test used `WholeNumber(4).squareRoot / WholeNumber(2)`. `InversePower` has
  // no `/` at all, by any operand type, so there was nothing to re-enable; and its expectations
  // were wrong even as arithmetic (it asserted √4 / 2 is 1, and ∛8 / 2 is 1, which are 1 and 1
  // only if you read the root as its degree). Deleted (#677). The scaling it was reaching for is
  // `* Rational`, covered by the test above and by "scale".

  // NOTE the commented-out `compare` test called `compare(WholeNumber(2))`. `compare` takes a
  // `Functional`, which `WholeNumber` is not, so it never compiled; and `compareExact`, the one
  // member that takes any `Structure`, answers `None` for anything that is not an `InversePower`
  // of the same degree — the gap its own TODO records as #549. So a root cannot be compared with
  // a whole number by either route. These two tests split that: the first checks the arithmetic
  // the original wanted, by the route that does work; the second states what #549 should make
  // true, and reports pending until it does.
  it should "compare a root with a whole number by the route that works" in {
    WholeNumber(4).squareRoot.normalize shouldBe WholeNumber(2)
    WholeNumber(4).squareRoot.toDouble should be < WholeNumber(3).toDouble
    WholeNumber(9).squareRoot.toDouble should be > WholeNumber(2).toDouble
  }

  // NOTE this was pendingUntilFixed until compareExact handled any degree and exact rationals (#549).
  it should "compare a root with a whole number exactly (#549)" in {
    WholeNumber(4).squareRoot.compareExact(WholeNumber(2)) shouldBe Some(0)
    WholeNumber(4).squareRoot.compareExact(WholeNumber(3)) shouldBe Some(-1)
    WholeNumber(9).squareRoot.compareExact(WholeNumber(2)) shouldBe Some(1)
  }

  // DERIVED: √2 ≈ 1.414 and ∛3 ≈ 1.442; √4, ⁴√16 and 2 are all 2; ∛-8 is -2.
  it should "compare roots of different degree exactly (#549)" in {
    InversePower(2, 2).compareExact(InversePower(3, 3)) shouldBe Some(-1)
    InversePower(3, 3).compareExact(InversePower(2, 2)) shouldBe Some(1)
    InversePower(2, 4).compareExact(InversePower(4, 16)) shouldBe Some(0)
    InversePower(3, -8).compareExact(WholeNumber(-2)) shouldBe Some(0)
    InversePower(3, -8).compareExact(InversePower(5, -1)) shouldBe Some(-1)
    InversePower(3, -8).compareExact(WholeNumber(4).squareRoot) shouldBe Some(-1)
  }

  it should "compare roots of different degree with compare (#549)" in {
    // NOTE this used to throw: cannot compare InversePower(2,2) with InversePower(3,3).
    InversePower(2, 2).compare(InversePower(3, 3)) should be < 0
  }

  it should "not order imaginary roots (#549)" in {
    // NOTE this used to give Some(1), ordering i and 2i by their radicands.
    InversePower(2, -1).compareExact(InversePower(2, -4)) shouldBe None
    InversePower(2, -1).compareExact(WholeNumber(1)) shouldBe None
  }

  it should "find a root equal to a whole number and to a root of another degree (#549)" in {
    // NOTE the first two were a Failure, "unimplemented compare", and the third was false.
    WholeNumber(4).squareRoot.eqv(WholeNumber(2)) shouldBe Success(true)
    WholeNumber(2).eqv(WholeNumber(4).squareRoot) shouldBe Success(true)
    InversePower(2, 4).eqv(InversePower(4, 16)) shouldBe Success(true)
    WholeNumber(4).squareRoot.eqv(WholeNumber(3)) shouldBe Success(false)
    InversePower(2, 2).eqv(InversePower(3, 3)) shouldBe Success(false)
  }

  it should "isZero" in {
    WholeNumber(4).squareRoot.isZero shouldBe false
    InversePower(2, 0).isZero shouldBe true
    InversePower(3, 0).isZero shouldBe true
  }

  it should "take the root of zero (#936)" in {
    // DERIVED: the n-th root of 0 is 0, for every n.
    WholeNumber.zero.squareRoot.isZero shouldBe true
    WholeNumber.zero.squareRoot.signum shouldBe 0
    WholeNumber.zero.squareRoot.normalize shouldBe WholeNumber.zero
    WholeNumber.zero.cubeRoot.normalize shouldBe WholeNumber.zero
    InversePower(5, 0).normalize shouldBe WholeNumber.zero
    (WholeNumber(4).squareRoot * Rational.zero).normalize shouldBe WholeNumber.zero
    // NOTE compare goes through doNormalize, which factorized the zero radicand forever: hence failAfter.
    failAfter(Span(10, Seconds)) {
      WholeNumber.zero.squareRoot.compare(WholeNumber(4).squareRoot) should be < 0
      InversePower(5, 0).compare(InversePower(5, 32)) should be < 0
    }
  }

  it should "isExact" in {
    WholeNumber(4).squareRoot.isExact shouldBe true
    WholeNumber(2).squareRoot.isExact shouldBe true
    WholeNumber(8).cubeRoot.isExact shouldBe true
  }

  // NOTE isExact forwards to the operand, and that is the whole of it: a root is exact exactly
  // when its radicand is. An irrational root such as √2 is still exact, because InversePower is
  // itself an exact representation of it (#551).
  it should "be exact whenever the radicand is exact" in {
    InversePower(2, -4).isExact shouldBe true
    InversePower(4, 16).isExact shouldBe true
    InversePower(3, 7).isExact shouldBe true
    Real(4).squareRoot.isExact shouldBe true
  }

  // NOTE a Real is fuzzy only when its fuzz is stated or its scale exceeds 2, so the fuzz here
  // is explicit. Until #618 a bare Real(4.0) was fuzzy while core called the same value exact,
  // and that disagreement is what made the old TODO here look true (#551).
  it should "be inexact when the radicand is a fuzzy Real" in {
    val fuzzy = Real(4.0, 0.05)
    fuzzy.isExact shouldBe false
    fuzzy.squareRoot.isExact shouldBe false
    Real(2.0, 0.05).squareRoot.isExact shouldBe false
  }

  it should "be exact when the radicand is a Real of low scale" in {
    Real(4.0).isExact shouldBe true
    Real(4.0).squareRoot.isExact shouldBe true
  }

  it should "maybeRep" in {
    WholeNumber(4).squareRoot.maybeRep(AnyContext) shouldBe Some(SquareRoot)
    WholeNumber(2).squareRoot.maybeRep(AnyContext) shouldBe Some(SquareRoot)
  }

  // NOTE the commented-out form of this asserted `WholeNumber(4).squareRoot.doScale(WholeNumber(3))` is
  // `WholeNumber(6)`, i.e. that it multiplies. It does not. `doScale` takes the root of its own
  // radicand and raises the ARGUMENT to that power: √4 doScale 3 is 3², not 2×3. It also returns
  // an `Option[Eager]`, so the original could never have passed even if the arithmetic agreed.
  // Written here against what it does (#677); whether "scale" is the right name for
  // exponentiation is a separate question and not one this PR settles.
  it should "doScale" in {
    WholeNumber(4).squareRoot.doScale(WholeNumber(3)) shouldBe Some(WholeNumber(9))
    WholeNumber(9).squareRoot.doScale(WholeNumber(2)) shouldBe Some(WholeNumber(8))
  }

  it should "toRational" in {
    WholeNumber(4).squareRoot.toRational.get shouldBe Rational(2)
    WholeNumber(9).squareRoot.toRational.get shouldBe Rational(3)
    WholeNumber(8).cubeRoot.toRational.get shouldBe Rational(2)
  }

  // NOTE until #755 this reached the instance by NAME, `InversePower.showInversePower.show(...)`,
  // which resolves directly and never asks for an implicit. That is exactly why nothing noticed
  // #732's ambiguity: the one test covering this never took the route that was broken. It asks
  // for the instance now, which is the route a caller takes.
  it should "showInversePower" in {
    cats.Show[InversePower].show(WholeNumber(4).squareRoot) should include("√4")
    cats.Show[InversePower].show(WholeNumber(8).cubeRoot) should include("∛8")
  }

  it should "render" in {
    Eager.root2.render shouldBe "√2"
    Eager.root3.render shouldBe "√3"
    WholeNumber(2).cubeRoot.render shouldBe "∛2"
    InversePower(4, 3).render shouldBe "∜3"
    InversePower(5, 3).render shouldBe "5th root of 3"
  }

  it should "render implicitly" in {
    val w1: String = Eager.root2
    w1 shouldBe "√2"
    val w2: String = Eager.root3
    w2 shouldBe "√3"
    val w3: String = WholeNumber(2).cubeRoot
    w3 shouldBe "∛2"
  }

  behavior of "normalize"

  it should "normalize" in {
    // Perfect square roots
    WholeNumber(4).squareRoot.normalize shouldBe WholeNumber(2)
    WholeNumber(9).squareRoot.normalize shouldBe WholeNumber(3)
    WholeNumber(16).squareRoot.normalize shouldBe WholeNumber(4)
    WholeNumber(1).squareRoot.normalize shouldBe WholeNumber(1)

    // Perfect cube roots
    WholeNumber(8).cubeRoot.normalize shouldBe WholeNumber(2)
    WholeNumber(27).cubeRoot.normalize shouldBe WholeNumber(3)
    WholeNumber(1).cubeRoot.normalize shouldBe WholeNumber(1)

    // Non-perfect roots (should remain as InversePower)
    WholeNumber(5).squareRoot.normalize shouldBe WholeNumber(5).squareRoot
    WholeNumber(10).cubeRoot.normalize shouldBe InversePower(3, WholeNumber(10))

    // n = 1 (should just return the number normalized)
    InversePower(1, 5).normalize shouldBe WholeNumber(5)
    InversePower(1, RationalNumber(6, 2)).normalize shouldBe WholeNumber(3)

    // RationalNumber that normalizes to WholeNumber, then perfect root
    RationalNumber(16, 1).squareRoot.normalize shouldBe WholeNumber(4)

    // Nested normalization
    RationalNumber(9, 1).squareRoot.normalize shouldBe WholeNumber(3)

    // Higher degree roots
    InversePower(4, 16).normalize shouldBe WholeNumber(2)
  }

  behavior of "normalize with a factor that cannot be extracted (#660)"

  // `normalizeIntegralRoot(32, 4)` is `(2, 2)`, meaning ⁴√32 = 2·⁴√2. An InversePower is a bare
  // principal root with NO coefficient, so there is nowhere to put that 2, and it used to be
  // dropped: normalize returned ⁴√2, which is half of ⁴√32. Square and cube roots took a
  // different branch of `normalize` and were safe there, but `compare` goes through the same
  // code and made √8 equal to √2. See https://github.com/rchillyard/Number/issues/660.

  it should "leave a higher root alone rather than halving it" in {
    val r = InversePower(4, WholeNumber(32))
    r.normalize shouldBe r
    r.toReal.toDouble shouldBe 2.378414230005442 +- 1E-12
  }

  it should "still reduce a higher root that does come out whole" in {
    InversePower(4, WholeNumber(16)).normalize shouldBe WholeNumber(2)
    InversePower(5, WholeNumber(32)).normalize shouldBe WholeNumber(2)
  }

  it should "not order a square root equal to a smaller one" in {
    WholeNumber(8).squareRoot.compare(WholeNumber(2).squareRoot) should be > 0
    WholeNumber(2).squareRoot.compare(WholeNumber(8).squareRoot) should be < 0
    WholeNumber(12).squareRoot.compare(WholeNumber(3).squareRoot) should be > 0
  }

  it should "still order equal roots equal" in {
    WholeNumber(8).squareRoot.compare(WholeNumber(8).squareRoot) shouldBe 0
    WholeNumber(2).squareRoot.compare(WholeNumber(2).squareRoot) shouldBe 0
  }

  // NOTE InversePower.* scales the radicand by factor^n, and it does that by multiplying the
  // inner Number n times -- so it inherited #710 and is fixed by the same line. Measured on the
  // previous commit: the radicand went to 1E8 still carrying AbsoluteFuzz(1.0), which is a
  // relative precision 1000 times finer than the 1% it started with.
  it should "scale the radicand's uncertainty with it (#710)" in {
    val p = InversePower(2, Real(100.0, Some(AbsoluteFuzz(1.0, Box))))
    val scaled = p * Rational(1000)
    scaled.number shouldBe Real(Rational(100000000), Some(RelativeFuzz(0.01, Box)))()
  }

  // NOTE this test is mostly its own compilation. Until #732 `object InversePower` declared TWO
  // Show[InversePower] instances -- a `given` and an `implicit val`, both `Show.show(_.render)` --
  // and the summon below did not compile: "Ambiguous given instances: both given instance
  // given_Show_InversePower in object InversePower and value showInversePower in object
  // InversePower". So the type had two Show instances and no usable one. Nothing noticed, because
  // nothing in main or test had ever summoned it. Since #755 the object declares NONE, and this
  // still passes: the instance comes from `Renderable`'s companion. That is the point of the
  // test now -- it is indifferent to where the instance lives, which is what a caller is.
  it should "have exactly one Show instance, so that it can be summoned at all (#732)" in {
    val p = InversePower(2, 2)
    cats.Show[InversePower].show(p) shouldBe p.render
  }

  behavior of "doScale (#921)"
  it should "be None, not throw, when the radicand is not whole" in {
    RationalNumber(1, 2).squareRoot.doScale(WholeNumber(3)) shouldBe None
  }
}
