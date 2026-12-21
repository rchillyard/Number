package com.phasmidsoftware.number.algebra.laws

import algebra.laws.RingLaws
import algebra.ring.{AdditiveCommutativeMonoid, MultiplicativeGroup}
import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.eager.{Number, RationalNumber, Real, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalacheck.{Arbitrary, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should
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
  * between them -- that is what #512 was.
  *
  * **A FUZZY `Real` IS NOT A MEMBER OF EITHER STRUCTURE, AND THAT IS NOT A DEFECT.** This NOTE
  * used to say the branch was out for one remaining reason (#706) and to put it back when that
  * was fixed. #706, #712 and #714 are all fixed, the branch was put back and measured, and the
  * promise turned out to be one that cannot be kept (#718). What follows is measured, on
  * `0c1517bb`, with `Gen.choose[Double](-1000000.0, 1000000.0)` as the third branch at 4/4/4 and
  * `minSuccessful = 200`: four laws fail, in three runs out of three.
  *
  * **The two inverse laws fail for a reason no rule change reaches.** `group.left inverse` and
  * `group.right inverse` ask whether `times(a, reciprocal(a))` is `one`. The VALUE is exactly 1 --
  * the arithmetic is right -- but the fuzz is not zero, because propagation treats the two
  * operands as INDEPENDENT. They are not independent: they are one quantity and its reciprocal,
  * whose errors cancel exactly. A `Real` carries a magnitude and a shape and no provenance, so
  * `times` cannot tell `x` and `1/x` from two measurements that happen to be reciprocal, and the
  * convolution's correlation term is applied with a fixed positive sign. Measured:
  * `Real(2.0, 1.0E-8) * reciprocal` is `Real(1 +- RelativeFuzz(1.0E-8, Trapezoid(1.0)))`, which is
  * exactly TWICE the operand's own relative fuzz -- the right answer for `x * x` and the opposite
  * of the right answer for `x / x`. The expression layer is where provenance lives and where the
  * one rewrite of this family already is (`BiFunction`'s `a * b if a == b => a ^ 2`); the law spec
  * calls the typeclass directly and never goes near it.
  *
  * **The two associativity laws fail on `Fuzziness.applyRules`, which is a CLIFF and not a
  * looseness.** Convolution is associative; the rules on top of it are not, because which rule
  * fires depends on the RATIO of the two magnitudes. Rule 2 discards the smaller term outright
  * above a ratio of 10, so a regrouping that puts two small terms together keeps them and one that
  * meets them separately drops them both. `pinsRule2Cliff` below is the pair: with the third fuzz
  * at 9.0E-8 the two groupings agree, and at 1.1E-7 one side is
  * `AbsoluteFuzz(6.403124237432849E-8, Gaussian)` and the other `AbsoluteFuzz(1.1E-7, Box)` -- 1.7x
  * apart and a different shape. #706 fixed Rule 1's arithmetic and deliberately did not make the
  * rules branch-independent, since preserving the shape is the reason Rule 1 exists and #680 makes
  * the shape part of the rendering contract.
  *
  * Fixed, in order, each found by putting the branch back: a `Real` carried a `Double` (#666, and
  * 1.13.0 gave `Real` a `Rational` value, #689); the two routes to a product left the fuzz in
  * different styles (#680); a dyadic operation contributed nothing for its own rounding (#702);
  * converting an exact `WholeNumber` or `RationalNumber` to a `Real` went through a `Double` and
  * truncated, so the GROUPING decided where the truncation landed (#707); `Eq` compared how a fuzz
  * was WRITTEN rather than what it said (#704); and scaling a `Real` by a pure number left an
  * absolute fuzz unchanged while the value moved (#710).
  *
  * **Each of those was real, and the confidence that each was the LAST one was not.** The `Real`
  * branch used `Gen.chooseNum`, which PREPENDS zero, +-1 and both bounds; over 3000 draws they took
  * half the mass, and `Real` of every one of them is exact. A triple of three fuzzy `Real`s arrived
  * about once in 205 draws, so at `minSuccessful = 200` the spec met the case it existed to test
  * about once per run. `Gen.choose` does not prepend them. The HISTORY entry for #710 says every
  * multiplicative law passed with `Real` restored; that was measured through `Gen.chooseNum` and
  * before #479, and neither holds -- multiplicative associativity fails in three runs of three, and
  * the inverse laws fail because #479 stopped an exact number comparing equal to a fuzzy one.
  *
  * So the four failures are pinned below as facts rather than narrated here, and `Real` stays out
  * of the generator. If a future release tracks provenance, or makes `applyRules`
  * branch-independent, those tests are what should change.
  *
  * NOTE 2 the default `PropertyCheckConfiguration` is `minSuccessful = 10`, which is too few to
  * mean anything here. Every measurement quoted above was made at 200. Raise it, and run it
  * repeatedly, before believing this spec.
  */
class NumberLawSpec
  extends AnyFunSuite
  with Checkers
  with FunSuiteDiscipline
  with should.Matchers {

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

  private val add = summon[AdditiveCommutativeMonoid[Number]]
  private val mul = summon[MultiplicativeGroup[Number]]
  private val eqv = summon[Eq[Number]]

  // NOTE these four tests are the reason `Real` is absent above. They assert the FAILURES, with
  // the values that produce them, so that the claim in the scaladoc is checked rather than
  // remembered -- and so that a release which fixes either cause fails here and has to say so.
  test("a fuzzy Real fails the group inverse laws, and the value is not what is wrong (#718)") {
    val a: Number = Real(2.0, 1.0E-8)
    val left = mul.times(mul.reciprocal(a), a)
    val right = mul.times(a, mul.reciprocal(a))
    // the arithmetic is exactly right: both sides ARE one, as a quantity
    left.toString shouldBe "Real(1±RelativeFuzz(1.0E-8,Trapezoid(1.0)))"
    right.toString shouldBe "Real(1±RelativeFuzz(1.0E-8,Trapezoid(1.0)))"
    // and 1.0E-8 is TWICE a's own relative fuzz of 5.0E-9: the correlation is applied with the
    // wrong sign for a reciprocal, where the errors cancel and the answer is an exact 1
    eqv.eqv(left, mul.one) shouldBe false
    eqv.eqv(right, mul.one) shouldBe false
  }

  test("an exact Real passes the same laws, so it is the fuzz and not the type (#718)") {
    val a: Number = Real(Rational(2))
    eqv.eqv(mul.times(a, mul.reciprocal(a)), mul.one) shouldBe true
    eqv.eqv(mul.times(mul.reciprocal(a), a), mul.one) shouldBe true
  }

  test("additive associativity turns on Rule 2's ratio of ten, not on the size of the fuzz (#718)") {
    def group(third: Double): (Number, Number) = {
      val (a, b, c) = (Real(1.0, 1.0E-8): Number, Real(1.0, 1.0E-8): Number, Real(1.0, third): Number)
      (add.plus(add.plus(a, b), c), add.plus(a, add.plus(b, c)))
    }
    // below the cliff the two groupings agree
    val (lBelow, rBelow) = group(9.0E-8)
    eqv.eqv(lBelow, rBelow) shouldBe true
    // above it, one grouping convolves all three terms and the other discards a small one.
    // NOTE (#971) b + c is now convolved, since two Boxes add half-widths and a ratio of 11 is under the
    // linear threshold of 200: a Trapezoid of half-width 1.2E-7. It is a's term, beside that Trapezoid's
    // sigma in quadrature, that is dropped, and the Trapezoid survives unchanged.
    // DERIVED: 1E-8 + 1.1E-7 = 1.2E-7, slope (1.1E-7 - 1E-8) / 1.1E-7 = 1/11.
    val (lAbove, rAbove) = group(1.1E-7)
    eqv.eqv(lAbove, rAbove) shouldBe false
    lAbove.toString shouldBe "Real(3±AbsoluteFuzz(6.403124237432849E-8,Gaussian))"
    rAbove.toString shouldBe "Real(3±AbsoluteFuzz(1.2000000000000002E-7,Trapezoid(0.09090909090909091)))"
  }

  test("multiplicative associativity fails on the same cliff (#718)") {
    val (a, b, c) = (Real(1.0, 1.0E-8): Number, Real(1.0, 1.0E-8): Number, Real(1.0, 1.1E-7): Number)
    val left = mul.times(mul.times(a, b), c)
    val right = mul.times(a, mul.times(b, c))
    eqv.eqv(left, right) shouldBe false
    left.toString shouldBe "Real(1±RelativeFuzz(6.403124237432849E-8,Gaussian))"
    // NOTE (#971) as above: DERIVED 1E-8 + 1.1E-7 = 1.2E-7, slope 1/11.
    right.toString shouldBe "Real(1±RelativeFuzz(1.2000000000000002E-7,Trapezoid(0.09090909090909091)))"
  }
}
