package com.phasmidsoftware.number.algebra.laws

import cats.kernel.Eq
import cats.kernel.laws.discipline.EqTests
import com.phasmidsoftware.number.algebra.eager.Real
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Fuzziness, Rational}
import org.scalacheck.{Arbitrary, Cogen, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers
import org.typelevel.discipline.scalatest.FunSuiteDiscipline

/**
  * Checks that `Eq[Real]` obeys `Eq`'s own laws (#704).
  *
  * This spec exists because of the trap recorded on #704. `Real.eqv` has to decide whether two
  * fuzz values state the same uncertainty, and the two magnitudes it is given can differ by a
  * couple of ULPs, since converting between relative and absolute space divides and then
  * multiplies by the value. The obvious answer -- call them equal if they are within some epsilon
  * -- is NOT transitive, so it would make the ring laws pass by breaking `Eq`'s. The answer used
  * instead is a canonical rounding, which is a function, and equality after a function is an
  * equivalence relation. That argument is only worth as much as a test of it.
  *
  * NOTE the generator draws from a SMALL pool of values on purpose. `Eq`'s laws are about pairs
  * and triples that are equal, so a generator of unrelated random values would satisfy them
  * trivially by never producing a collision. Each value appears in four guises -- absolute,
  * relative (via `x * one`, which is what #680 makes of a product), exact, and with its fuzz
  * magnitude nudged by two ULPs -- so the interesting comparisons happen often.
  *
  * NOTE `FuzzyEq[Real]` is a separate typeclass and is deliberately NOT checked here: it asks
  * `isProbablyZero` of the difference, which is the right question for "are these the same
  * measurement" and is not transitive. The two are not alternatives, and this spec is the reason
  * they must not be confused.
  */
class RealEqLawSpec
  extends AnyFunSuite
  with Checkers
  with FunSuiteDiscipline {

  private val pool: Seq[Double] =
    Seq(887.6071178026477, -399.01845702219275, 0.5, 1.0, -179.91377557513345, 1.0E-8, 12345.678)

  implicit val arbitraryReal: Arbitrary[Real] = Arbitrary {
    for {
      v <- Gen.oneOf(pool)
      guise <- Gen.choose(0, 4)
      step <- Gen.oneOf(chain)
    } yield guise match {
      case 0 =>
        Real(v)
      case 1 =>
        Real(v) * Real.one
      case 2 =>
        Real(Rational(v))
      case 3 =>
        scaleFuzz(v, step)
      case _ =>
        scaleFuzz(v, 1.0 + 2 * math.ulp(1.0))
    }
  }

  /**
    * Three fuzz magnitudes in a row, each within 1E-5 of the one before it and the outer two
    * 1.2E-5 apart -- the spacing at which a tolerance of 1E-5 would call the neighbours equal and
    * the ends unequal.
    *
    * NOTE what this actually catches, measured by swapping the canonical rounding in
    * `Fuzziness.sameQuantity` for a tolerance of the same width and re-running: ANTISYMMETRY
    * fails, because the tolerance no longer agrees with the canonical form the `Cogen` below is
    * built from. TRANSITIVITY still passes, and saying otherwise would overstate this spec:
    * violating it needs one particular ordered triple out of the chain, and 500 draws over seven
    * values and five guises will not find it. The deterministic statement of the difference is in
    * `FuzzinessSpec2`, which pins that two magnitudes 6E-6 apart are NOT the same quantity.
    */
  private val chain: Seq[Double] = Seq(1.0, 1.000006, 1.000012)

  /**
    * The same value, with its fuzz magnitude multiplied by `factor`. A factor of 1 + 2 ULPs is
    * the size of difference the canonical rounding exists to absorb; the `chain` factors above are
    * the size that tells it apart from a tolerance.
    */
  private def scaleFuzz(v: Double, factor: Double): Real = {
    val original = Real(v)
    val scaled = original.fuzz collect {
      case AbsoluteFuzz(m, shape) => AbsoluteFuzz[Double](m * factor, shape)
    }
    Real(v, scaled.orElse(original.fuzz))
  }

  // NOTE Eq[Real] comes from Real's own companion; it is summoned where needed rather than
  // bound here, since an implicit val of the same type would be its own candidate.
  private val eqReal: Eq[Real] = Eq[Real]

  /**
    * NOTE this must agree with `Eq[Real]`, not with `Real`'s structure. `EqTests.eqv` includes an
    * antisymmetry law of the form "if x === y then f(x) === f(y)", and the `f` it uses is built
    * from this `Cogen`; a `Cogen` that told two Eq-equal values apart would build a function that
    * does not respect `Eq`, and the law would fail for a reason that is not about `Real`.
    */
  implicit val cogenReal: Cogen[Real] =
    Cogen[(String, String)].contramap { r =>
      val canonical = r.fuzz.flatMap(f => Fuzziness.canonicalFuzz(r.value.toDouble, f))
      (r.value.toString, canonical.toString)
    }

  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 500)

  checkAll("Real", EqTests[Real].eqv)

  test("the generator actually produces equal pairs, so the laws above are not vacuous") {
    val g = arbitraryReal.arbitrary
    val params = org.scalacheck.Gen.Parameters.default
    val seed = org.scalacheck.rng.Seed(42L)
    val sample = (1 to 2000).flatMap(i => g(params, seed.next.reseed(i.toLong)))
    val pairs = sample.combinations(2).take(20000).toSeq
    val equal = pairs.count(p => eqReal.eqv(p.head, p(1)))
    val unequal = pairs.size - equal
    assert(equal > 0, "no two generated Reals were equal: the Eq laws would be vacuous")
    assert(unequal > 0, "every pair was equal: the generator is not varying enough")
    // and the specific thing #704 fixed: a relative and an absolute statement of one uncertainty
    val x = Real(887.6071178026477)
    val p = x * Real.one
    assert(x != p, "these should still differ structurally, which is what == reports")
    assert(eqReal.eqv(x, p), "but they state the same value to the same precision")
    assert(Fuzziness.fuzzComparisonDigits == 6)
  }
}
