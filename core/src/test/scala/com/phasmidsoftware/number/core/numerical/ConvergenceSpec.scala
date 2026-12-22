/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.numerical.FuzzyNumber.rationalToNumber

import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical.Convergence.{Alternating, Bounded, Geometric, PSeries}
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.NumberOps
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import org.scalatest.tagobjects.Slow

/**
  * Tests for [[Convergence]], the model of how fast a series converges.
  *
  * See [[https://github.com/rchillyard/Number/issues/657 #657]]: a single `convergenceRate: Double`
  * was read as `epsilon / convergenceRate`, which is linear in `epsilon`, and so could only ever be
  * right for a geometric series.
  */
class ConvergenceSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Convergence.Geometric"

  it should "sum the geometric tail from the first omitted term" in {
    // r = 1/(1 + rate), so the tail is a/(1 - r) = a(1 + rate)/rate.
    Geometric(1).tailBound(5, 0.25) shouldBe 0.5 +- 1E-12
    Geometric(0.002).tailBound(5, 1E-8) shouldBe 5.01E-6 +- 1E-18
  }

  it should "not depend on where the truncation fell" in {
    val a = 1E-6
    Geometric(0.01).tailBound(3, a) shouldBe Geometric(0.01).tailBound(30000, a)
  }

  it should "reject a non-positive rate" in {
    an[IllegalArgumentException] should be thrownBy Geometric(0)
    an[IllegalArgumentException] should be thrownBy Geometric(-1)
  }

  behavior of "Convergence.PSeries"

  // This is the heart of #657: the bound is NOT a constant multiple of the omitted term. It grows
  // with the index, which is what a single Double could not say.
  it should "depend on where the truncation fell" in {
    val a = 1E-6
    PSeries(2).tailBound(30000, a) should be > PSeries(2).tailBound(3, a) * 100
  }

  it should "bound the Basel tail by one over the number of terms taken" in {
    // Terms are 1/k², so taking j of them leaves a tail of at most 1/j, and the first omitted
    // term is 1/(j+1)².
    for (j <- Seq(10, 999, 3162)) {
      val a = 1.0 / ((j + 1).toDouble * (j + 1))
      PSeries(2).tailBound(j, a) shouldBe (1.0 / j) +- (1E-9 / j)
    }
  }

  it should "reject an exponent that does not converge" in {
    an[IllegalArgumentException] should be thrownBy PSeries(1)
    an[IllegalArgumentException] should be thrownBy PSeries(0.5)
  }

  behavior of "Convergence.Alternating"

  it should "bound the tail by its first term" in {
    Alternating.tailBound(5, 2.55E-10) shouldBe 2.55E-10
    Alternating.tailBound(5, -2.55E-10) shouldBe 2.55E-10
  }

  behavior of "Convergence.Bounded"

  it should "use the given function, and take its magnitude" in {
    Bounded((j, a) => a * j).tailBound(4, 2.0) shouldBe 8.0
    Bounded((_, _) => -3.0).tailBound(0, 0) shouldBe 3.0
  }

  behavior of "the Basel series, evaluated to a tolerance"

  private val basel: InfiniteSeries[FuzzyNumber] =
    InfiniteSeries(LazyList.from(1).map(x => Rational(x).invert.square), PSeries(2))

  // The regression test for #657 proper. Before the fix the stated uncertainty was 10x too LARGE
  // at 1E-4, exactly right at 1E-6, and 3.2x too SMALL at 1E-7 -- so wrong in both directions,
  // and not even conservative. The agreement with pi is what that costs the caller.
  //
  // NOTE the range MUST reach past 1E-6. The old model and the truth cross at exactly that
  // tolerance, so a loop stopping there would have passed on the unfixed code; 1E-7 is where it
  // fails, and it is the tolerance the dead InfiniteSeriesFuncSpec had been asserting all along.
  it should "state a fuzz that covers the truncation at every tolerance" taggedAs Slow in {
    for (epsilon <- Seq(1E-3, 1E-4, 1E-5, 1E-6, 1E-7)) {
      val xy = basel.evaluateToTolerance(epsilon)
      xy.isSuccess shouldBe true
      val pi = (6 * xy.get).sqrt
      withClue(s"epsilon = $epsilon, pi = ${pi.render}: ") {
        pi.fuzzyCompare(FuzzyNumber.pi, 0.01) shouldBe 0
      }
    }
  }

  // NOTE (#860) the partial sums fall short of pi, since the omitted terms are all positive, and
  // this asserted that shortfall. The estimate now adds the midpoint of the interval the tail lies
  // in, by the integral test, so it is no longer one-sided: its error is about 1E-5 at 1E-3 and
  // falls by about thirty times for each tenfold tightening, far faster than the shortfall did.
  it should "approach pi as the tolerance tightens" in {
    val errors = Seq(1E-3, 1E-4, 1E-5, 1E-6) map {
      epsilon =>
        val pi = (6 * basel.evaluateToTolerance(epsilon).get).sqrt
        math.abs(math.Pi - pi.toNominalDouble.getOrElse(fail(s"no value at $epsilon")))
    }
    errors.head should be < 2E-5
    errors zip errors.tail foreach {
      case (coarse, fine) => fine should be < coarse / 10
    }
  }
}
