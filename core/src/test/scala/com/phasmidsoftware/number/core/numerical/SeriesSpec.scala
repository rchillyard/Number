/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.numerical.FuzzyNumber.rationalToNumber

import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Fuzziness, Gaussian}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

class SeriesSpec extends AnyFlatSpec with Matchers with FuzzyEquality {

  behavior of "FiniteSeries"
  val coefficients: Seq[FuzzyDouble] = Seq(1, 2, 3, 4, 5, 6, 7)
  val s = FiniteSeries(coefficients)
  it should "term" in {
    s.term(0) shouldBe Some(FuzzyDouble(1))
    s.term(1) shouldBe Some(FuzzyDouble(2))
    s.term(2) shouldBe Some(FuzzyDouble(3))
    s.term(6) shouldBe Some(FuzzyDouble(7))
    s.term(7) shouldBe None
  }
  it should "evaluateToTolerance n" in {
    // NOTE this was `pending // Issue #197 (WI14)` as the first statement, which throws at once,
    // so the assertion below had never run. Run for the first time, it PASSES -- whatever #197
    // described has since been fixed, most likely by #657's rework of series convergence.
    s.evaluate(None) should matchPattern { case Some(FuzzyDouble(28, _)) => }
  }
  it should "evaluateToTolerance epsilon" in {
    // NOTE every one of the seven terms exceeds this tolerance, so all seven are summed.
    val all = s.evaluateToTolerance(0.5)
    all.isSuccess shouldBe true
    all.get.x shouldBe 28.0
    // ... and the result carries the uncertainty left by the truncation, even though a finite
    // series has nothing left over (see the CONSIDER on FiniteSeries.convergence, #657).
    all.get.fuzz.isDefined shouldBe true
    // NOTE evaluateToTolerance takes terms WHILE they exceed the tolerance, so it assumes they
    // DECREASE. These increase, so a tolerance above the first term stops the sum before it has
    // begun -- and the answer comes back as zero rather than as an error.
    val nothing = s.evaluateToTolerance(1.5)
    nothing.isSuccess shouldBe true
    nothing.get.x shouldBe 0.0
  }
  it should "evaluateToTolerance an exact Rational series with a clear failure" in {
    // NOTE AbstractSeries has its own evaluateToTolerance, beside AbstractInfiniteSeries's, and both
    // failed with a bare MatchError on a non-fuzzy sum. A Rational cannot carry the uncertainty of
    // a truncation, so this one says so too (#1028).
    val exact: FiniteSeries[Rational] = FiniteSeries(Seq(Rational(1, 2), Rational(1, 3), Rational(1, 7)))
    val result = exact.evaluateToTolerance(0.1)
    result.isSuccess shouldBe false
    result.failed.get shouldBe a[SeriesException]
    result.failed.get.getMessage should include("must be fuzzy")
  }

  behavior of "InfiniteSeries"
  // NOTE 1, 2, 3, ... does not converge at all; this fixture is only used for `term` and
  // `evaluate(Some(n))`, which do not consult the convergence.
  val t: InfiniteSeries[Int] = InfiniteSeries(LazyList.from(1), Convergence.Geometric(0.01))
  it should "term" in {
    t.term(0) shouldBe Some(1)
    t.term(1) shouldBe Some(2)
    t.term(2) shouldBe Some(3)
    t.term(6) shouldBe Some(7)
    t.term(7) shouldBe Some(8)
  }
  it should "evaluateToTolerance n" in {
    t.evaluate(Some(1)) shouldBe Some(1)
    t.evaluate(Some(4)) shouldBe Some(10)
    t.evaluate(Some(7)) shouldBe Some(28)
    val n = Random.nextInt(1000)
    t.evaluate(Some(n)) shouldBe Some(n * (n + 1) / 2)
  }
  it should "evaluateToTolerance infinity" in {
    t.evaluate(None) shouldBe None
  }
  it should "evaluateToTolerance epsilon" in {
    // NOTE the tolerance here is deliberately ABOVE the first term. evaluateToTolerance takes
    // terms while they exceed it, and 1, 2, 3, ... never falls below any tolerance, so anything
    // smaller would not return at all.
    val result = t.evaluateToTolerance(1.5)
    // NOTE evaluateToTolerance has to state the uncertainty left by truncating, so X must be a
    // Fuzz[Double]. An InfiniteSeries[Int] is not, so it cannot be evaluated this way. It used to
    // fail with a bare MatchError; now it says why (#1028).
    result.isSuccess shouldBe false
    result.failed.get shouldBe a[SeriesException]
  }
  it should "evaluateToTolerance an exact Rational series with a clear failure" in {
    // NOTE the Basel series built from Rational, not FuzzyNumber, used to fail with a MatchError on
    // its (enormous) partial sum. A Rational cannot carry the uncertainty of the omitted tail. See #1028.
    val exact: InfiniteSeries[Rational] = InfiniteSeries(LazyList.from(1).map(x => Rational(x).invert.power(2)), Convergence.PSeries(2))
    val result = exact.evaluateToTolerance(1E-3)
    result.isSuccess shouldBe false
    result.failed.get shouldBe a[SeriesException]
    result.failed.get.getMessage should include("must be fuzzy")
  }

  behavior of "Basel Problem"

  private val desiredTolerance = 1E-6
  private val componentFuzz = AbsoluteFuzz(1E-10, Gaussian)
  // NOTE a p-series with p = 2; see the NOTE in InfiniteSeriesSpec and #657.
  val basel: InfiniteSeries[FuzzyNumber] = InfiniteSeries(LazyList.from(1).map(x => Rational(x).invert.square), Convergence.PSeries(2))
  val baselFuzzy: InfiniteSeries[FuzzyNumber] = basel.map[FuzzyNumber]((x: FuzzyNumber) => x.make(Some(componentFuzz)))

  it should "term" in {
    basel.term(0) shouldBe Some(FuzzyNumber.one)
    basel.term(1) shouldBe FuzzyNumber(4).invert.asNumber
  }
  it should "evaluateToTolerance n" in {
    basel.evaluate(Some(1)) shouldBe Some(FuzzyNumber.one)
    basel.evaluate(Some(2)) shouldBe FuzzyNumber(Rational(5, 4)).asNumber
  }
  it should "evaluateToTolerance N" in {
    println(basel.term(1000))
    val b1000 = basel.evaluate(Some(1000)).get
    b1000.toNominalDouble.get shouldBe 1.64393456668156 +- desiredTolerance
    b1000.fuzz.isDefined shouldBe false
  }
  // NOTE this test needs some attention.
  it should "evaluateToTolerance epsilon" in {
    val actual = baselFuzzy.evaluateToTolerance(desiredTolerance)
    actual.isSuccess shouldBe true
    println(s"actual = ${actual.get}")
    val expected = FuzzyNumber.pi.square.doDivide(FuzzyNumber(6))
    println(s"expected = $expected")
    expected.fuzz.isDefined shouldBe true
    println(s"expected.fuzz = ${expected.fuzz}")
    actual.get.fuzz.isDefined shouldBe true
    val z: Fuzziness[Double] = actual.get.fuzz.get
    val wiggle = z.wiggle(0.0001)
    println(s"wiggle = $wiggle")
    val difference = actual.get `doSubtract` expected
    println(s"difference = $difference")
    val fuzz: Fuzziness[Double] = difference.fuzz.get
    println(s"fuzz = $fuzz")
    fuzz.shape.probability(1.0E-6, 0.6744897501960815E-6) shouldBe 0.5 +- 1E-8
    // NOTE (#860) this pinned the wiggle of a Gaussian whose sigma was the tail bound, 1/999. The
    // tail is now known to lie between 1/1000 and 1/999 (the integral test), so the estimate adds
    // the midpoint and states a Box of half the difference, about 5.0E-7, rather than 1.0E-3.
    // What matters is that pi^2/6 lies within the stated fuzz, which is far narrower than before.
    val halfWidth = fuzz match {
      case AbsoluteFuzz(m, _) => m
      case f => fail(s"expected an absolute fuzz, not $f")
    }
    halfWidth should be < 1.0E-6 // DERIVED: 1/(2 * 999 * 1000) = 5.005E-7, plus the expected value's own fuzz
    math.abs(difference.toNominalDouble.get) should be <= halfWidth
    difference.isProbablyZero(0.001) shouldBe true
  }
}
