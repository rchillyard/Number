/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.numerical.FuzzyNumber.rationalToNumber

import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.NumberOps
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import org.scalatest.tagobjects.Slow

class InfiniteSeriesSpec extends AnyFlatSpec with should.Matchers {

  behavior of "InfiniteSeries"
  // NOTE the Basel series is a p-series with p = 2, not a geometric one. It carried
  // `convergenceRate = 0.001` until 1.12.0, a number that happened to state the right uncertainty
  // at a tolerance of 1E-6 and was wrong by a factor of 3.2 one order either side of it. See
  // https://github.com/rchillyard/Number/issues/657.
  val basel: InfiniteSeries[FuzzyNumber] = InfiniteSeries(LazyList.from(1).map(x => Rational(x).invert.square), Convergence.PSeries(2))
  it should "terms" in {
    basel.terms.take(4).toList shouldBe List(FuzzyNumber.one, FuzzyNumber(Rational(1, 4)), FuzzyNumber(Rational(1, 9)), FuzzyNumber(Rational(1, 16)))
    // NOTE the terms are a LazyList, so asking for the first four does not evaluate a fifth.
    basel.terms shouldBe a[LazyList[?]]
    basel.term(99) shouldBe Some(FuzzyNumber(Rational(1, 10000)))
  }
  it should "convergence" in {
    basel.convergence shouldBe Convergence.PSeries(2)
  }
  it should "nTerms" in {
    // NOTE an infinite series has no number of terms, and that None is the whole difference
    // between it and a FiniteSeries, which answers Some(length) -- including Some(0).
    basel.nTerms shouldBe None
    FiniteSeries(Seq(1, 2, 3)).nTerms shouldBe Some(3)
    FiniteSeries(Seq.empty[Int]).nTerms shouldBe Some(0)
  }
  it should "evaluateToTolerance 0.001" in {
    val xy = basel.evaluateToTolerance(0.001)
    xy.isSuccess shouldBe true
    val pi = (6 * xy.get).sqrt
    // NOTE was "±31%" until #657, and "3.1111323022281687±1%" until #860, which adds the midpoint
    // of the tail's interval, 1/32 to 1/31, and states half its width as a Box. The value is the
    // one Basel.sc gives for the same 31 terms (#993).
    pi.render shouldBe "3.141602838602603±0.015%"
    pi.isSame(FuzzyNumber.pi) shouldBe true
  }
  it should "evaluateToTolerance 0.00001" in {
    val xy = basel.evaluateToTolerance(0.00001)
    xy.isSuccess shouldBe true
    val pi = (6 * xy.get).sqrt
    // NOTE was "±0.3%" until #657, and "3.1385740505663335±0.096%" until #860.
    pi.render shouldBe "3.14159*"
    pi.isSame(FuzzyNumber.pi) shouldBe true
  }
  it should "evaluateToTolerance 0.000001" in {
    val xy = basel.evaluateToTolerance(0.000001)
    xy.isSuccess shouldBe true
    val pi = (6 * xy.get).sqrt
    pi.render shouldBe "3.141593*" // #860: was "3.140637100985938±0.03%"
    pi.fuzzyCompare(FuzzyNumber.pi, 0.25) shouldBe 0
  }
  // NOTE: salvaged from core/src/it/.../InfiniteSeriesFuncSpec, which was never compiled or run
  // (#639). It is one order finer than the test above, and running it for the first time turned
  // up two things, neither of which is what the dead file asserted.
  //
  // NOTE 1, the rendering. The dead file expected "3.141290685037535±0.0030%". The nominal value
  // is unchanged to every digit that printed; what changed in the year nobody ran this is the
  // renderer, which now gives the compact "3.141290(96)" form.
  //
  // NOTE 2, the comparison, and this one was a defect: #657, fixed in 1.12.0. The dead file
  // asserted `fuzzyCompare(Number.pi, 0.01) shouldBe 0`, and it was -1, because the stated fuzz
  // was 3.2 times too small here while being exactly right one order up. The cause was not the
  // one-sided-versus-Gaussian shape this NOTE used to guess at: the series was carrying
  // `convergenceRate = 0.001`, read as `epsilon/0.001`, which is LINEAR in epsilon where this
  // series' omitted tail goes as the SQUARE ROOT of epsilon. The two cross at exactly 1E-6, the
  // one tolerance anybody had tested. It is a p-series now, and the fuzz is right at every
  // tolerance, so the dead file's assertion is restored.
  it should "evaluateToTolerance 0.0000001" taggedAs Slow in {
    val xy = basel.evaluateToTolerance(0.0000001)
    xy.isSuccess shouldBe true
    val pi = (6 * xy.get).sqrt
    pi.render shouldBe "3.1415927*" // #860: was "3.14129(30)", and "3.1412(3)" before #203
    pi.fuzzyCompare(FuzzyNumber.pi, 0.001) shouldBe 0
    pi.fuzzyCompare(FuzzyNumber.pi, 0.01) shouldBe 0
  }

}
