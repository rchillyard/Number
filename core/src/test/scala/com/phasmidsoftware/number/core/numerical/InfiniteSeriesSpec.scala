/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical.Number.NumberOps
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import org.scalatest.tagobjects.Slow

class InfiniteSeriesSpec extends AnyFlatSpec with should.Matchers {

  behavior of "InfiniteSeries"
  val basel: InfiniteSeries[Number] = InfiniteSeries(LazyList.from(1).map(x => Rational(x).invert.square), 0.001)
  it should "terms" in {

  }
  it should "convergenceRate" in {
    basel.convergenceRate shouldBe 0.001
  }
  it should "nTerms" in {

  }
  it should "evaluateToTolerance 0.001" in {
    val xy = basel.evaluateToTolerance(0.001)
    xy.isSuccess shouldBe true
    val pi = (6 * xy.get).sqrt
    pi.render shouldBe "3.1111323022281687±31%"
    pi.isSame(Number.pi) shouldBe true
  }
  it should "evaluateToTolerance 0.00001" in {
    val xy = basel.evaluateToTolerance(0.00001)
    xy.isSuccess shouldBe true
    val pi = (6 * xy.get).sqrt
    pi.render shouldBe "3.1385740505663335±0.3%"
    pi.isSame(Number.pi) shouldBe true
  }
  it should "evaluateToTolerance 0.000001" in {
    val xy = basel.evaluateToTolerance(0.000001)
    xy.isSuccess shouldBe true
    val pi = (6 * xy.get).sqrt
    pi.render shouldBe "3.140637100985938±0.03%"
    pi.fuzzyCompare(Number.pi, 0.25) shouldBe 0
  }
  // NOTE: salvaged from core/src/it/.../InfiniteSeriesFuncSpec, which was never compiled or run
  // (#639). It is one order finer than the test above, and running it for the first time turned
  // up two things, neither of which is what the dead file asserted.
  //
  // NOTE 1, the rendering. The dead file expected "3.141290685037535±0.0030%". The nominal value
  // is unchanged to every digit that printed; what changed in the year nobody ran this is the
  // renderer, which now gives the compact "3.141290(96)" form.
  //
  // NOTE 2, the comparison, and this one is a defect: see #657. The dead file asserted
  // `fuzzyCompare(Number.pi, 0.01) shouldBe 0`, and it is -1. The nominal value does move the
  // right way -- 3.140637 one order up, 3.141291 here, closer to pi -- but the error bar shrinks
  // about ten-fold while the real error shrinks about three-fold, so the stated fuzz goes from
  // covering the shortfall at roughly 1 sigma to covering a third of it at roughly 3.2 sigma.
  // The truncation error of this series is one-sided (every omitted term is positive, so the
  // partial sum is always under pi) and the fuzz is a symmetric Gaussian, which would explain a
  // discrepancy that grows as the tolerance tightens.
  //
  // The two assertions below pin that rather than loosening the confidence until it passes:
  // agreement survives at 0.001 and not at 0.01, where one order up it survives even at 0.25.
  it should "evaluateToTolerance 0.0000001" taggedAs Slow in {
    val xy = basel.evaluateToTolerance(0.0000001)
    xy.isSuccess shouldBe true
    val pi = (6 * xy.get).sqrt
    pi.render shouldBe "3.141290(96)"
    pi.fuzzyCompare(Number.pi, 0.001) shouldBe 0
    pi.fuzzyCompare(Number.pi, 0.01) shouldBe -1 // #657: should be 0
  }

}
