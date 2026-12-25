/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.misc.Factorial
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, PureNumber}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import scala.language.implicitConversions
import scala.math.Numeric.DoubleIsFractional
import scala.util.Try

class PowerSeriesSpec extends AnyFlatSpec with should.Matchers {

  behavior of "PowerSeries"
  it should "apply" in {
    val coefficients: Seq[FuzzyDouble] = Seq(1, 2, 3, 4, 5)
    val powerSeries: FinitePowerSeries[Double, FuzzyDouble] = FinitePowerSeries[Double, FuzzyDouble](coefficients)(FuzzyDouble.apply)
    val series: Series[FuzzyDouble] = powerSeries(2)
    val value: Option[FuzzyDouble] = series.evaluate(Some(2))
    value.isDefined shouldBe true
    val result: FuzzyDouble = value.get
    result should matchPattern { case FuzzyDouble(5, _) => }
  }

  behavior of "LazyPowerSeries"
  it should "sum the first terms of the geometric series (#365)" in {
    object Geometric extends LazyPowerSeries[FuzzyNumber, FuzzyNumber](LazyList.continually(FuzzyNumber.one))(identity)
    val series: Series[FuzzyNumber] = Geometric(FuzzyNumber(Rational.half))
    // DERIVED: 1 + 1/2 + 1/4 = 7/4
    series.evaluate(Some(3)).flatMap(_.toNominalDouble).get shouldBe 1.75 +- 1E-12
  }

  behavior of "TaylorSeries"
  it should "approximate sine about x = 0" in {
    val point = FuzzyNumber.zeroR
    val taylorSeries: TaylorSeries = TaylorSeries.createSine(point)
    val piOver100: FuzzyNumber = FuzzyNumber.pi.divide(RealField(100)).asReal.get.x
    val sinePiOver100: Series[FuzzyNumber] = taylorSeries.apply(piOver100)
    println(sinePiOver100.render(10))
    val result: Try[FuzzyNumber] = sinePiOver100.evaluateToTolerance(1E-8)
    result.isSuccess shouldBe true
    // NOTE this used to subtract `piOver100` and assert the difference was probably zero, which is
    // to say that sin(x) = x. It is not: they differ by x³/6, which here is 5.17E-6 and is a real
    // quantity, not noise. The assertion held only because the stated uncertainty was about 500
    // times too large and happened to be the same size as the term it should have caught — the
    // sine series carried a geometric convergence rate where it alternates and falls away
    // factorially. See https://github.com/rchillyard/Number/issues/657. Compared against the sine
    // it is actually computing, the series is right to far better than the stated fuzz.
    val difference = result.get.doSubtract(piOver100.sin)
    // NOTE (#860) the tail now lies in a Box from 0 to the first omitted term, x^5/120, and the
    // estimate is the Box's midpoint. The true tail is x^5/120 - x^7/5040 + ..., which is the far
    // edge of that Box less 6.0E-15, so a probability at the edge is small, and the honest test is
    // containment. Wolfram: x^5/120 = 2.5501640398773454E-10, so the half-width is 1.2750820E-10.
    val halfWidth = difference.fuzz match {
      case Some(AbsoluteFuzz(m, _)) => m
      case f => fail(s"expected an absolute fuzz, not $f")
    }
    halfWidth shouldBe 1.2750820199386727E-10 +- 1E-17
    math.abs(difference.toNominalDouble.get) should be <= halfWidth
  }

  it should "compare each term's value with epsilon, not its coefficient of pi (#1001)" in {
    val taylorSeries: TaylorSeries = TaylorSeries.createSine(FuzzyNumber.zeroR)
    val piOver100: FuzzyNumber = FuzzyNumber.pi.divide(RealField(100)).asReal.get.x
    val series: Series[FuzzyNumber] = taylorSeries.apply(piOver100)
    // NOTE x^5/120 is 2.55E-10 but its coefficient of pi is 8.1E-11, so at epsilon = 1E-10 it used to be
    // left out, and the estimate was the same as at 1E-8.
    // Wolfram: with x = Pi/100, x^5/120 = 2.5501640398773454E-10, x^7/5040 = 5.9926452932079208E-15,
    // Sin[x] = 0.031410759078128294
    val at8 = series.evaluateToTolerance(1E-8).get
    val at10 = series.evaluateToTolerance(1E-10).get
    at8.rep shouldBe PureNumber
    at10.rep shouldBe PureNumber
    // The tail after x^5/120 lies between -x^7/5040 and 0: a Box of half-width x^7/5040/2.
    at10.fuzz match {
      case Some(AbsoluteFuzz(m, _)) => m shouldBe 2.9963226466039604E-15 +- 1E-20
      case f => fail(s"expected an absolute fuzz, not $f")
    }
    at10.toNominalDouble.get shouldBe 0.031410759078128294 +- 3E-15
    at8.toNominalDouble.get should not be at10.toNominalDouble.get
  }

  // NOTE the terms are now built from a running product rather than a factorial per term (#366);
  // this checks them against the factorial formula they replaced.
  it should "have the terms c(i)/i!" in {
    val taylorSeries: TaylorSeries = TaylorSeries.createSine(FuzzyNumber.zeroR)
    val n = 15
    val expected = taylorSeries.coefficients.take(n).toList.zipWithIndex.map {
      case (c, i) => c `doMultiple` Rational(Factorial(i)).invert
    }
    taylorSeries.terms.take(n).toList shouldBe expected
    // DERIVED: the x⁵ term of sine is +1/5! = 1/120.
    taylorSeries.terms(5) shouldBe FuzzyNumber(Rational(1, 120))
  }
}
