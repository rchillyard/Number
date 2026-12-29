package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.eager.RationalNumber
import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps
import com.phasmidsoftware.number.core.inner.Rational.RationalOps
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, ConFrac, Prime, Primes, Rational, RationalStyle, RelativeFuzz, Value}
import com.phasmidsoftware.number.core.numerical.FuzzyNumber
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.NumberIsFractional.mkNumericOps
import com.phasmidsoftware.number.expression.expr.*
import com.phasmidsoftware.number.expression.expr.Root.{phi, psi}
import com.phasmidsoftware.number.top.expr.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * The values that carry each worksheet's point, checked against an outside authority (#991).
  *
  * `worksheetTranscriptCheck` (#972) notices any change in what a worksheet prints, but it
  * records today's output and doesn't vouch for it. This spec does vouch, for a few values in
  * the worksheets a reader is most likely to copy from. Each value is built the way its
  * worksheet builds it, since the worksheets can't be imported (#719). Each expected value is
  * marked with its source: Wolfram, OEIS, or DERIVED for hand working (#815).
  *
  * Only the point of each worksheet is pinned here. The transcript guards everything else.
  */
class WorksheetValuesSpec extends AnyFlatSpec with should.Matchers {

  behavior of "GettingStarted.sc"

  it should "evaluate (x + 1) / (y - 2) exactly" in {
    val x = one
    val y: Expression = 42
    // DERIVED: (1 + 1) / (42 - 2) = 2/40 = 1/20.
    ((x + 1) / (y - 2)).evaluateAsIs shouldBe Some(RationalNumber(Rational(1, 20)))
  }

  it should "give φ² = φ + 1 and φ + ψ = 1" in {
    // Wolfram: N[GoldenRatio^2] = 2.6180339887498948482.
    (phi * phi).materialize.toDouble shouldBe 2.618033988749895 +- 1E-15
    // NOTE this was the value, "1.5 + \\sqrt{1.25}" = (3 + √5)/2 = φ + 1: a quadratic value is written as its formula (#1069).
    (phi * phi).simplify.toLatex shouldBe "1 + \\varphi"
    // Wolfram: FullSimplify[GoldenRatio + (1 - Sqrt[5])/2] = 1.
    (phi + psi).toLatex shouldBe "1"
  }

  behavior of "RationalWorksheet.sc"

  it should "keep (6/10)/3 exact, where Double arithmetic does not" in {
    // DERIVED: 6/10 / 3 = 6/30 = 1/5.
    ((6 :/ 10) / 3) shouldBe Rational(1, 5)
    (6.0 / 10.0 / 3) should not be 0.2
  }

  it should "find the repeating decimals" in {
    // Wolfram: RealDigits[10/3] = {{{3}}, 1}; RealDigits[6/7] = {{{8,5,7,1,4,2}}, 0};
    // RealDigits[10/11] = {{{9,0}}, 0}; RealDigits[12/13] = {{{9,2,3,0,7,6}}, 0}.
    // NOTE since #1024 the default writes each as n/d, and the Decimal style as the repeating decimal.
    (10 :/ 3).render shouldBe "10/3"
    (6 :/ 7).render shouldBe "6/7"
    (10 :/ 11).render shouldBe "10/11"
    (12 :/ 13).render shouldBe "12/13"
    def decimal(r: Rational) = r.renderLossless(RationalStyle.Decimal, vulgar = true, 10)
    decimal(10 :/ 3) shouldBe "3.<3>"
    decimal(6 :/ 7) shouldBe "0.<857142>"
    decimal(10 :/ 11) shouldBe "0.<90>"
    decimal(12 :/ 13) shouldBe "0.<923076>"
  }

  it should "write 7918/7919 as a fraction, its period being too long" in {
    // Wolfram: MultiplicativeOrder[10, 7919] = 3959, longer than the 1000 digits generated.
    (7918 :/ 7919).render shouldBe "7918/7919"
  }

  behavior of "FuzzinessWorksheet.sc"

  it should "multiply two Gaussian numbers" in {
    val myPi = FuzzyNumber("3.1415927(12)")
    val alpha = FuzzyNumber("0.0072973525693(11)")
    // Wolfram: the product is 0.022925309561039, and its σ, the two relative σs in
    // quadrature times the product, is 8.7568E-9, which states as (88).
    (myPi * alpha).show shouldBe "0.0229253096(88)"
  }

  it should "give the length of a pendulum from g and its period" in {
    val g: Expression = FuzzyNumber("9.81*")
    val t: Expression = FuzzyNumber("16.5*")
    val twoPi = FuzzyNumber.twoPi
    // Wolfram: 9.81 × 16.5² / (4π²) = 67.651457734851389.
    val length = g * t * t / (twoPi * twoPi)
    length.materialize.toDouble shouldBe 67.65145773485139 +- 1E-12
    // DERIVED (#971): t is one quantity used twice, so t·t is t² with half-width 2 × 0.05/16.5 =
    // 0.0060606. g's Box, 0.005/9.81 = 5.0968E-4, adds to that: 0.0065703, which renders as 0.66%.
    length.show shouldBe "67.65145773485139±0.66%"
  }

  it should "find the difference of two estimates of α to be probably zero" in {
    val alpha = FuzzyNumber("0.0072973525693(11)")
    val alphaError = alpha - FuzzyNumber("0.007297352569(65)")
    // DERIVED: the difference is 3E-13. Its σ is 6.5E-11 (the 1.1E-12 is negligible), so it
    // states as 0(65)E-12 (#970), and is far inside its own uncertainty.
    alphaError.show shouldBe "0(65)E-12"
    alphaError.isProbablyZero() shouldBe true
  }

  it should "subtract two Box numbers, giving a Trapezoid" in {
    val ratioError = FuzzyNumber(1836.15267343) - FuzzyNumber(1836.1526734)
    // DERIVED: the difference is 3.0E-8. Wolfram: the σ of the sum of two uniform distributions
    // of half-widths 5E-8 and 5E-9 is √((5E-8)²/3 + (5E-9)²/3) = 2.9011E-8, which states as (29).
    ratioError.show shouldBe "3.0(29)E-08"
  }

  behavior of "ContinuedFractions.sc"

  it should "give the convergents of φ, π and [1; 2, 3, 4, ...]" in {
    // Wolfram: Convergents[GoldenRatio, 10], the ratios of successive Fibonacci numbers.
    ConFrac.simple(LazyList.continually(1L)).renderConvergents(10) shouldBe
      "1, 2, 3/2, 5/3, 8/5, 13/8, 21/13, 34/21, 55/34, 89/55, ..."
    // Wolfram: Convergents[Pi, 10]. OEIS: A002485 and A002486.
    ConFrac.PiSimple.renderConvergents(10) shouldBe
      "3, 22/7, 333/106, 355/113, 103993/33102, 104348/33215, 208341/66317, 312689/99532, 833719/265381, 1146408/364913, ..."
    // Wolfram: ContinuedFraction[BesselI[0, 2]/BesselI[1, 2]] = {1, 2, 3, 4, ...}, and its first
    // ten convergents are these.
    ConFrac.simple(LazyList.from(1).map(_.toLong).take(50)).renderConvergents(10) shouldBe
      "1, 3/2, 10/7, 43/30, 225/157, 1393/972, 9976/6961, 81201/56660, 740785/516901, 7489051/5225670, ..."
  }

  it should "approximate φ and I₀(2)/I₁(2)" in {
    val epsilon = 1E-6
    def imprecise(r: Rational): Boolean = 1.0 / r.d.toDouble / r.d.toDouble / scala.math.sqrt(5) > epsilon
    // DERIVED: the first convergent with 1/(d²√5) ≤ 1E-6 is 1597/987. Wolfram: 1597/987 =
    // 1.6180344478216819, which is within 4.59E-7 of φ.
    ConFrac.simple(LazyList.continually(1L)).takeWhile(imprecise).toRational shouldBe Rational(1597, 987)
    // Wolfram: BesselI[0, 2]/BesselI[1, 2] = 1.4331274267223117583.
    ConFrac.simple(LazyList.from(1).map(_.toLong).take(50)).toRational.toDouble shouldBe 1.4331274267223117 +- 1E-15
  }

  behavior of "Prime.sc"

  it should "find the period of 1/137" in {
    // Wolfram: RealDigits[1/137] = {{{7,2,9,9,2,7,0,0}}, -2}, and MultiplicativeOrder[10, 137] = 8.
    Prime(137).validated shouldBe true
    Rational(1, BigInt(137)).findRepeatingSequence.get shouldBe "0.<00729927>"
  }

  it should "list and count the primes" in {
    // Wolfram: Prime[Range[20]]. OEIS: A000040.
    Primes.allPrimes.take(20).toList.map(_.toBigInt.toInt) shouldBe
      List(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71)
    val primes = LazyList.from(2).filter(BigInt(_).isProbablePrime(30))
    // Wolfram: PrimePi[1000] = 168, PrimePi[2^19] = 43390, NextPrime[2^19, -1] = 524287, which is
    // the Mersenne prime 2^19 - 1 (OEIS: A000668).
    primes.takeWhile(_ < 1000).size shouldBe 168
    val below = primes.takeWhile(_ < 524288).toList
    below.size shouldBe 43390
    below.last shouldBe 524287
  }

  behavior of "Basel.sc"

  /**
    * The worksheet's estimate of π: six times the sum of 1/n² over the terms larger than the
    * tolerance, plus the midpoint of the tail's bounds 1/(n+1) and 1/n, square-rooted. Its fuzz is
    * a Box of half the tail's interval (#993).
    */
  def baselPi(tolerance: Double): FuzzyNumber =
    val significant = LazyList.from(1).map(x => Rational.one / (x * x)).takeWhile(_.toDouble > tolerance).toList
    val n = significant.length
    val (low, high) = (Rational.one / (n + 1), Rational.one / n)
    val piSquared: Rational = (significant.sum + (low + high) / 2) * 6
    FuzzyNumber.create(Value.fromRational(piSquared), AbsoluteFuzz(((high - low) / 2 * 6).toDouble, Box)).sqrt

  it should "estimate π from the Basel sum and its tail (#993)" in {
    // Wolfram: Sqrt[6 (HarmonicNumber[n, 2] + (1/n + 1/(n + 1))/2)] for n = 31 and n = 999, the
    // last terms above 1E-3 and 1E-6.
    baselPi(1E-3).toNominalDouble.get shouldBe 3.1416028386026031 +- 1E-15
    baselPi(1E-6).toNominalDouble.get shouldBe 3.1415926539085811 +- 1E-15
  }

  it should "give a Box that holds π, and is no wider than the tail allows (#993)" in {
    // Wolfram: the relative half-width of π², 3 (1/n - 1/(n + 1)) / (6 (HarmonicNumber[n, 2] + mid)),
    // halves under the square root: 1.5320644E-4 for n = 31 and 1.5213391E-7 for n = 999.
    for ((tolerance, halfWidth) <- Seq(1E-3 -> 1.5320644155385568E-4, 1E-6 -> 1.5213390934200447E-7)) {
      val pi = baselPi(tolerance)
      val estimate = pi.toNominalDouble.get
      val relative = pi.fuzz.collect { case f: RelativeFuzz[Double] @unchecked if f.shape == Box => f.tolerance }.get
      scala.math.abs(scala.math.Pi - estimate) should be <= estimate * relative
      relative shouldBe halfWidth +- halfWidth * 1E-3
    }
  }
}
