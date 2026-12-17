package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Fuzziness.oneSigma
import com.phasmidsoftware.number.core.numerical.FuzzyNumber
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scala.annotation.nowarn

/**
  * The identities that tie a Shape's coverage, wiggle and threshold confidence together (#870, #887),
  * and the zero tests that rest on them (#886, #889). The terms are defined in the scaladoc of Shape:
  * a confidence c is a tail, P(x) = probability(l, x) is a coverage, W(c) = wiggle(l, c), and
  * thresholdConfidence(x, l) is the tail at x.
  */
class ShapeSpec extends AnyFlatSpec with should.Matchers with ScalaCheckPropertyChecks {

  private val shapes: Seq[Shape] = Seq(Gaussian, Box, Trapezoid(0), Trapezoid(0.25), Trapezoid(0.5), Trapezoid(1))
  private val confidences: Gen[Double] = Gen.choose(0.001, 0.999)
  private val sizes: Gen[Double] = Gen.choose(0.01, 100.0)

  behavior of "every Shape"

  it should "cover 1 - c within its wiggle W(c)" in {
    for (s <- shapes)
      forAll(confidences, sizes) { (c, l) =>
        withClue(s"$s, c=$c, l=$l: ")(s.probability(l, s.wiggle(l, c)) shouldBe (1 - c) +- 1E-9)
      }
  }
  it should "give back c as the threshold confidence of W(c)" in {
    for (s <- shapes)
      forAll(confidences, sizes) { (c, l) =>
        withClue(s"$s, c=$c, l=$l: ")(s.thresholdConfidence(s.wiggle(l, c), l) shouldBe c +- 1E-9)
      }
  }
  it should "narrow its wiggle as the confidence grows" in {
    for (s <- shapes)
      forAll(confidences, confidences, sizes) { (c1, c2, l) =>
        whenever(c1 < c2)(withClue(s"$s, c1=$c1, c2=$c2, l=$l: ")(s.wiggle(l, c1) should be >= s.wiggle(l, c2)))
      }
  }
  it should "have an infinite wiggle at c = 0 and none at c = 1" in {
    for (s <- shapes) {
      s.wiggle(1.0, 0.0) shouldBe Double.PositiveInfinity
      s.wiggle(1.0, 1.0) shouldBe 0.0
    }
  }

  behavior of "Gaussian (size l = sigma)"

  it should "cover 2 sigma and 0.5 sigma as the normal distribution does" in {
    val sigma = 2.0
    // Wolfram: N[Erf[2/Sqrt[2]], 17] = 0.95449973610364159
    Gaussian.probability(sigma, 2 * sigma) shouldBe 0.95449973610364159 +- 1E-12
    // Wolfram: N[Erf[1/(2 Sqrt[2])], 17] = 0.38292492254802621
    Gaussian.probability(sigma, 0.5 * sigma) shouldBe 0.38292492254802621 +- 1E-12
  }
  it should "have a wiggle of 2 sigma and 0.5 sigma at the matching tails" in {
    val sigma = 2.0
    // Wolfram: N[1 - Erf[2/Sqrt[2]], 17] = 0.045500263896358414
    Gaussian.wiggle(sigma, 0.045500263896358414) shouldBe 2 * sigma +- 1E-9
    // Wolfram: N[1 - Erf[1/(2 Sqrt[2])], 17] = 0.61707507745197379
    Gaussian.wiggle(sigma, 0.61707507745197379) shouldBe 0.5 * sigma +- 1E-9
    // Wolfram: Sqrt[2] InverseErf[1 - 0.317] = 1.0006418287624497
    Gaussian.wiggle(sigma, oneSigma) shouldBe 1.0006418287624497 * sigma +- 1E-9
  }
  it should "give the tail at 2 sigma and 0.5 sigma as the threshold confidence" in {
    val sigma = 2.0
    Gaussian.thresholdConfidence(2 * sigma, sigma) shouldBe 0.045500263896358414 +- 1E-12
    Gaussian.thresholdConfidence(0.5 * sigma, sigma) shouldBe 0.61707507745197379 +- 1E-12
  }

  behavior of "Box (size l = half-width)"

  it should "have a wiggle of l (1 - c)" in {
    // DERIVED: uniform on [-2, 2], so a fraction c lies beyond 2 (1 - c)
    Box.wiggle(2.0, 0.1) shouldBe 1.8 +- 1E-12
    Box.wiggle(2.0, oneSigma) shouldBe 1.366 +- 1E-12
    Box.wiggle(2.0, 0.5) shouldBe 1.0 +- 1E-12
    Box.wiggle(2.0, 0.9) shouldBe 0.2 +- 1E-12
  }
  it should "cover more of the box as the confidence loosens" in {
    // DERIVED: P(W(c)) = 1 - c
    Box.probability(2.0, Box.wiggle(2.0, 0.1)) shouldBe 0.9 +- 1E-12
    Box.probability(2.0, Box.wiggle(2.0, 0.9)) shouldBe 0.1 +- 1E-12
  }
  it should "give the tail as the threshold confidence, and 0 outside the box" in {
    // DERIVED: T(x) = 1 - x / l
    Box.thresholdConfidence(0.5, 2.0) shouldBe 0.75 +- 1E-12
    Box.thresholdConfidence(1.5, 2.0) shouldBe 0.25 +- 1E-12
    Box.thresholdConfidence(3.0, 2.0) shouldBe 0.0
  }

  behavior of "Trapezoid (size l = support a + b)"

  // Trapezoid(0.5) at l = 3 has a = 1 and b = 2: a flat top out to 1, ramps out to 3.
  private val trapezoid = Trapezoid(0.5)

  it should "have the halfWidths a = 1 and b = 2 at l = 3" in {
    trapezoid.halfWidths(3.0) shouldBe(1.0, 2.0)
  }
  it should "have a wiggle of b (1 - c) on its flat top, for c >= r" in {
    // DERIVED: P(x) = x / b for x <= b - a, so W(c) = b (1 - c)
    trapezoid.wiggle(3.0, 0.75) shouldBe 0.5 +- 1E-12
    trapezoid.wiggle(3.0, 0.9) shouldBe 0.2 +- 1E-12
  }
  it should "have a wiggle of l - 2 sqrt(abc) on its ramps, for c <= r" in {
    // DERIVED: T(x) = (l - x)^2 / (4ab) for x >= b - a, so W(c) = l - 2 sqrt(abc)
    trapezoid.wiggle(3.0, 0.125) shouldBe 2.0 +- 1E-12
    trapezoid.wiggle(3.0, 0.02) shouldBe 2.6 +- 1E-12
  }
  it should "meet at the edge of its top, where the tail is r" in {
    // DERIVED: W(r) = b (1 - r) = b - a = l - 2 sqrt(ab r) = 1
    trapezoid.wiggle(3.0, 0.5) shouldBe 1.0 +- 1E-12
    trapezoid.wiggle(3.0, 0.5 + 1E-9) shouldBe 1.0 +- 1E-6
    trapezoid.wiggle(3.0, 0.5 - 1E-9) shouldBe 1.0 +- 1E-6
  }
  it should "give the tail as the threshold confidence on its top and its ramps" in {
    // DERIVED: T(0.5) = 1 - 0.5 / 2; T(2) = (3 - 2)^2 / 8
    trapezoid.thresholdConfidence(0.5, 3.0) shouldBe 0.75 +- 1E-12
    trapezoid.thresholdConfidence(2.0, 3.0) shouldBe 0.125 +- 1E-12
  }
  it should "be a Box when r = 0" in {
    forAll(confidences, sizes) { (c, l) =>
      Trapezoid(0).wiggle(l, c) shouldBe Box.wiggle(l, c) +- 1E-9
    }
  }

  behavior of "the zero tests on a FuzzyNumber (#886, #889)"

  private def gaussian(x: Double, sigma: Double) = FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, Some(AbsoluteFuzz(sigma, Gaussian)))

  it should "give the tail at the value as the threshold confidence" in {
    val z = gaussian(2.0, 1.0)
    // Wolfram: N[1 - Erf[2/Sqrt[2]], 17] = 0.045500263896358414
    z.thresholdConfidence.get shouldBe 0.045500263896358414 +- 1E-12
  }
  it should "give the same value from the deprecated probabilityOfZero" in {
    // NOTE probabilityOfZero is deprecated in favour of thresholdConfidence (#886); this covers it until it goes.
    @nowarn("cat=deprecation")
    def deprecatedProbabilityOfZero(z: FuzzyNumber): Option[Double] = z.probabilityOfZero
    val z = gaussian(2.0, 1.0)
    deprecatedProbabilityOfZero(z).get shouldBe z.thresholdConfidence.get
  }
  it should "find a value 2 sigma out probably zero only at a confidence below its tail" in {
    val z = gaussian(2.0, 1.0)
    z.isProbablyZero(0.04) shouldBe true
    z.isProbablyZero(0.05) shouldBe false
    z.isProbablyZero(oneSigma) shouldBe false
  }
  it should "find a value 0.5 sigma out probably zero at one sigma" in {
    val z = gaussian(0.5, 1.0)
    // Wolfram: N[1 - Erf[1/(2 Sqrt[2])], 17] = 0.61707507745197379
    z.thresholdConfidence.get shouldBe 0.61707507745197379 +- 1E-12
    z.isProbablyZero(oneSigma) shouldBe true
    z.isProbablyZero(0.7) shouldBe false
  }
  it should "scale the threshold confidence with the size of the fuzz" in {
    // NOTE #886: it used to give 0.2489 at x = 1 for every sigma.
    gaussian(1.0, 0.01).thresholdConfidence.get shouldBe 0.0 +- 1E-12
    // Wolfram: N[1 - Erf[1/Sqrt[2]], 17] = 0.31731050786291410
    gaussian(1.0, 1.0).thresholdConfidence.get shouldBe 0.31731050786291410 +- 1E-12
    // Wolfram: N[1 - Erf[1/(100 Sqrt[2])], 17] = 0.99202128737073679
    gaussian(1.0, 100.0).thresholdConfidence.get shouldBe 0.99202128737073679 +- 1E-12
  }
  it should "agree with the threshold confidence: probably zero exactly when c <= it" in {
    forAll(Gen.choose(-5.0, 5.0), Gen.choose(0.1, 10.0), confidences) { (x, sigma, c) =>
      val z = gaussian(x, sigma)
      val t = z.thresholdConfidence.get
      whenever(math.abs(c - t) > 1E-9) {
        withClue(s"x=$x, sigma=$sigma, c=$c, threshold=$t: ")(z.isProbablyZero(c) shouldBe (c <= t))
      }
    }
  }
  it should "treat a relative fuzz as the absolute fuzz it is at that value" in {
    // NOTE #889: 0.0005 with 0.1% relative fuzz was "probably zero", though it is 1000 sigma out.
    for (v <- Seq(0.0005, 0.5, 1000.0)) {
      val relative = FuzzyNumber(Value.fromDouble(Some(v)), PureNumber, Some(RelativeFuzz(0.001, Gaussian)))
      val absolute = gaussian(v, 0.001 * v)
      withClue(s"v=$v: ") {
        relative.isProbablyZero() shouldBe false
        relative.isProbablyZero() shouldBe absolute.isProbablyZero()
        relative.thresholdConfidence.get shouldBe absolute.thresholdConfidence.get +- 1E-12
      }
    }
  }
}
