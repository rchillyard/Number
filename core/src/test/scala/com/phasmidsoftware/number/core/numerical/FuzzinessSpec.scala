package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.numerical.Constants.gDigits
import com.phasmidsoftware.number.core.inner.Fuzziness.{createFuzz, monadicFuzziness}
import com.phasmidsoftware.number.core.inner.Notation.{Asterisk, Ellipsis}
import com.phasmidsoftware.number.core.numerical.NumberParser
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.Try

class FuzzinessSpec extends AnyFlatSpec with should.Matchers {

  private val p = NumberParser
  val sAlpha = "0.0072973525693(11)"

  behavior of "generalNumber"
  it should "parse 1." in {
    val z = p.parseAll(p.generalNumber, "1.")
    z should matchPattern { case p.Success(p.RealNumber(false, "1", None, None), _) => }
  }
  it should "parse 1.0" in {
    val z = p.parseAll(p.generalNumber, "1.0")
    z should matchPattern { case p.Success(p.RealNumber(false, "1", Some("0"), None), _) => }
  }
  it should "parse 1.00" in {
    val z = p.parseAll(p.generalNumber, "1.00")
    z should matchPattern { case p.Success(p.RealNumber(false, "1", Some("00"), None), _) => }
  }
  it should "parse 1.000 as fuzzy" in {
    val z = p.parseAll(p.generalNumber, "1.000")
    z should matchPattern { case p.Success(p.RealNumber(false, "1", Some("000"), None), _) => }
  }
  it should "parse G as fuzzy" in {
    val z = p.parseAll(p.generalNumber, gDigits)
    z.get shouldBe p.NumberWithFuzziness(p.RealNumber(sign = false, "6", Some("67430"), None), Some("(15)"), Some("-11"))
  }

  behavior of "maybeNumber"
  it should "" in {
    val z = p.parseAll(p.maybeNumber, gDigits)
    z.get.get.isExact shouldBe false
    z.get.get.fuzz.get shouldBe AbsoluteFuzz(1.5E-15, Gaussian)
  }

  behavior of "number"
  it should "" in {
    val z: p.ParseResult[FuzzyNumber] = p.parseAll(p.number, gDigits)
    z.get.isExact shouldBe false
    z.get.fuzz.get shouldBe AbsoluteFuzz(1.5E-15, Gaussian)
  }

  behavior of "StringParser"
  it should "" in {
    val x = NumberParser
    val q: Try[FuzzyNumber] = x.parseNumber(gDigits)
    q.get.isExact shouldBe false
    q.get.fuzz.get shouldBe AbsoluteFuzz(1.5E-15, Gaussian)
  }

  behavior of "fuzz"
  it should "parse *" in {
    val z = p.parseAll(p.fuzz, Asterisk)
    z should matchPattern { case p.Success(Some(Asterisk), _) => }
  }
  it should "parse ..." in {
    val z = p.parseAll(p.fuzz, Ellipsis)
    z should matchPattern { case p.Success(Some(Ellipsis), _) => }
  }
  it should "parse (5)" in {
    val z = p.parseAll(p.fuzz, "(5)")
    z should matchPattern { case p.Success(Some("(5)"), _) => }
  }
  it should "parse (15)" in {
    val z = p.parseAll(p.fuzz, "(15)")
    z should matchPattern { case p.Success(Some("(15)"), _) => }
  }
  it should "fail to parse (315)" in {
    // NOTE too many fuzz digits
    val z = p.parseAll(p.fuzz, "(315)")
    z should matchPattern { case p.Failure(_, _) => }
  }
  it should "fail to parse .." in {
    val z = p.parseAll(p.fuzz, "..")
    z should matchPattern { case p.Failure(_, _) => }
  }

  behavior of "exponent"
  it should "parse E-11" in {
    val z = p.parseAll(p.exponent, "E-11")
    z should matchPattern { case p.Success(_, _) => }
    z.get shouldBe "-11"
  }

  behavior of "numberWithFuzziness"
  it should "parse 1.0*" in {
    val z = p.parseAll(p.numberWithFuzziness, s"1.0$Asterisk")
    z should matchPattern { case p.Success(_, _) => }
    z.get shouldBe p.NumberWithFuzziness(p.RealNumber(sign = false, "1", Some("0"), None), Some(Asterisk), None)
  }
  it should "parse 1.0..." in {
    val z: p.ParseResult[p.NumberWithFuzziness] = p.parseAll(p.numberWithFuzziness, s"1.0$Ellipsis")
    z should matchPattern { case p.Success(_, _) => }
    z.get shouldBe p.NumberWithFuzziness(p.RealNumber(sign = false, "1", Some("0"), None), Some(Ellipsis), None)
  }
  it should "parse G" in {
    val z: p.ParseResult[p.NumberWithFuzziness] = p.parseAll(p.numberWithFuzziness, gDigits)
    z should matchPattern { case p.Success(_, _) => }
    z.get shouldBe p.NumberWithFuzziness(p.RealNumber(sign = false, "6", Some("67430"), None), Some("(15)"), Some("-11"))
  }
  it should "parse alpha" in {
    val z: p.ParseResult[p.NumberWithFuzziness] = p.parseAll(p.numberWithFuzziness, sAlpha)
    z should matchPattern { case p.Success(_, _) => }
    z.get shouldBe p.NumberWithFuzziness(p.RealNumber(sign = false, "0", Some("0072973525693"), None), Some("(11)"), None)
  }

  behavior of "Fuzz.toString"
  it should "work for 1/0.5/Box" in {
    val target = AbsoluteFuzz(0.5, Box)
    target.getQualifiedString(1) shouldBe(true, "1.0[5]")
  }
  it should "work for 1/0.005/Box" in {
    val target = AbsoluteFuzz(0.005, Box)
    target.getQualifiedString(1) shouldBe(true, "1.000[5]")
  }
  it should "work for 1/0.5/Gaussian" in {
    val target = AbsoluteFuzz(0.5, Gaussian)
    target.getQualifiedString(1) shouldBe(true, "1.0(5)") // #1082: one digit states 0.5 exactly; #203 made it "1.00(50)"
  }
  it should "work for 1/0.005/Gaussian" in {
    val target = AbsoluteFuzz(0.005, Gaussian)
    target.getQualifiedString(1) shouldBe(true, "1.000(5)") // #1082: one digit states 0.005 exactly; #203 made it "1.0000(50)"
  }
  it should "work for Planck" in {
    val target = AbsoluteFuzz(5E-41, Gaussian)
    // DERIVED (#1082): 5E-41 is one digit, at the seventh place of the mantissa, so the value is rounded there, half up.
    target.getQualifiedString(6.62607015E-34) shouldBe(true, "6.6260702(5)E-34") // #203: was "6.6260701(5)E-34", truncated
  }
  it should "work for Avagadro" in {
    val target = AbsoluteFuzz(5E16, Gaussian)
    target.getQualifiedString(6.02214076E23) shouldBe(true, "6.0221408(5)E+23") // #1082, as Planck; #203: was "6.0221407(5)E+23", truncated
  }
  it should "work for 3.1415927*" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("3.1415927*")
    xy.get.isExact shouldBe false
    val z: FuzzyNumber = xy.get
    val q: Option[String] = z.fuzz.map(f => f.getQualifiedString(3.1415927)._2)
    q should matchPattern { case Some("3.14159270[5]") => }
  }
  it should "work for 3.1416" in {
    val target = FuzzyNumber("3.1416")
    target.toString shouldBe "3.1416"
  }

  behavior of "parse"
  it should "work for 2.*" in {
    val xy = FuzzyNumber.parse("2.*")
    xy.get.fuzz should matchPattern { case Some(AbsoluteFuzz(0.5, Box)) => }
    xy.get.fuzz.get.normalizeShape should matchPattern { case AbsoluteFuzz(0.2886751345948129, Gaussian) => }
  }

  behavior of "createFuzz"
  it should "work for None" in {
    createFuzz(None) shouldBe None
  }
  it should "work for 0" in {
    createFuzz(Some(0)) shouldBe Some(RelativeFuzz(1.6E-16, Box))
  }
  it should "work for 1" in {
    createFuzz(Some(1)) shouldBe Some(RelativeFuzz(3.2E-16, Box))
  }
  it should "work for 5" in {
    createFuzz(Some(5)) shouldBe Some(RelativeFuzz(5.12E-15, Box))
  }

  behavior of "render"
  private val z = summon[HasValue[Double]]
  it should "render Pi" in {
    z.render(3.1415927) shouldBe "3.141592700000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000"
  }
  it should "render Planck" in {
    z.render(6.62607015E-34) shouldBe "6.62607015000000000000E-34"
  }
  it should "render Avagadro" in {
    z.render(6.02214076E23) shouldBe "6.02214076000000000000E+23"
  }

  behavior of "Box.wiggle"
  it should "be likely for 1.251*" in {
    val xy = FuzzyNumber.parse("1.251*")
    xy.isSuccess shouldBe true
    val x: FuzzyNumber = xy.get
    val z: Option[Fuzziness[Double]] = x.fuzz
    z.isDefined shouldBe true
    val q: Fuzziness[Double] = z.get
    q.shape should matchPattern { case Box => }
    // NOTE until #870 these were all 0.00025: the confidence was ignored for a box.
    // DERIVED: a fraction c of a uniform error on [-l, l] lies beyond l (1 - c), with l = 0.0005
    q.shape.wiggle(0.0005) shouldBe 3.415E-4 +- 1E-15
    q.shape.wiggle(0.0005, 0.1) shouldBe 4.5E-4 +- 1E-15
    q.shape.wiggle(0.0005, 0.9) shouldBe 5.0E-5 +- 1E-15
  }

  behavior of "Fuzziness.wiggle"
  it should "be likely for 1.251* (box)" in {
    val xy = FuzzyNumber.parse("1.251*")
    xy.isSuccess shouldBe true
    val x: FuzzyNumber = xy.get
    val z: Option[Fuzziness[Double]] = x.fuzz
    z.isEmpty shouldBe false
    val q: Fuzziness[Double] = z.get
    // NOTE until #870 these were all 0.00025: the confidence was ignored for a box.
    // DERIVED: l (1 - c), with l = 0.0005
    q.wiggle() shouldBe 3.415E-4 +- 1E-15
    q.wiggle(0.1) shouldBe 4.5E-4 +- 1E-15
    q.wiggle(0.9) shouldBe 5.0E-5 +- 1E-15
  }

  behavior of "Trapezoid.wiggle (5.0040)"
  // NOTE this test used to assert a Box of 0.00125 and carried 0.0016496802557953638 beside it in
  // a comment, which is the answer it gives again now. Both operands are uncertain: "4.00*" says
  // so outright, with AbsoluteFuzz(0.005) = 0.00125 relative, and "1.251" says so by the
  // decimal-places convention of `Fuzziness.fuzzForDouble` -- more than two places, so uncertain
  // in the last digit, AbsoluteFuzz(0.0005) = 3.9968E-4 relative. Their ratio is 3.13, well inside
  // the negligibleRatio of 10, so neither may be dropped.
  //
  // Before #682, "4.00*" parsed to the Rational 4, `alignValueTypes` kept both operands Rational, and
  // 1.251's contribution never appeared: the product came out as a plain Box carrying only the
  // declared fuzz. Now that a fuzzy number always carries a Double, the two boxes convolve, which
  // is what a Trapezoid is, and the half-widths sum to the tolerance: 3.9968E-4 + 0.00125 =
  // 0.00164968.
  it should "be likely for 5.0040" in {
    val xy: Option[FuzzyNumber] = for {
      a <- FuzzyNumber.parse("1.251").toOption
      b <- FuzzyNumber.parse("4.00*").toOption
      x <- (a doMultiply  b).asNumber
    } yield x
    xy.isDefined shouldBe true
    val x: FuzzyNumber = xy.get
    val z: Option[Fuzziness[Double]] = x.fuzz
    z.isDefined shouldBe true
    val q: Fuzziness[Double] = z.get
    q should matchPattern { case RelativeFuzz(_, _) => }
    q.shape shouldBe Trapezoid.ofHalfWidths(3.9968025579536375E-4, 0.00125)
    q.style shouldBe true
    val h: Option[Fuzziness[Double]] = q.normalize(x.toNominalDouble.getOrElse(Double.NaN), relative = true)
    val r = h.get.asInstanceOf[RelativeFuzz[Double]].tolerance
    r shouldBe 0.0016496802557953638
    h.get.shape.wiggle(r, 0.0) shouldBe Double.PositiveInfinity
    // NOTE was 8.503197442046363E-4, b - a, for every confidence on the flat top (#870).
    // DERIVED: 0.9 exceeds the ratio a / b = 0.32, so this is the flat top: b (1 - 0.9), b = 0.00125
    h.get.shape.wiggle(r, 0.9) shouldBe 1.25E-4 +- 1E-15
    h.get.shape.wiggle(r, 1) shouldBe 0
  }
  behavior of "Trapezoid.wiggle"
  it should "be b (1 - c) in flat-top region" in {
    val t = Trapezoid.ofHalfWidths(1.0, 2.0)
    // threshold = a/b = 0.5; flat-top when confidence > threshold
    // NOTE these were both b - a = 1.0, independent of the confidence (#870).
    t.wiggle(3.0, 0.0) shouldBe Double.PositiveInfinity
    t.wiggle(3.0, 0.6) shouldBe 0.8 +- 1E-12 // DERIVED: b (1 - c) = 2 * 0.4
    t.wiggle(3.0, 0.9) shouldBe 0.2 +- 1E-12 // DERIVED: 2 * 0.1
    t.wiggle(3.0, 1.0) shouldBe 0.0
  }
  it should "be in ramp region for p > threshold" in {
    val t = Trapezoid.ofHalfWidths(1.0, 2.0)
    // threshold = a/b = 0.5; ramp region when confidence < threshold
    t.wiggle(3.0, 0.2) shouldBe (3.0 - 2 * math.sqrt(1.0 * 2.0 * 0.2)) +- 1E-10
    t.wiggle(3.0, 0.4) shouldBe (3.0 - 2 * math.sqrt(1.0 * 2.0 * 0.4)) +- 1E-10
  }
  it should "be continuous at the boundary" in {
    val t = Trapezoid.ofHalfWidths(1.0, 2.0)
    val threshold = (2.0 - 1.0) / 2.0 // = 0.5
    t.wiggle(3.0, threshold) shouldBe (3.0 - math.sqrt(2 * 1 * (1 + 2 * 0.5))) +- 1E-10
  }
  it should "work for the triangle case (a==b)" in {
    val t = Trapezoid.ofHalfWidths(2.0, 2.0)
    t.wiggle(4.0) shouldBe 1.7478898783585204 +- 1E-10
    t.wiggle(4.0, 0.75) shouldBe (4.0 - 2 * math.sqrt(4.0 * 0.75)) +- 1E-10 // ≈ 0.536
    t.wiggle(4.0, 0.0) shouldBe Double.PositiveInfinity
    t.wiggle(4.0, 1.0) shouldBe 0.0
  }

  behavior of "Trapezoid.probability"
  it should "work in flat-top region" in {
    val t = Trapezoid.ofHalfWidths(1.0, 2.0)
    t.probability(3.0, 0.0) shouldBe 0.0
    t.probability(3.0, 0.5) shouldBe 0.25 // x/b = 0.5/2
    t.probability(3.0, 1.0) shouldBe 0.5 // (b-a)/b = threshold
  }
  it should "work in ramp region" in {
    val t = Trapezoid.ofHalfWidths(1.0, 2.0)
    t.probability(3.0, 2.0) shouldBe 0.875 +- 1E-10
    t.probability(3.0, 3.0) shouldBe 1.0
  }
  it should "be consistent with wiggle (round-trip)--in ramp region only" in {
    val t = Trapezoid.ofHalfWidths(1.0, 2.0)
    // threshold = a/b = 0.5; ramp region when confidence < threshold
    for (confidence <- Seq(0.1, 0.2, 0.3, 0.4)) {
      t.probability(3.0, t.wiggle(3.0, confidence)) shouldBe (1 - confidence) +- 1E-10
    }
  }

  behavior of "Trapezoid.sigma"
  it should "match sum of Box variances" in {
    val t = Trapezoid.ofHalfWidths(1.0, 2.0)
    t.sigma(3.0) shouldBe math.sqrt((1.0 + 4.0) / 3.0) +- 1E-10
  }
  it should "degenerate correctly to Box case" in {
    // Trapezoid(0, b) should have same sigma as Box(b)
    val t = Trapezoid.ofHalfWidths(0.0, 2.0) // NOTE: requires relaxing require(a<=b) to require(a>=0)
    t.sigma(2.0) shouldBe Box.toGaussianAbsolute(2.0) +- 1E-10
  }

  behavior of "Box-like trapezoid"
  it should "behave like Box(b) when a << b" in {
    val t = Trapezoid.ofHalfWidths(0.1, 10.0)
    // Well within flat-top region: probability should match Box(b) closely
    // Box.probability(l, x) = x/l; Trapezoid.probability in flat-top = x/b
    t.probability(10.1, 5.0) shouldBe Box.probability(10.0, 5.0) +- 0.01
    t.probability(10.1, 8.0) shouldBe Box.probability(10.0, 8.0) +- 0.01
    // In flat-top, wiggle is b (1 - c), as Box(b)'s is l (1 - c) (#870; these were b - a = 9.9)
    t.wiggle(10.1, 0.5) shouldBe Box.wiggle(10.0, 0.5) +- 1E-9 // DERIVED: 10 * 0.5
    t.wiggle(10.1, 0.8) shouldBe Box.wiggle(10.0, 0.8) +- 1E-9 // DERIVED: 10 * 0.2
    // Near the edge, diverges from Box
    t.probability(10.1, 10.0) shouldBe Box.probability(10.0, 10.0) +- 0.1
  }

  behavior of "AbsoluteFuzz convolution Box*Box"
  it should "produce a Trapezoid" in {
    val f1 = AbsoluteFuzz(1.0, Box)
    val f2 = AbsoluteFuzz(2.0, Box)
    val result = f1 * (f2, true, 1.0)
    result.shape shouldBe Trapezoid.ofHalfWidths(1.0, 2.0)
    result.asInstanceOf[AbsoluteFuzz[Double]].magnitude shouldBe 3.0
  }
  it should "normalizeShape to Gaussian" in {
    val f1 = AbsoluteFuzz(1.0, Box)
    val f2 = AbsoluteFuzz(2.0, Box)
    val result = (f1 * (f2, true, 1.0)).normalizeShape
    result should matchPattern { case AbsoluteFuzz(_, Gaussian) => }
    result.asInstanceOf[AbsoluteFuzz[Double]].magnitude shouldBe
      math.sqrt(5.0 / 3.0) +- 1E-10
  }
  behavior of "RelativeFuzz convolution Box*Box"
  it should "produce a Trapezoid" in {
    val f1 = RelativeFuzz[Double](0.01, Box)
    val f2 = RelativeFuzz[Double](0.02, Box)
    val result = f1 * (f2, true, 1.0)
    result.shape shouldBe Trapezoid.ofHalfWidths(0.01, 0.02)
    result.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.03 +- 1E-10
  }
  it should "normalizeShape to Gaussian" in {
    val f1 = RelativeFuzz[Double](0.01, Box)
    val f2 = RelativeFuzz[Double](0.02, Box)
    val result = (f1 * (f2, true, 1.0)).normalizeShape
    result should matchPattern { case RelativeFuzz(_, Gaussian) => }
    result.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe
      math.sqrt((0.01 * 0.01 + 0.02 * 0.02) / 3.0) +- 1E-10
  }
  it should "be symmetric" in {
    val f1 = RelativeFuzz[Double](0.01, Box)
    val f2 = RelativeFuzz[Double](0.02, Box)
    (f1 * (f2, true, 1.0)) shouldBe (f2 * (f1, true, 1.0))
  }
  it should "combine two Boxes as a Trapezoid" in {
    import com.phasmidsoftware.number.core.numerical.FuzzyNumber

    // proton-electron mass ratio
    val ratio = FuzzyNumber(1836.15267343)
    val ratioEstimate = FuzzyNumber(1836.1526734)

    // This is supposed to generate a fuzzy number with Trapezoid-type fuzziness.
    val ratioError = ratio `doSubtract` ratioEstimate
    println(ratioError)
    ratioError.isProbablyZero(0.3) shouldBe true
  }

  behavior of "RelativeFuzz.wiggle with Trapezoid"
  it should "work in flat-top region" in {
    val f = RelativeFuzz[Double](0.03, Trapezoid.ofHalfWidths(0.01, 0.02))
    // threshold = a/b = 0.01/0.02 = 0.5; flat-top when confidence > threshold
    // NOTE these were both b - a = 0.01, independent of confidence (#870).
    f.wiggle(0.6) shouldBe 0.008 +- 1E-15 // DERIVED: b (1 - c) = 0.02 * 0.4
    f.wiggle(0.9) shouldBe 0.002 +- 1E-15 // DERIVED: 0.02 * 0.1
  }
  it should "work in ramp region" in {
    val f = RelativeFuzz[Double](0.03, Trapezoid.ofHalfWidths(0.01, 0.02))
    // ramp region when confidence < a/b = 0.5
    f.wiggle(0.3) shouldBe
      (0.03 - 2 * math.sqrt(0.01 * 0.02 * 0.3)) +- 1E-10
  }
  it should "be consistent with probability (round-trip)" in {
    val t = Trapezoid.ofHalfWidths(0.01, 0.02)
    val f = RelativeFuzz[Double](0.03, t)
    // threshold = a/b = 0.5; ramp region when confidence < threshold
    for (confidence <- Seq(0.1, 0.2, 0.3, 0.4)) {
      val w = f.wiggle(confidence)
      t.probability(0.03, summon[HasValue[Double]].toDouble(w)) shouldBe (1 - confidence) +- 1E-10
    }
  }

  behavior of "RelativeFuzz convolution Trapezoid*Gaussian"
  it should "normalize Trapezoid to Gaussian before convolving" in {
    val t = Trapezoid.ofHalfWidths(0.01, 0.02)
    val f1 = RelativeFuzz[Double](0.03, t)
    val f2 = RelativeFuzz[Double](0.05, Gaussian)
    val result = f1.normalizeShape * (f2, true, 1.0)
    result should matchPattern { case RelativeFuzz(_, Gaussian) => }
    result.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe
      Gaussian.convolutionProduct(t.sigma(0.03), 0.05, independent = true) +- 1E-10
  }

  behavior of "Gaussian.wiggle"
  it should "be likely for 5.0040" in {
    val xy: Option[FuzzyNumber] = for (a <- FuzzyNumber.parse("1.250(2)").toOption; b <- FuzzyNumber.parse("4.00*").toOption; x <- (a doMultiply b).asNumber) yield x
    xy.isDefined shouldBe true
    val x: FuzzyNumber = xy.get
    val z: Option[Fuzziness[Double]] = for (y <- x.fuzz; w <- x.toNominalDouble; v <- y.normalize(w, relative = true)) yield v
    //    x.fuzz flatMap (_.normalize(x.toDouble, true))
    z.isDefined shouldBe true
    val q: Fuzziness[Double] = z.get
    q should matchPattern { case RelativeFuzz(_, _) => }
    q.shape should matchPattern { case Gaussian => }
    q.style shouldBe true
    val r = q.asInstanceOf[RelativeFuzz[Double]].tolerance
    // NOTE (#714): was 0.0020580412706533817, which carried the spurious correlation term.
    // The operands are unchanged: x = 0.002/1.25 = 1.600E-3 and y = (0.005/4)/sqrt(3) = 7.217E-4,
    // and sqrt(x² + y² + x²y²) is this value where sqrt(x² + y² + xy) was the old one.
    r shouldBe 0.0017552306591062802 +- 0.0000000001
    q.shape.wiggle(r, 0.0) shouldBe Double.PositiveInfinity
    q.shape.wiggle(r, 0.1) shouldBe (r * 1.1630871536766743 / Gaussian.sigma) +- 0.00001
    q.shape.wiggle(r, 0.2) shouldBe (r * 0.9061938024368233 / Gaussian.sigma) +- 0.00001
    q.shape.wiggle(r, 0.3) shouldBe (r * 0.7328690779592166 / Gaussian.sigma) +- 0.00001
    q.shape.wiggle(r, 0.4) shouldBe (r * 0.5951160814499948 / Gaussian.sigma) +- 0.00001
    q.shape.wiggle(r, 0.5) shouldBe (r * 0.47693627620446977 / Gaussian.sigma) +- 0.00001
    // NOTE (#714): was 0.0013881277425362257. It is the only absolute figure in this block, so it
    // moves by exactly the ratio r moved by, 0.852861; the line above says the same thing in terms
    // of r and did not move at all.
    q.shape.wiggle(r, 0.5) shouldBe 0.0011838850887970986 +- 0.000001
    q.shape.wiggle(r, 0.6) shouldBe (r * 0.37080715859355795 / Gaussian.sigma) +- 0.00001
    q.shape.wiggle(r, 0.7) shouldBe (r * 0.27246271472675443 / Gaussian.sigma) +- 0.00001
    q.shape.wiggle(r, 0.8) shouldBe (r * 0.1791434546212916 / Gaussian.sigma) +- 0.00001
    q.shape.wiggle(r, 0.9) shouldBe (r * 0.08885599049425764 / Gaussian.sigma) +- 0.00001
    q.shape.wiggle(r, 1) shouldBe 0
  }
  it should "define the following ranges" in {
    val x = FuzzyNumber.zero
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(0.5) shouldBe 0.6744897501960815
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(0.75) shouldBe 0.3186393639643751
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(0.25) shouldBe 1.1503493803760079
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(0.1) shouldBe 1.6448536269514729
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(0.01) shouldBe 2.5758293035489004
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(0.001) shouldBe 3.2905267314918945
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(0.0001) shouldBe 3.8905918864131213
  }
  it should "be likely." in {
    val x = FuzzyNumber.zero
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(1 - 0.6827) shouldBe 1.0000217133229987
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(1 - 0.95) shouldBe 1.9599639845400538
    x.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get.wiggle(1 - 0.997) shouldBe 2.9677379253417824
  }
  it should "pass the sanity check for converting from Box to Gaussian" in {
    val x = FuzzyNumber.zero
    val y = x.addFuzz(AbsoluteFuzz(1, Box))
    // NOTE was 0.5, for every confidence (#870). DERIVED: l (1 - oneSigma) = 0.683
    y.fuzz.get.wiggle() shouldBe 0.683 +- 1E-12
    val fuzz = y.fuzz
    val z = fuzz.map(f => f.normalizeShape)
    z.get shouldBe AbsoluteFuzz[Double](0.5773502691896258, Gaussian)
    z.get.wiggle() shouldBe 0.5777208291983995
  }

  behavior of "probability"
  it should "work for a box" in {
    val fuzz = FuzzyNumber.zero.addFuzz(AbsoluteFuzz(1, Box)).fuzz.get
    fuzz.shape.probability(1.0, 0.0) shouldBe 0.0
    fuzz.shape.probability(1.0, 0.25) shouldBe 0.25
    fuzz.shape.probability(1.0, 0.5) shouldBe 0.5
    fuzz.shape.probability(1.0, 1.0) shouldBe 1.0
  }
  it should "work for a Gaussian" in {
    val fuzz: Fuzziness[Double] = FuzzyNumber.zero.addFuzz(AbsoluteFuzz(1, Gaussian)).fuzz.get
    fuzz.shape.probability(1.0, 0.6744897501960815) shouldBe 0.5 +- 1E-6
    fuzz.shape.probability(1.0, 0.3186393639643751) shouldBe 0.25 +- 1E-6
    fuzz.shape.probability(1.0, 1.1503493803760079) shouldBe 0.75 +- 1E-6
    fuzz.shape.probability(1.0, 1.6448536269514729) shouldBe 0.9 +- 1E-6
    fuzz.shape.probability(1.0, 2.5758293035489004) shouldBe 0.99 +- 1E-6
    fuzz.shape.probability(1.0, 3.2905267314918945) shouldBe 0.999 +- 1E-6
    fuzz.shape.probability(1.0, 3.8905918864131213) shouldBe 0.9999 +- 1E-6
  }

  behavior of "map"
  it should "work" in {
    val fuzz = RelativeFuzz(1E-15, Box)
    // NOTE a match rather than asInstanceOf (#244), so a wrong type fails with its value.
    val n: FuzzyNumber = FuzzyNumber(Value.fromInt(1), PureNumber, None).addFuzz(fuzz) match {
      // NOTE since #330 every Number is a FuzzyNumber: what the type test meant is that it has a fuzz.
      case f if f.fuzz.isDefined => f
      case other => fail(s"addFuzz did not give a fuzzy number: $other")
    }
    val op = MonadicOperationExp
    val r: Option[Value] = Operations.doTransformValueMonadic(n.nominalValue)(op.functions)
    r.isDefined shouldBe true
    val q = n.make(r.get, PureNumber)
    val x = q.toNominalDouble
    val v = x.get
    val z: Option[Fuzziness[Double]] = Fuzziness.map[Double, Double, Double](1, v, relative = true, op.relativeFuzz, Some(fuzz))
    val w = z.toString
    w shouldBe "Some(RelativeFuzz(1.0E-15,Box))"
  }

  behavior of "power"
  it should "work for e∧x" in {
    //    pending // WI14 (Issue #197)
    val two = FuzzyNumber("2.00[2]")
    val nominalValueOfTwo = 2
    val relativeErrorOfTwo = 0.01
    val z: FuzzyNumber = FuzzyNumber.exp(two).scale(PureNumber)
    // NOTE (#896) was 0.02, the first-order term t r alone. A Box adds the curvature term ½ t² r² (exp's
    // relative curvature is t²), so that it covers the wider side.
    // DERIVED: 2 x 0.01 + ½ 2² 0.01² = 0.0202; Wolfram: Exp[1/50] - 1 = 0.020201340026756, the wider side itself.
    z.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe (nominalValueOfTwo * relativeErrorOfTwo + math.pow(nominalValueOfTwo * relativeErrorOfTwo, 2) / 2) +- 1.0E-10
  }

  behavior of "fuzz"
  it should "work" in {
    val op = MonadicOperationInvert
    val t = -0.009003823032986082 // the input to the inversion.
    val x = -111.06393321330684 // the output from the inversion.
    val fuzz = Some(RelativeFuzz(1.0846958231396446E-9, Gaussian))
    val q: Option[Fuzziness[Double]] = monadicFuzziness(op, t, x, fuzz)
    q.get shouldBe RelativeFuzz(1.0846958231396446E-9, Gaussian)
  }

  behavior of "decimalPlaces"

  // NOTE tested as the round trip rather than against a table of magnitudes, because that is what
  // the method is for: it is the inverse of halfLastPlace, and nothing else about it matters (#689).
  it should "invert halfLastPlace for every place count we might meet" in {
    for (places <- 0 to 60)
      Fuzziness.halfLastPlace(places) match {
        case AbsoluteFuzz(magnitude: Double, Box) =>
          withClue(s"places=$places magnitude=$magnitude: ") {
            Fuzziness.decimalPlaces(magnitude) shouldBe Some(places)
          }
        case f =>
          fail(s"halfLastPlace($places) gave $f, which is not an absolute Box fuzz")
      }
  }

  it should "give gamma's fifty places" in {
    // NOTE this is the number that makes RealField.render state all of gamma rather than a Double's
    // sixteen; gammaDigits is written to 50 places, so its fuzz is half of the 51st.
    Fuzziness.decimalPlaces(5.0E-51) shouldBe Some(50)
  }

  it should "decline a magnitude that is not a positive finite number" in {
    Fuzziness.decimalPlaces(0.0) shouldBe None
    Fuzziness.decimalPlaces(-1.0E-20) shouldBe None
    Fuzziness.decimalPlaces(Double.NaN) shouldBe None
    Fuzziness.decimalPlaces(Double.PositiveInfinity) shouldBe None
  }

  behavior of "markedPlaces"

  // DERIVED: the most places whose half unit is at least the half-width (#874). Exactly half a unit
  // keeps its place, as "2.5*" parses to; anything more drops to the next place up.
  it should "never understate the half-width" in {
    for (places <- -3 to 60)
      Fuzziness.halfLastPlace(places) match {
        case AbsoluteFuzz(magnitude: Double, Box) =>
          withClue(s"places=$places magnitude=$magnitude: ") {
            Fuzziness.markedPlaces(magnitude) shouldBe Some(places)
            Fuzziness.markedPlaces(magnitude * 1.01) shouldBe Some(places - 1)
            Fuzziness.markedPlaces(magnitude / 1.01) shouldBe Some(places)
          }
        case f =>
          fail(s"halfLastPlace($places) gave $f, which is not an absolute Box fuzz")
      }
  }

  // DERIVED: 0.00035 <= 0.0005 but > 0.00005, so three places; 0.01 > 0.005, so one; 30 <= 50, so -2.
  it should "place the examples #874 gives" in {
    Fuzziness.markedPlaces(0.00035) shouldBe Some(3)
    Fuzziness.markedPlaces(0.01) shouldBe Some(1)
    Fuzziness.markedPlaces(0.005) shouldBe Some(2)
    Fuzziness.markedPlaces(30.0) shouldBe Some(-2)
  }

  it should "decline a half-width that is not a positive finite number" in {
    Fuzziness.markedPlaces(0.0) shouldBe None
    Fuzziness.markedPlaces(-1.0E-20) shouldBe None
    Fuzziness.markedPlaces(Double.NaN) shouldBe None
    Fuzziness.markedPlaces(Double.PositiveInfinity) shouldBe None
  }

  behavior of "relativePrecisionFloor (#743, #750)"

  // NOTE the value is pinned because it is a claim about IEEE 754 rather than a tuning knob: two
  // whole ULPs at the top of a binade, below which an error cannot be told from the rounding of
  // one operation. It read `Fuzziness.AssumedRelativeUlp * 2` = 3.2E-16 until #743, under a comment
  // claiming this number.
  it should "be four unit roundoffs, which is what its comment always claimed" in {
    // Wolfram: 4 * 2^-53 = 4.4408920985006261617E-16, and 1.6E-16 * 2 = 3.2E-16.
    Fuzziness.relativePrecisionFloor.toDouble shouldBe 4.440892098500626E-16
    Fuzziness.relativePrecisionFloor shouldBe IEEE754.UnitRoundoff * 4
    // NOTE since #744 the last line would not compile without `toDouble` on both sides if the two
    // were of different dimensions. They are not: both are `RelativeTolerance`, which is #750's
    // point -- there is one floor and it is a ratio.
    Fuzziness.relativePrecisionFloor should not be Fuzziness.AssumedRelativeUlp * 2
  }

  // NOTE this is #750: the floor is a RATIO, so as an absolute half-width it is whatever four unit
  // roundoffs of the value come to, and only at a value of 1 is that the 4.44E-16 the old single
  // absolute floor used. The three rows are the measurement in the issue.
  it should "convert to an absolute half-width only through a value" in {
    Fuzziness.precisionFloorAt(1.0).toDouble shouldBe 4.440892098500626E-16
    Fuzziness.precisionFloorAt(1000.0).toDouble shouldBe 4.440892098500626E-13
    Fuzziness.precisionFloorAt(0.001).toDouble shouldBe 4.440892098500626E-19
    // The sign of the value cannot matter: a half-width is a width.
    Fuzziness.precisionFloorAt(-1000.0).toDouble shouldBe Fuzziness.precisionFloorAt(1000.0).toDouble
    // At an exact zero there is no scale to hide under, so nothing is below the floor and the pair
    // is convolved properly rather than waved through as noise.
    Fuzziness.precisionFloorAt(0.0).toDouble shouldBe 0.0
  }

  /**
    * The fuzz of a `Field` that is a fuzzy `Number`, for the shape assertions below.
    */
  private def fuzzOf(f: Field): Option[Fuzziness[Double]] =
    (f.asNumber collect { case n: FuzzyNumber => n.fuzz }).flatten

  // NOTE this is the regression test, and it is about SHAPE rather than magnitude. A value of 2.5
  // carries a half-ULP fuzz of 4.0E-16, so the pair should meet Rule 1 and come back a Box rather
  // than promoted by the full convolution -- which is the promotion Rule 1 exists to prevent.
  //
  // NOTE the shape is asserted on the FUZZ and not on the render, which is #750's correction to
  // this test. `AbsoluteFuzz.getQualifiedString` chooses its brackets with
  // `if (shape == Gaussian) "()" else "[]"`, so a Box and a Trapezoid render IDENTICALLY -- and
  // until #750 this test passed with square brackets while the fuzz it was describing was a
  // Trapezoid of 1.1208E-15. It asserted a string that cannot see the distinction in its own name.
  it should "keep a Box a Box where both magnitudes are double-precision noise" in {
    val fuzzy = FuzzyNumber(
      Value.fromDouble(Some(2.5)), PureNumber, Some(Fuzziness.doublePrecision.normalize(2.5, relative = false).get))
    fuzzy.fuzz.get shouldBe AbsoluteFuzz(4.0000000000000004E-16, Box)
    val sum = RealField(fuzzy).add(RealField(fuzzy))
    fuzzOf(sum) should matchPattern { case Some(AbsoluteFuzz(_, Box)) => }
    sum.render shouldBe "5.≈" // #900: noise is marked ≈; #874 had "5.00000000000000*", #591 "5.000000000000000*", and before that "5.0000000000000000[8]"
  }

  // NOTE 3.0 behaves the same way, and until #750 it did not: its 4.8E-16 cleared the fixed gate
  // and was convolved, ending as a Gaussian. Nothing about 3.0 makes its half-ULP fuzz less like
  // rounding than 2.5's, which is the whole of #750 in one pair of tests.
  it should "keep a Box a Box at 3.0 too, where the fixed gate used to promote it" in {
    val fuzzy = FuzzyNumber(
      Value.fromDouble(Some(3.0)), PureNumber, Some(Fuzziness.doublePrecision.normalize(3.0, relative = false).get))
    fuzzy.fuzz.get shouldBe AbsoluteFuzz(4.8E-16, Box)
    val sum = RealField(fuzzy).add(RealField(fuzzy))
    fuzzOf(sum) should matchPattern { case Some(AbsoluteFuzz(_, Box)) => }
    sum.render shouldBe "6.≈" // #900: noise is marked ≈; #874 had "6.00000000000000*", #591 "6.000000000000000*", and before that "6.00000000000000000[96]"
  }

  // NOTE the complement, and the one that proves Rule 3 still exists: a fuzz that is a GENUINE
  // uncertainty rather than rounding -- 1E-10 on a value of 3.0 is one part in thirty billion,
  // five orders above that value's own noise floor -- still goes to the full convolution and is
  // still promoted. #750 moved the gate, it did not remove the rule.
  it should "still convolve where the fuzz is genuine rather than rounding" in {
    val fuzzy = FuzzyNumber(Value.fromDouble(Some(3.0)), PureNumber, Some(AbsoluteFuzz(1.0E-10, Box)))
    val sum = RealField(fuzzy).add(RealField(fuzzy))
    fuzzOf(sum) should matchPattern { case Some(AbsoluteFuzz(_, _: Trapezoid)) => }
  }

  behavior of "a stated fuzz (#1088)"

  it should "hold a fuzz built from written digits exactly, beside its Double" in {
    // DERIVED: half the last of two places is 5·10⁻³ = 1/200; 67 in the last of four places is 67/10000.
    Fuzziness.halfLastPlace(2).stated shouldBe Some(Rational(1, 200))
    Fuzziness.lastPlaceDigits(67, 4).stated shouldBe Some(Rational(67, 10000))
    Fuzziness.halfLastPlace(2) shouldBe AbsoluteFuzz(0.005, Box)
  }

  it should "leave the stated value out of equality, hashing, toString and the extractor" in {
    val stated = AbsoluteFuzz(0.005, Box, Some(Rational(1, 200)))
    val computed = AbsoluteFuzz(0.005, Box)
    stated shouldBe computed
    stated.hashCode shouldBe computed.hashCode
    stated.toString shouldBe "AbsoluteFuzz(0.005,Box)"
    stated match { case AbsoluteFuzz(m, s) => (m, s) shouldBe (0.005, Box) }
    val relative = RelativeFuzz[Double](0.0061, Box, Some(Rational(61, 10000)))
    relative shouldBe RelativeFuzz[Double](0.0061, Box)
    relative.toString shouldBe "RelativeFuzz(0.0061,Box)"
    relative match { case RelativeFuzz(t, s) => (t, s) shouldBe (0.0061, Box) }
  }

  it should "drop the stated value when a fuzz is computed from it" in {
    Fuzziness.halfLastPlace(2).normalize(2.0, relative = true).flatMap(_.stated) shouldBe None
    Fuzziness.halfLastPlace(2).normalize(2.0, relative = false).flatMap(_.stated) shouldBe Some(Rational(1, 200))
  }

  it should "write a stated percentage as it was stated" in {
    // NOTE without the stated value, a percentage is written to about two significant figures.
    RelativeFuzz[Double](0.01234, Box, Some(Rational(617, 50000))).asPercentage shouldBe "1.234%"
    RelativeFuzz[Double](0.01234, Box).asPercentage shouldBe "1.2%"
  }
}
