/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Gaussian}
import com.phasmidsoftware.number.core.numerical.FuzzyDouble.FuzzyDoubleIsNumeric
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FuzzyDoubleSpec extends AnyFlatSpec with Matchers {

  behavior of "FuzzyDouble.compare"

  // DERIVED: an exact 1 and an exact 2 differ by 1, far outside the double-precision fuzz that
  // subtraction gives them. Until #328 the first of these was 0.
  it should "order two exact values both ways" in {
    FuzzyDoubleIsNumeric.compare(FuzzyDouble(1), FuzzyDouble(2)) shouldBe -1
    FuzzyDoubleIsNumeric.compare(FuzzyDouble(2), FuzzyDouble(1)) shouldBe 1
    FuzzyDoubleIsNumeric.compare(FuzzyDouble(-3), FuzzyDouble(-2)) shouldBe -1
  }

  it should "find a value equal to itself" in {
    FuzzyDoubleIsNumeric.compare(FuzzyDouble(2), FuzzyDouble(2)) shouldBe 0
  }

  // DERIVED: 1.0 ± 0.5 against 1.2 differs by 0.2, inside one sigma of 0.5; against 3.0 it differs
  // by 2.0, four sigma out.
  it should "find values equal when their difference is within the fuzz" in {
    val x = FuzzyDouble(1.0, Some(AbsoluteFuzz(0.5, Gaussian)))
    FuzzyDoubleIsNumeric.compare(x, FuzzyDouble(1.2)) shouldBe 0
    FuzzyDoubleIsNumeric.compare(FuzzyDouble(1.2), x) shouldBe 0
    FuzzyDoubleIsNumeric.compare(x, FuzzyDouble(3.0)) shouldBe -1
  }

  it should "sort a list in ascending order" in {
    List(FuzzyDouble(3), FuzzyDouble(1), FuzzyDouble(2)).sorted shouldBe List(FuzzyDouble(1), FuzzyDouble(2), FuzzyDouble(3))
  }

  behavior of "FuzzyDouble arithmetic"

  /** The absolute half-width of a FuzzyDouble's fuzz, whichever style it is held in. */
  private def absoluteFuzz(f: FuzzyDouble): Option[Double] =
    f.fuzz.flatMap(_.normalize(f.x, relative = false)) collect { case AbsoluteFuzz(m: Double, _) => m }

  // DERIVED: an exact 2 carries only double-precision fuzz, about 4E-16, so the sum keeps the
  // 0.5. Until #847 this threw "incompatible styles".
  it should "add an exact value to one with an absolute fuzz" in {
    val x = FuzzyDouble(1.0, Some(AbsoluteFuzz(0.5, Gaussian)))
    val z = FuzzyDoubleIsNumeric.plus(x, FuzzyDouble(2))
    z.x shouldBe 3.0
    absoluteFuzz(z).get shouldBe 0.5 +- 1E-9
  }

  // DERIVED: GUM §5.1.2, a sum's absolute uncertainties combine in quadrature: √(0.3² + 0.4²) = 0.5.
  it should "add two absolute fuzzes in quadrature" in {
    val x = FuzzyDouble(1.0, Some(AbsoluteFuzz(0.3, Gaussian)))
    val y = FuzzyDouble(2.0, Some(AbsoluteFuzz(0.4, Gaussian)))
    absoluteFuzz(FuzzyDoubleIsNumeric.plus(x, y)).get shouldBe 0.5 +- 1E-9
    absoluteFuzz(FuzzyDoubleIsNumeric.minus(x, y)).get shouldBe 0.5 +- 1E-9
  }

  // DERIVED: GUM §5.1.2 and its note on higher-order terms: for a product of independent values
  // the relative variance is r₁² + r₂² + r₁²r₂². 10 ± 0.5 and 2 ± 0.1 are both 5%, so 20 has
  // √(0.0025 + 0.0025 + 0.00000625) = 7.0755%, which is ± 1.41510.
  it should "multiply two absolute fuzzes as relative ones" in {
    val x = FuzzyDouble(10.0, Some(AbsoluteFuzz(0.5, Gaussian)))
    val y = FuzzyDouble(2.0, Some(AbsoluteFuzz(0.1, Gaussian)))
    val z = FuzzyDoubleIsNumeric.times(x, y)
    z.x shouldBe 20.0
    absoluteFuzz(z).get shouldBe 20 * math.sqrt(0.0025 + 0.0025 + 0.0025 * 0.0025) +- 1E-9
  }

  behavior of "FuzzyDouble.addFuzz"

  // DERIVED: an exact value given a fuzz has that fuzz and no other (#327).
  it should "give an exact value the fuzz it is given" in {
    FuzzyDouble(10).addFuzz(AbsoluteFuzz(0.5, Gaussian)) shouldBe FuzzyDouble(10, Some(AbsoluteFuzz(0.5, Gaussian)))
  }

  // DERIVED: GUM §5.1.2, two Gaussian components combine in quadrature: 0.5 × √2 = 0.70711.
  // NOTE addFuzz passes `independent = false`, but AbsoluteFuzz.* does not read the flag when both
  // shapes are Gaussian, so the components are treated as independent, which is what adding a
  // second source of uncertainty means.
  it should "add a second fuzz to the first in quadrature" in {
    val once = FuzzyDouble(10).addFuzz(AbsoluteFuzz(0.5, Gaussian)).asInstanceOf[FuzzyDouble]
    once.addFuzz(AbsoluteFuzz(0.5, Gaussian)) should matchPattern {
      case FuzzyDouble(10.0, Some(AbsoluteFuzz(m: Double, Gaussian))) if math.abs(m - 0.5 * math.sqrt(2)) < 1E-12 =>
    }
  }
}
