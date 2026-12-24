/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{Degree, Percent, Rational}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Methods in core that threw on legitimate input, where the answer exists (#945).
  * The algebra module's counterparts are in algebra's ThrowingApisSpec.
  */
class ThrowingApisSpec extends AnyFlatSpec with should.Matchers {

  behavior of "comparing NaN (#945)"
  it should "order NaN after every number, and equal to itself, as java.lang.Double.compare does" in {
    FuzzyNumber.NaN.compare(FuzzyNumber(1)) shouldBe 1
    FuzzyNumber(1).compare(FuzzyNumber.NaN) shouldBe -1
    FuzzyNumber.NaN.compare(FuzzyNumber.NaN) shouldBe 0
    // DERIVED: java.lang.Double.compare puts NaN last.
    Seq(FuzzyNumber.NaN, FuzzyNumber(2), FuzzyNumber(1)).sortWith(_.compare(_) < 0) shouldBe Seq(FuzzyNumber(1), FuzzyNumber(2), FuzzyNumber.NaN)
  }

  behavior of "toDouble of NaN (#945)"
  it should "be Double.NaN, as IEEE 754 says" in {
    summon[Numeric[FuzzyNumber]].toDouble(FuzzyNumber.NaN).isNaN shouldBe true
    RealField(FuzzyNumber.NaN).toDouble.isNaN shouldBe true
  }

  behavior of "doDivide by a percentage or a number of degrees (#945)"
  it should "divide by 50% to give 2" in {
    // DERIVED: 50% = 1/2, so 1 / 50% = 2.
    FuzzyNumber(1).doDivide(FuzzyNumber(50, Percent)) shouldBe FuzzyNumber(2)
  }
  it should "divide by 30 degrees to give 18/pi" in {
    // Wolfram: N[18/Pi, 17] = 5.7295779513082321
    FuzzyNumber(3).doDivide(FuzzyNumber(30, Degree)).toNominalDouble.get shouldBe 5.7295779513082321 +- 1E-12
  }

  behavior of "Rational.renderAsPercent (#945)"
  it should "widen rather than throw" in {
    // DERIVED: 1000 = 100000%.
    Rational(1000).renderAsPercent(2) shouldBe "100000.00%"
  }
  it should "still pad a short percentage to 4 + places" in {
    Rational(1, 2).renderAsPercent(2) shouldBe " 50.00%"
  }
}
