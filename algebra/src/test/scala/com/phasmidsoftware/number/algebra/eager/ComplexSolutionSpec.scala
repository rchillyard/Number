/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, FuzzyNumber}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.Success

class ComplexSolutionSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Complex.fuzzyEqv"

  // NOTE fuzzyEqv used to drop its confidence and call isSame with the default, oneSigma (#574).
  // A smaller confidence is looser: it is the tail probability below which two values differ.
  it should "use the confidence it is given (#574)" in {
    val a = FuzzyComplex(ComplexCartesian(FuzzyNumber("1.00(5)"), FuzzyNumber(0)))
    val b = FuzzyComplex(ComplexCartesian(FuzzyNumber("1.08"), FuzzyNumber(0)))
    a.fuzzyEqv(0.317)(b) shouldBe Success(false)
    a.fuzzyEqv(0.05)(b) shouldBe Success(true)
  }

  behavior of "toMonotone (#921)"
  it should "be None, not throw, for an imaginary number" in {
    FuzzyComplex(ComplexCartesian(FuzzyNumber(0), FuzzyNumber(1))).toMonotone shouldBe None
  }
}
