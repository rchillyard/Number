/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * The eager instance over `Double`, built by `MathAlgebra.fromField` (#781).
  */
class DoubleAlgebraSpec extends AnyFlatSpec with should.Matchers {

  private given MathAlgebra[Double] = MathAlgebra.double

  private val all = Programs.all.toMap

  behavior of "MathAlgebra.double"

  it should "evaluate the golden ratio" in {
    // NOTE DERIVED: (1 + sqrt 5) / 2.
    Programs.golden[Double] shouldBe 1.618033988749895 +- 1E-15
  }

  it should "agree with its own phi and psi" in {
    val a = summon[MathAlgebra[Double]]
    // NOTE since #786 these are MathAlgebra's defaults, which run the programs, so the first two
    // hold by construction; the identities below are what test them.
    a.phi shouldBe Programs.golden[Double]
    a.psi shouldBe Program.goldenConjugate[Double]
    // NOTE DERIVED: phi + psi = 1 and phi * psi = -1.
    (a.phi + a.psi) shouldBe 1.0 +- 1E-15
    (a.phi * a.psi) shouldBe -1.0 +- 1E-15
  }

  it should "evaluate the functions" in {
    // NOTE DERIVED: sin(pi/2) + cos(0) = 2; ln(e^1) * e^(ln 2) = 2; sinh 1 - cosh 1 = -1/e.
    all("functions")[Double] shouldBe 2.0 +- 1E-15
    all("logs")[Double] shouldBe 2.0 +- 1E-15
    all("hyperbolic")[Double] shouldBe -1 / math.E +- 1E-15
  }

  it should "evaluate the operators, with a leading minus looser than a power" in {
    // NOTE DERIVED: -(2^2), (-2)^2, 2^(3^2), (2^3)^2, 2^-1 and 1 / (2 * 3).
    all("negated power")[Double] shouldBe -4.0
    all("power of a negation")[Double] shouldBe 4.0
    all("right power")[Double] shouldBe 512.0
    all("left power")[Double] shouldBe 64.0
    all("negative exponent")[Double] shouldBe 0.5
    all("quotient of a product")[Double] shouldBe 1.0 / 6 +- 1E-15
  }

  it should "have no imaginary unit" in {
    summon[MathAlgebra[Double]].i.isNaN shouldBe true
    all("Euler")[Double].isNaN shouldBe true
  }
}
