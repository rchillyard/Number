/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.util

import com.phasmidsoftware.number.algebra.eager.*
import com.phasmidsoftware.number.algebra.util.LatexRenderer
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Test suite for LatexRenderer instances for algebra types.
  */
class LatexRendererInstancesSpec extends AnyFlatSpec with Matchers {

  import LatexRenderer.*
  import RationalNumber.given

  behavior of "Rational LatexRenderer"

  it should "render integers without denominator" in {
    Rational(5).toLatex shouldBe "5"
    Rational(0).toLatex shouldBe "0"
    Rational(-3).toLatex shouldBe "-3"
  }

  it should "render proper fractions" in {
    Rational(1, 2).toLatex shouldBe "\\tfrac{1}{2}"
    Rational(3, 4).toLatex shouldBe "\\tfrac{3}{4}"
    // NOTE since #1024 a repeating value whose n/d is short is written as the fraction.
    Rational(22, 7).toLatex shouldBe "\\tfrac{22}{7}"
  }

  it should "render infinity as \\infty and NaN as text (#765)" in {
    Rational.infinity.toLatex shouldBe "\\infty"
    Rational.negInfinity.toLatex shouldBe "-\\infty"
    Rational(-7, 0).toLatex shouldBe "-\\infty"
    Rational.NaN.toLatex shouldBe "\\text{NaN}"
    RationalNumber(Rational.infinity).toLatex shouldBe "\\infty"
  }

  it should "render negative fractions" in {
    // NOTE these were -0.5 until #835, when a negative fraction gained the form of a positive one.
    Rational(-1, 2).toLatex shouldBe "-\\tfrac{1}{2}"
    Rational(1, -2).toLatex shouldBe "-\\tfrac{1}{2}" // Rational normalizes sign to numerator
    Rational(-1, 6).toLatex shouldBe "-\\tfrac{1}{6}"
  }

  // Planck's and Boltzmann's constants as fixed by the 2019 SI. Until #769 these came out in Java's
  // notation, 6.62607015E-34, which LaTeX sets as an italic E.
  it should "render a small terminating decimal as a power of ten (#769)" in {
    Rational(BigDecimal("6.62607015E-34")).renderLossless shouldBe "6.62607015E-34"
    Rational(BigDecimal("6.62607015E-34")).toLatex shouldBe "6.62607015 \\times 10^{-34}"
    Rational(BigDecimal("1.380649E-23")).toLatex shouldBe "1.380649 \\times 10^{-23}"
    Rational(BigDecimal("-1.380649E-23")).toLatex shouldBe "-1.380649 \\times 10^{-23}"
  }

  behavior of "RationalNumber LatexRenderer"

  it should "delegate to Rational renderer" in {
    RationalNumber(Rational(1, 2)).toLatex shouldBe "\\tfrac{1}{2}"
    RationalNumber(Rational(7)).toLatex shouldBe "7"
  }

  it should "render half correctly" in {
    RationalNumber.half.toLatex shouldBe "\\tfrac{1}{2}"
  }

  it should "render zero correctly" in {
    RationalNumber.zero.toLatex shouldBe "0"
  }

  it should "render one correctly" in {
    RationalNumber.one.toLatex shouldBe "1"
  }

  it should "render speed of light in furlongs per fortnight" in {
    import com.phasmidsoftware.number.core.inner.Rational.r
    val r: Rational = r"2518256647200000/1397"
    // Wolfram: FactorInteger[1397] is 11 · 127, MultiplicativeOrder[10, 1397] is 42, and the digits are RealDigits of the fractional part.
    // #733 found the period, and the overline held all 42 digits of it; since #926 a period longer
    // than number.render.longest-period (10) is written as the fraction instead.
    r.toLatex shouldBe "\\frac{2518256647200000}{1397}"
  }

  it should "overline a repeating group up to the configured length and no further (#926)" in {
    // DERIVED: 1/300000000 = 0.00000000(3) has a period of 1, 1/17 = 0.(0588235294117647) of 16.
    // NOTE since #1024 the overline is reached only where n/d is wider than
    // number.render.fraction-width (10): 1/300000000 is 11 characters. 22/7 and 1/41, which tested
    // this before, are now written as fractions.
    com.phasmidsoftware.number.core.inner.Notation.longestPeriod shouldBe 10
    Rational(1, 300000000).toLatex shouldBe "0.00000000\\overline{3}"
    Rational(22, 7).toLatex shouldBe "\\tfrac{22}{7}"
    Rational(1, 41).toLatex shouldBe "\\tfrac{1}{41}"
    Rational(1, 17).toLatex shouldBe "\\tfrac{1}{17}"
  }

  it should "keep the sign of a negative repeating decimal (#926)" in {
    Rational(-1, 300000000).toLatex shouldBe "-0.00000000\\overline{3}"
    Rational(-22, 7).toLatex shouldBe "-\\tfrac{22}{7}"
    Rational(-1, 17).toLatex shouldBe "-\\tfrac{1}{17}"
    Rational(-7918, 7919).toLatex shouldBe "-\\frac{7918}{7919}"
  }

  behavior of "Exponential LatexRenderer"

  it should "render logarithmic numbers" in {
    Eager.e.toLatex shouldBe """\mathrm{e}"""
    BinaryExponential(5).toLatex shouldBe "2^5"
  }

  behavior of "InversePower LatexRenderer"

  it should "render square roots" in {
    val sqrt2 = (RationalNumber(Rational(2))).squareRoot
    sqrt2.toLatex shouldBe "\\sqrt{2}"
  }

  it should "render square roots of fractions" in {
    val sqrtHalf = (RationalNumber(Rational(1, 2))).squareRoot
    sqrtHalf.toLatex shouldBe "\\sqrt{\\tfrac{1}{2}}"
  }

  it should "render cube roots" in {
    val cbrt8 = InversePower(3, RationalNumber(Rational(8)))
    cbrt8.toLatex shouldBe "\\sqrt[3]{8}"
  }

  it should "render fifth roots" in {
    val fifthRoot = InversePower(5, RationalNumber(Rational(32)))
    fifthRoot.toLatex shouldBe "\\sqrt[5]{32}"
  }

  it should "render nested roots properly" in {
    val innerSqrt = (RationalNumber(Rational(5, 4))).squareRoot
    innerSqrt.toLatex shouldBe "\\sqrt{1.25}"
  }

  behavior of "QuadraticSolution LatexRenderer"

  it should "render phi constant with LaTeX symbol" in {
    QuadraticSolution.phi.toLatex shouldBe "\\varphi"
  }

  it should "render psi constant with LaTeX symbol" in {
    QuadraticSolution.psi.toLatex shouldBe "\\psi"
  }

  it should "render solution with zero offset as just base" in {
    val solution = QuadraticSolution(RationalNumber(Rational(5)), RationalNumber.zero, 1, false)
    solution.toLatex shouldBe "5"
  }

  it should "render solution with zero base as just offset" in {
    val solution = QuadraticSolution(RationalNumber.zero, RationalNumber(Rational(3)), 1, false)
    solution.toLatex shouldBe "3"
  }

  it should "render solution with zero base and negative branch" in {
    val solution = QuadraticSolution(RationalNumber.zero, RationalNumber(Rational(3)), -1, false)
    solution.toLatex shouldBe "-3"
  }

  it should "render real solution with positive branch (branch 0)" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = (RationalNumber(Rational(2))).squareRoot
    val solution = QuadraticSolution(base, offset, 1, imaginary = false)

    solution.toLatex shouldBe "\\tfrac{1}{2} + \\sqrt{2}"
  }

  it should "render real solution with negative branch (branch 1)" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = (RationalNumber(Rational(2))).squareRoot
    val solution = QuadraticSolution(base, offset, -1, imaginary = false)

    solution.toLatex shouldBe "\\tfrac{1}{2} - \\sqrt{2}"
  }

  it should "render complex solution with positive branch" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = (RationalNumber(Rational(3, 4))).squareRoot
    val solution = QuadraticSolution(base, offset, 1, imaginary = true)

    solution.toLatex shouldBe "\\tfrac{1}{2} + i \\sqrt{\\tfrac{3}{4}}"
  }

  it should "render complex solution with negative branch" in {
    val base = RationalNumber(Rational(1, 2))
    val offset = (RationalNumber(Rational(3, 4))).squareRoot
    val solution = QuadraticSolution(base, offset, -1, imaginary = true)

    solution.toLatex shouldBe "\\tfrac{1}{2} - i \\sqrt{\\tfrac{3}{4}}"
  }

  // #969: a cancelled offset was rendered anyway, and a magnitude other than 1 was reduced to its sign.
  it should "render a solution whose offset has cancelled as its base" in {
    val solution = QuadraticSolution(RationalNumber.half, InversePower(2, 2), 0, imaginary = false)
    solution.toLatex shouldBe "\\tfrac{1}{2}"
    solution.render shouldBe "½"
    QuadraticSolution(RationalNumber.half, InversePower(2, 2), 0, imaginary = true).toLatex shouldBe "\\tfrac{1}{2}"
  }

  it should "render the magnitude of a coefficient other than one" in {
    val offset = InversePower(2, 2)
    QuadraticSolution(RationalNumber.half, offset, 2, imaginary = false).toLatex shouldBe "\\tfrac{1}{2} + 2 \\cdot \\sqrt{2}"
    QuadraticSolution(RationalNumber.half, offset, -3, imaginary = true).toLatex shouldBe "\\tfrac{1}{2} - 3 \\cdot i \\sqrt{2}"
  }

  it should "render solution with integer base and irrational offset" in {
    val base = RationalNumber(Rational(3))
    val offset = (RationalNumber(Rational(5))).squareRoot
    val solution = QuadraticSolution(base, offset, 1, false)

    solution.toLatex shouldBe "3 + \\sqrt{5}"
  }

  it should "render negative base correctly" in {
    val base = RationalNumber(Rational(-2))
    val offset = (RationalNumber(Rational(3))).squareRoot
    val solution = QuadraticSolution(base, offset, 1, false)

    solution.toLatex shouldBe "-2 + \\sqrt{3}"
  }

  behavior of "LinearSolution LatexRenderer"

  it should "render linear solution as its value" in {
    val solution = LinearSolution(RationalNumber(Rational(5)))
    solution.toLatex shouldBe "5"
  }

  it should "render fractional linear solution" in {
    val solution = LinearSolution(RationalNumber(Rational(3, 4)))
    solution.toLatex shouldBe "\\tfrac{3}{4}"
  }

  it should "render linear solution with irrational value" in {
    val value = (RationalNumber(Rational(2))).squareRoot
    val solution = LinearSolution(value)
    solution.toLatex shouldBe "\\sqrt{2}"
  }

  behavior of "Algebraic LatexRenderer (general)"

  it should "handle QuadraticSolution through Algebraic type" in {
    val solution: Algebraic = QuadraticSolution(
      RationalNumber.half,
      (RationalNumber(Rational(5, 4))).squareRoot,
      1, false
    )
    solution.toLatex shouldBe "\\varphi"
  }

  it should "handle LinearSolution through Algebraic type" in {
    val solution: Algebraic = LinearSolution(RationalNumber(Rational(7)))
    solution.toLatex shouldBe "7"
  }

  behavior of "Edge cases and special values"

  it should "handle very large rationals" in {
    Rational(1000000, 1).toLatex shouldBe "1000000"
    Rational(999999, 1000000).toLatex shouldBe "0.999999"
  }

  it should "handle negative zero-like cases" in {
    val solution = QuadraticSolution(RationalNumber.zero, RationalNumber.zero, 1, false)
    solution.toLatex shouldBe "0"
  }

  it should "render unity correctly in various forms" in {
    RationalNumber.one.toLatex shouldBe "1"
    Rational(1).toLatex shouldBe "1"
    Rational(5, 5).toLatex shouldBe "1" // Assuming Rational normalizes
  }

  behavior of "Complex number representations"

  it should "handle the golden ratio phi correctly" in {
    val phi = QuadraticSolution.phi
    phi.toLatex shouldBe "\\varphi"

    // Verify it's the correct value structure
    phi.base shouldBe RationalNumber.half
    phi.offset shouldBe (RationalNumber(Rational(5, 4))).squareRoot
  }

  it should "handle both roots of x² - x - 1 = 0" in {
    // φ = (1 + √5) / 2
    val phi = QuadraticSolution.phi
    phi.toLatex shouldBe "\\varphi"

    // ψ = (1 - √5) / 2
    val psi = QuadraticSolution.psi
    psi.toLatex shouldBe "\\psi"
  }

  behavior of "Complex LatexRenderer (#577)"

  it should "write a + bi, each part in LaTeX" in {
    import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, FuzzyNumber}
    Complex(ComplexCartesian(1, 2)).toLatex shouldBe "1 + 2i"
    Complex(ComplexCartesian(3.14, 1.0)).toLatex shouldBe "3.14 + i"
    // NOTE a rational part is a fraction, not the Unicode glyph that render writes.
    Complex(ComplexCartesian(FuzzyNumber(Rational(1, 2)), FuzzyNumber(Rational(1, 3)))).toLatex shouldBe "\\tfrac{1}{2} + \\tfrac{1}{3}i"
  }

  it should "write a negative imaginary part after a minus sign" in {
    import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, FuzzyNumber}
    // NOTE these were "1 + i-2", "1 + i-1" and "½ + i-22/7".
    Complex(ComplexCartesian(1, -2)).toLatex shouldBe "1 - 2i"
    Complex(ComplexCartesian(1, -1)).toLatex shouldBe "1 - i"
    Complex(ComplexCartesian(FuzzyNumber(Rational(1, 2)), FuzzyNumber(Rational(-22, 7)))).toLatex shouldBe "\\tfrac{1}{2} - \\tfrac{22}{7}i"
  }

  it should "write zero, purely real and purely imaginary values" in {
    import com.phasmidsoftware.number.core.numerical.ComplexCartesian
    Complex(ComplexCartesian(0, 0)).toLatex shouldBe "0"
    Complex(ComplexCartesian(5, 0)).toLatex shouldBe "5"
    Complex(ComplexCartesian(0, 1)).toLatex shouldBe "i"
    Complex(ComplexCartesian(0, -1)).toLatex shouldBe "-i"
    Complex(ComplexCartesian(0, 2)).toLatex shouldBe "2i"
    // NOTE this was "i-3".
    Complex(ComplexCartesian(0, -3)).toLatex shouldBe "-3i"
  }

  behavior of "Integration with existing render method"

  it should "provide LaTeX rendering separate from display rendering" in {
    val solution = QuadraticSolution(
      RationalNumber.half,
      (RationalNumber(Rational(2))).squareRoot,
      1, false
    )

    // LaTeX should be different from render (unless render already produces LaTeX)
    val latex = solution.toLatex
//    val display = solution.render

    // They serve different purposes
    latex should include("\\")  // LaTeX commands
  }
}
