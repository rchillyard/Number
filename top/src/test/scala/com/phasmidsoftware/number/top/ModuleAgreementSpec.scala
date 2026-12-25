package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.eager.{NaturalExponential, Real, WholeNumber}
import com.phasmidsoftware.number.core.numerical.FuzzyNumber
import com.phasmidsoftware.number.algebra.util.LatexRenderer
import com.phasmidsoftware.number.expression.expr.Expression
import com.phasmidsoftware.number.expression.parse.ExpressionParser.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * #906: the same value written or rendered through each module should agree.
  */
class ModuleAgreementSpec extends AnyFlatSpec with Matchers {

  private val latex = summon[LatexRenderer[Expression]]

  behavior of "a stated uncertainty in the LaTeX grammar (#906)"

  it should "read 1836.15267343(11) as Real does, not as a product with 11" in {
    // DERIVED: was 1836.15267343 × 11 = 20197.67940773, by implicit multiplication.
    math"1836.15267343(11)" shouldBe Real("1836.15267343(11)")
    math"1836.15267343(11)".render shouldBe "1836.15267343(11)"
  }
  it should "read a stated uncertainty before an exponent" in {
    math"1836.15267343(11)E-3".render shouldBe "1.83615267343(11)"
  }
  it should "still read 2(3) as a product, since a stated uncertainty needs a fraction" in {
    math"2(3)".render shouldBe "6"
  }

  behavior of "LaTeX from lazymath (#906)"

  it should "write a simplified square root as LaTeX, as puremath does" in {
    latex.toLatex(puremath"\sqrt{2}") shouldBe """\sqrt{2}"""
    latex.toLatex(lazymath"\sqrt{2}") shouldBe """\sqrt{2}"""
  }

  behavior of "2e in each module (#906, item 1)"

  it should "render 2e alike in core and algebra, marked as noise" in {
    // Wolfram: N[2 E, 17] = 5.4365636569180905
    val core = FuzzyNumber.parse("2e").get.render
    core shouldBe puremath"\e * 2".materialize.render
    core shouldBe "5.43656365691809≈"
  }

  behavior of "e's symbol (#906, item 2)"

  it should "write e as e in every module" in {
    FuzzyNumber.e.render shouldBe "e"
    math"\e".render shouldBe "e"
    puremath"\e".render shouldBe "e"
  }

  behavior of "e squared (#906, items 3 and 6b)"

  it should "keep e² exact in every module" in {
    FuzzyNumber.parse("e²").get.render shouldBe "e²"
    math"\e^2" shouldBe NaturalExponential(WholeNumber(2))
    math"\e^2".render shouldBe "e²"
    puremath"\e^2".materialize.render shouldBe "e²"
    lazymath"\e^2".materialize.render shouldBe "e²"
    lazymath"\exp(2)".materialize.render shouldBe "e²"
  }
  it should "write e² in LaTeX as a power of e from puremath and lazymath" in {
    latex.toLatex(puremath"\e^2") shouldBe """\mathrm{e}^{2}"""
    latex.toLatex(lazymath"\e^2") shouldBe """\mathrm{e}^{2}"""
    latex.toLatex(lazymath"\e^{1/2}") shouldBe """\mathrm{e}^{\tfrac{1}{2}}"""
  }
  it should "still take ln of e² back to 2" in {
    lazymath"\ln{\e^2}".materialize shouldBe WholeNumber(2)
  }

  behavior of "a product's LaTeX (#906, item 6c)"

  it should "write the factors in the order render does" in {
    lazymath"\e * 2".render shouldBe "2·e"
    latex.toLatex(lazymath"\e * 2") shouldBe """2 \cdot \mathrm{e}"""
    latex.toLatex(lazymath"2 * \e") shouldBe """2 \cdot \mathrm{e}"""
  }

  behavior of "a sum at the top level (#906, item 7)"

  it should "render without parentheses of its own" in {
    puremath"1 + \pi".render shouldBe "1 + 𝛑"
    lazymath"1 + \pi".render shouldBe "1 + 𝛑"
  }
  it should "keep the parentheses an operand needs" in {
    lazymath"2 * (1 + \pi)".render shouldBe "2·(1 + 𝛑)"
    lazymath"\exp(1 + \pi)".render shouldBe "exp(1 + 𝛑)"
  }

  behavior of "0.1 × 3 (#906, item 4)"

  it should "be exactly 0.3 in core and algebra, from a Double or a String" in {
    (FuzzyNumber(0.1) doMultiply FuzzyNumber(3)).render shouldBe "0.3"
    (Real(0.1) * Real(3.0)).render shouldBe "0.3"
    math"0.1 * 3".render shouldBe "0.3"
  }
  it should "mark the Double Scala computes, 0.30000000000000004, as noise in both" in {
    FuzzyNumber(0.1 * 3.0).render shouldBe "0.3≈"
    Real(0.1 * 3.0).render shouldBe "0.3≈"
  }
}
