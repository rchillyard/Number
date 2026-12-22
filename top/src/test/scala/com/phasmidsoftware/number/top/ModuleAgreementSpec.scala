package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.eager.Real
import com.phasmidsoftware.number.algebra.util.LatexRenderer
import com.phasmidsoftware.number.expression.expr.Expression
import com.phasmidsoftware.number.parse.ExpressionParser.*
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
}
