package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.core.FuzzyEq.~=
import com.phasmidsoftware.number.algebra.eager.{Eager, Real}
import com.phasmidsoftware.number.expression.expr.{Expression, Pi}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class FoucaultSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Foucault worksheets"

  // NOTE this builds its inputs the way Foucault.sc does, by parsing (#721). It used to build them
  // by hand, with fuzzes of RelativeFuzz(1E-4) and RelativeFuzz(0.01), which are not what the
  // parser gives, and asserted a length of 67.6514577348514±2% that the worksheet never produced.
  it should "perform Foucault1" in {
    val parsedG: Eager = Eager("9.81*")
    val parsedT: Eager = Eager("16.5*")
    // DERIVED: an asterisk is ±½ unit in the last place, as a Box.
    parsedG.toString shouldBe "Real(9.81±AbsoluteFuzz(0.005,Box))"
    parsedT.toString shouldBe "Real(16.5±AbsoluteFuzz(0.05,Box))"
    val g: Expression = parsedG
    val t: Expression = parsedT
    val expression = g * ((t / Pi / 2) ∧ 2)
    val length: Eager = expression.materialize
    // DERIVED (#971): t² is one Box of half-width 2 × 0.05/16.5 = 0.0060606, and g's is 0.005/9.81 =
    // 5.0968E-4. Two Boxes add their half-widths, so the length's is 0.0065703, a Trapezoid whose flat
    // top is the difference. g used to be dropped, by Rule 2 at a ratio of 11.9, which understated
    // the half-width by 8%; a linear combination now drops a term only beyond a ratio of 200.
    length.toString shouldBe "Real(67.6514577348514±RelativeFuzz(0.0065702900565285886,Trapezoid(0.08409785932721711)))"
    length.render shouldBe "67.6514577348514±0.66%"
    // DERIVED: the same length to the places #202 asked for; the Trapezoid's standard uncertainty is 0.24.
    length.asInstanceOf[Real].renderPlaces(2) shouldBe "67.65(24)"
    length.asInstanceOf[Real].renderPlaces(1) shouldBe "67.7(2)"
    (length ~= Eager(67.65)) shouldBe true
  }
}
