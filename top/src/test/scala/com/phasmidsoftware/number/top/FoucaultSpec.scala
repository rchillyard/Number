package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.core.FuzzyEq.~=
import com.phasmidsoftware.number.algebra.eager.Eager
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
    // DERIVED: the relative fuzz is 2 × 0.05/16.5 = 0.0060606..., from t alone. g's relative 5.1E-4
    // contributes nothing: in quadrature the two give 6.082E-3, but their ratio is 11.9, over the
    // negligibleRatio of 10, so Rule 2 drops the smaller (an error of 0.35%, within its bound).
    length.toString shouldBe "Real(67.6514577348514±RelativeFuzz(0.006060606060606061,Box))"
    // NOTE the worksheet asks whether the result should be Gaussian, giving 67.65(25): 0.25 is the
    // standard deviation of this Box, 0.61% × 67.65 / √3. That question of shape is still open.
    length.render shouldBe "67.6514577348514±0.61%"
    (length ~= Eager(67.65)) shouldBe true
  }
}
