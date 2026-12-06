package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.core.FuzzyEq.~=
import com.phasmidsoftware.number.algebra.eager.{Eager, Real}
import com.phasmidsoftware.number.core.inner.{Box, RelativeFuzz}
import com.phasmidsoftware.number.expression.expr.{Expression, Pi}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class FoucaultSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Foucault worksheets"
  it should "perform Foucault1" in {
    val g: Expression = Real(9.81, Some(RelativeFuzz(1E-4, Box)))
    val t: Expression = Real(16.5, Some(RelativeFuzz(0.01, Box)))
    val expression = g * ((t / Pi / 2) ∧ 2)
    val length: Eager = expression.materialize
    val string = length.toString
    // NOTE this asserted AbsoluteFuzz(1.3530291546970281) until #680: the same uncertainty, since
    // 0.02 of 67.65 is 1.353. The outermost operation here is a multiplication, which is
    // performed -- and now stated -- in relative space.
    string shouldBe "Real(67.6514577348514±RelativeFuzz(0.02,Box))"
    // NOTE the render changes with the style, and that is by design rather than by accident:
    // `RelativeFuzz.getQualifiedString` gives a percentage for any tolerance coarser than 0.01%
    // and converts to the bracketed form below it. This product is 2%, so it now reads as a
    // percentage where #680 would once have handed the renderer an absolute fuzz. What the
    // percentage form does NOT do is round the value to the figures the tolerance justifies --
    // fifteen digits for an uncertainty in the second -- and that is a pre-existing wart in
    // `render`, not something #680 introduced.
    length.render shouldBe "67.6514577348514±2%"
    //    length.render shouldBe "6.77[14]E+01" // Issue #203
    (length ~= Eager(67.65)) shouldBe true
  }
}
