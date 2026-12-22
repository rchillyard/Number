package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.Real
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * #727: x - x is exactly zero and x / x exactly one, however uncertain x is, because the two
  * operands are one quantity. The rule was already in `matchComplementaryExpressions`, but when x
  * was a `Literal` the operands were folded (-x into a negative literal) before the structural pass
  * could see the pair, and the result carried the doubled fuzz of two independent operands.
  *
  * Expected values: DERIVED, x - x = 0 and x / x = 1 identically.
  */
class ComplementaryLiteralSpec extends AnyFlatSpec with Matchers {

  private val x: Expression = Literal(Real(2.0, 1.0E-8))
  private val a: Expression = Literal(Real(3.0, 1.0E-8))

  behavior of "a fuzzy Literal and its complement (#727)"

  it should "give exactly zero for x - x" in {
    BiFunction(x, UniFunction(x, Negate), Sum).simplify shouldBe Zero
  }
  it should "give exactly zero for -x + x" in {
    BiFunction(UniFunction(x, Negate), x, Sum).simplify shouldBe Zero
  }
  it should "give exactly one for x / x" in {
    BiFunction(x, UniFunction(x, Reciprocal), Product).simplify shouldBe One
  }
  it should "give exactly one for (1/x) * x" in {
    BiFunction(UniFunction(x, Reciprocal), x, Product).simplify shouldBe One
  }
  it should "give exactly zero for (a + x) - (a + x)" in {
    val s = BiFunction(a, x, Sum)
    BiFunction(s, UniFunction(s, Negate), Sum).simplify shouldBe Zero
  }
  it should "leave a + x when (a + x) - x is simplified" in {
    BiFunction(BiFunction(a, x, Sum), UniFunction(x, Negate), Sum).simplify shouldBe a
  }
  it should "still combine two different fuzzy literals" in {
    val result = BiFunction(a, UniFunction(x, Negate), Sum).simplify
    result should not be Zero
    result.materialize.isExact shouldBe false
  }
}
