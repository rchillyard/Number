/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.WholeNumber
import com.phasmidsoftware.number.algebra.grammar.MathAlgebra
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * `MathAlgebra` used as a typeclass (#780).
  */
class ExpressionAlgebraSpec extends AnyFlatSpec with should.Matchers {

  /**
    * The golden ratio, (1 + √5) / 2, written once against `MathAlgebra`.
    */
  private def golden[E](using a: MathAlgebra[E]): E =
    a.product(a.sum(a.number(1), a.squareRoot(a.number(5))), a.half)

  behavior of "MathAlgebra[Expression]"

  it should "be found in Expression's implicit scope, without an import" in {
    summon[MathAlgebra[Expression]] shouldBe theSameInstanceAs(ExpressionAlgebra)
  }

  it should "interpret a program written against MathAlgebra" in {
    // NOTE derived by hand from ExpressionAlgebra's constructors: number(1) is One, and the
    // square root is Power with a literal one half.
    golden[Expression] shouldBe
      BiFunction(BiFunction(One, BiFunction(Literal(WholeNumber(5)), Literal(Rational.half), Power), Sum), Half, Product)
  }
}
