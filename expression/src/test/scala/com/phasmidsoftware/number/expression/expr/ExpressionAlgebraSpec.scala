/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.WholeNumber
import com.phasmidsoftware.number.algebra.grammar.{MathAlgebra, Program}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * `MathAlgebra` used as a typeclass (#780).
  */
class ExpressionAlgebraSpec extends AnyFlatSpec with should.Matchers {

  behavior of "MathAlgebra[Expression]"

  it should "be found in Expression's implicit scope, without an import" in {
    summon[MathAlgebra[Expression]] shouldBe theSameInstanceAs(ExpressionAlgebra)
  }

  it should "interpret a program written against MathAlgebra" in {
    // NOTE derived by hand from ExpressionAlgebra's constructors: number(1) is One, and the
    // square root is Power with a literal one half.
    Program.golden[Expression] shouldBe
      BiFunction(BiFunction(One, BiFunction(Literal(WholeNumber(5)), Literal(Rational.half), Power), Sum), Half, Product)
  }

  // #786: ExpressionAlgebra overrides MathAlgebra's default phi and psi, which run Program.golden
  // and Program.goldenConjugate, with the exact roots Root.phi and Root.psi. An override is a
  // second definition, so it is tested against the program. `==` would be the wrong test: an
  // Expression's equality is its representation (#724), and these are different trees.
  private def value(x: Expression): Double = x.approximation(true).map(_.value.toDouble).getOrElse(Double.NaN)

  it should "give a phi with the value of Program.golden (#786)" in {
    ExpressionAlgebra.phi shouldBe Root.phi
    // NOTE DERIVED: (1 + sqrt 5) / 2 = 1.6180339887498948482...
    value(Program.golden[Expression]) shouldBe value(ExpressionAlgebra.phi) +- 1E-15
    value(ExpressionAlgebra.phi) shouldBe 1.618033988749895 +- 1E-15
  }

  it should "give a psi with the value of Program.goldenConjugate (#786)" in {
    ExpressionAlgebra.psi shouldBe Root.psi
    // NOTE DERIVED: (1 - sqrt 5) / 2 = -0.6180339887498948482...
    value(Program.goldenConjugate[Expression]) shouldBe value(ExpressionAlgebra.psi) +- 1E-15
    value(ExpressionAlgebra.psi) shouldBe -0.618033988749895 +- 1E-15
  }

  // NOTE the agreement should be exact, and is not yet: the program materializes to a fuzzy Real,
  // where Root.phi materializes to the exact QuadraticSolution(1/2, sqrt(5/4), 1). That is #789.
  it should "agree exactly with Program.golden and Program.goldenConjugate (#789)" in {
    pendingUntilFixed {
      Program.golden[Expression].materialize shouldBe Root.phi.materialize
      (Program.goldenConjugate[Expression].materialize shouldBe Root.psi.materialize): Unit
    }
  }
}
