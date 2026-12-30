/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.core.{Lazy, Valuable}
import com.phasmidsoftware.number.algebra.eager.{Eager, WholeNumber}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * `Valuable.sum` and `Lazy.add` (#517, #520), beside the `product` and `multiply` they mirror;
  * and `Valuable.maybeStructure` (#519).
  * The expected values are DERIVED: 2 + 3 = 5 and 2 × 3 = 6.
  */
class ValuableArithmeticSpec extends AnyFlatSpec with should.Matchers {

  private val two: Expression = Literal(WholeNumber(2))
  private val three: Expression = Literal(WholeNumber(3))
  private val eagerTwo: Eager = WholeNumber(2)
  private val eagerThree: Eager = WholeNumber(3)

  behavior of "Lazy.add"

  it should "add two expressions" in {
    two.add(three) match {
      case x: Expression => x.materialize shouldBe WholeNumber(5)
      case x => fail(s"expected an Expression but got $x")
    }
  }

  behavior of "Valuable.sum"

  it should "add two Lazy values lazily" in {
    two.sum(three) match {
      case x: Lazy => x.materialize shouldBe WholeNumber(5)
      case x => fail(s"expected a Lazy value but got $x")
    }
  }

  it should "add a Lazy and an Eager value lazily, in either order" in {
    two.sum(eagerThree) match {
      case x: Lazy => x.materialize shouldBe WholeNumber(5)
      case x => fail(s"expected a Lazy value but got $x")
    }
    eagerTwo.sum(three) match {
      case x: Lazy => x.materialize shouldBe WholeNumber(5)
      case x => fail(s"expected a Lazy value but got $x")
    }
  }

  it should "add two Eager values eagerly" in {
    (eagerTwo: Valuable).sum(eagerThree) shouldBe WholeNumber(5)
  }

  behavior of "Valuable.product"

  it should "multiply as sum adds" in {
    two.product(three) match {
      case x: Lazy => x.materialize shouldBe WholeNumber(6)
      case x => fail(s"expected a Lazy value but got $x")
    }
    (eagerTwo: Valuable).product(eagerThree) shouldBe WholeNumber(6)
  }

  behavior of "Eager.maybeStructure"

  // NOTE declared on Eager since 1.16.0 (#1026): an expression has no Structure until it is materialized.
  it should "be the value itself for a Structure (#519)" in {
    eagerTwo.maybeStructure shouldBe Some(WholeNumber(2))
    two.materialize.maybeStructure shouldBe Some(WholeNumber(2))
  }
}
