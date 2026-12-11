/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.{Angle, Eager, QuadraticSolution, RationalNumber, Real, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Tests for `CommutativeTypes` and the mirrored cases it replaced (#804).
  */
class CommutativeTypesSpec extends AnyFlatSpec with Matchers {

  behavior of "CommutativeTypes"

  private val WholeAndRational = new CommutativeTypes[WholeNumber, RationalNumber]

  it should "match the two types in either order, giving them in the declared order" in {
    val w = WholeNumber(2)
    val r = RationalNumber(Rational.half)
    (w, r) match {
      case WholeAndRational(a, b) => (a, b) shouldBe(w, r)
      case _ => fail("no match")
    }
    (r, w) match {
      case WholeAndRational(a, b) => (a, b) shouldBe(w, r)
      case _ => fail("no match")
    }
  }

  it should "not match when neither order fits" in {
    (WholeNumber(2), WholeNumber(3)) match {
      case WholeAndRational(_, _) => fail("unexpected match")
      case _ => succeed
    }
  }

  behavior of "Sum.applyExact in either order"

  it should "add a quadratic solution and a number either way round" in {
    val x: Eager = QuadraticSolution.phi
    val y: Eager = WholeNumber(1)
    Sum.applyExact(x, y) shouldBe defined
    Sum.applyExact(y, x) shouldBe Sum.applyExact(x, y)
  }

  it should "add a number and an angle either way round (#447)" in {
    val x: Eager = Angle.pi
    val y: Eager = WholeNumber(1)
    val sum = Sum.applyExact(x, y)
    // Wolfram: N[1 + Pi, 20] = 4.1415926535897932385
    sum.map(_.asInstanceOf[Real].asDouble).get shouldBe 4.141592653589793 +- 1E-15
    Sum.applyExact(y, x) shouldBe sum
  }
}
