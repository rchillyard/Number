/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.core.FuzzyEq.~=
import com.phasmidsoftware.number.algebra.eager.{Eager, RationalNumber, Real}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class HyperbolicSpec extends AnyFlatSpec with should.Matchers {

  behavior of "sinh"

  it should "give exact zero for sinh(0)" in {
    Zero.sinh.simplify shouldBe Zero
  }

  it should "evaluate sinh(1) approximately" in {
    val result = One.sinh
    result.fuzzy.toDouble shouldBe Math.sinh(1.0) +- 1e-10
  }

  it should "evaluate sinh(-1) approximately" in {
    val result = MinusOne.sinh
    result.fuzzy.toDouble shouldBe Math.sinh(-1.0) +- 1e-10
  }

  it should "satisfy sinh(-x) = -sinh(x)" in {
    val x = Two
    (x + (-x)).isZero shouldBe true
    val pos = x.sinh
    val neg = (-x).sinh
    (pos + neg).simplify shouldBe Zero
  }

  it should "satisfy sin(-x) = -sin(x)" in {
    val x = Two
    val pos = x.sin
    val neg = (-x).sin
    (pos + neg).simplify shouldBe Zero
  }

  behavior of "cosh"

  it should "give exact one for cosh(0)" in {
    val simplified = Zero.cosh.simplify
    simplified shouldBe One
  }
  it should "give exact one for cos(0)" in {
    val simplified = Zero.cos.simplify
    simplified shouldBe One
  }

  it should "evaluate cosh(1) approximately" in {
    val result = One.cosh
    result.fuzzy.toDouble shouldBe Math.cosh(1.0) +- 1e-10
  }

  it should "evaluate cosh(-1) approximately" in {
    val result = MinusOne.cosh
    result.fuzzy.toDouble shouldBe Math.cosh(-1.0) +- 1e-10
  }

  it should "satisfy cosh(-x) = cosh(x)" in {
    val x = Two
    val pos = x.cosh
    val neg = (-x).cosh
    (pos + neg).simplify shouldBe (pos * 2).simplify
  }

  behavior of "sinh and cosh together"

  it should "satisfy cosh²(x) - sinh²(x) ~= 1" in {
    // NOTE this was pendingUntilFixed under #193, but the cause was #814: Hyperbolic.evaluate threw
    // for every argument but zero, so cosh(x)² could not be materialized at all.
    val x = Literal(Rational(3, 2))
    val c = x.cosh
    val s = x.sinh
    // NOTE `~=` returns a Boolean, so it must be asserted, not discarded (#677).
    (((c * c) - (s * s)).materialize ~= Eager.one) shouldBe true
  }

  behavior of "Hyperbolic.evaluate (#814)"

  // Wolfram: N[{Cosh[3/2], Sinh[3/2], Cosh[3/2]^2, Sinh[3/2]^2}, 20] =
  // {2.3524096152432473258, 2.1292794550948174968, 5.5338309978888829210, 4.5338309978888829210}
  it should "materialize cosh(x)² and sinh(x)² for a non-zero argument" in {
    val x = Literal(Rational(3, 2))
    (x.cosh * x.cosh).approximation(true).get.value.toDouble shouldBe 5.5338309978888829 +- 1e-12
    (x.sinh * x.sinh).approximation(true).get.value.toDouble shouldBe 4.5338309978888829 +- 1e-12
  }
  it should "evaluate cosh and sinh of a rational and of a Real directly" in {
    Hyperbolic.evaluate(false)(RationalNumber(Rational(3, 2))).approximation(true).get.value.toDouble shouldBe 2.3524096152432473 +- 1e-12
    Hyperbolic.evaluate(true)(RationalNumber(Rational(3, 2))).approximation(true).get.value.toDouble shouldBe 2.1292794550948175 +- 1e-12
    Hyperbolic.evaluate(false)(Real(1.5)).approximation(true).get.value.toDouble shouldBe 2.3524096152432473 +- 1e-12
    Hyperbolic.evaluate(true)(Real(1.5)).approximation(true).get.value.toDouble shouldBe 2.1292794550948175 +- 1e-12
  }
  it should "satisfy cosh²(x) - sinh²(x) = 1" in {
    // NOTE this said "#187 or #193". #187 is now CLOSED and this still fails, so the cause is
    // #193. `pending` was the first statement, so these assertions had never run.
    pendingUntilFixed {
      val x = Literal(Rational(3, 2))
      val c = x.cosh
      val s = x.sinh
      (((c * c) - (s * s)).simplify shouldBe One): Unit
    }
  }
}