/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.{Angle, Eager, NaturalExponential, Real}
import org.scalatest.concurrent.TimeLimits.failAfter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import org.scalatest.time.{Seconds, Span}

// NOTE: PiTranscendental and ETranscendental were removed in 1.13.0, having been deprecated in
// favour of Pi and E. The tests that exercised AbstractTranscendental THROUGH them are re-pointed
// at Pi and E where those can answer the same question, and dropped where the question was only
// about the wrapper. The class no longer needs @nowarn("cat=deprecation").
class TranscendentalSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Transcendental constants"

  it should "normalize Pi to Angle" in {
    val normalized = Pi.normalize
    normalized shouldBe a[Angle]
    normalized.asInstanceOf[Angle].toDouble shouldBe Math.PI +- 1e-10
  }

  it should "normalize E to NaturalExponential" in {
    val normalized = E.normalize
    normalized shouldBe a[NaturalExponential]
    normalized.asInstanceOf[NaturalExponential].toDouble shouldBe Math.E +- 1e-10
  }

  it should "normalize L2 to Real" in {
    val normalized = L2.normalize
    normalized shouldBe a[Real]
    normalized.asInstanceOf[Real].toDouble shouldBe Math.log(2.0) +- 1e-10
  }

  it should "normalize lgE to Real" in {
    val normalized = LgE.normalize
    normalized shouldBe a[Real]
    normalized.asInstanceOf[Real].toDouble shouldBe 1.4426950408889634 +- 1e-10
  }

  it should "normalize EulerMascheroni to itself" in {
    val normalized = EulerMascheroni.normalize
    // Euler-Mascheroni constant γ ≈ 0.5772156649
    normalized.render shouldBe "\uD835\uDEFE"
    normalized shouldBe EulerMascheroni
  }


  it should "materialize Pi to Angle" in {
    val materialized = Pi.materialize
    materialized shouldBe a[Angle]
    materialized.asInstanceOf[Angle].toDouble shouldBe Math.PI +- 1e-10
  }

  it should "materialize E to NaturalExponential" in {
    val materialized = E.materialize
    materialized shouldBe a[NaturalExponential]
    materialized.asInstanceOf[NaturalExponential].toDouble shouldBe Math.E +- 1e-10
  }

  it should "materialize 𝛾 to Real" in {
    val materialized: Eager = EulerMascheroni.materialize
    materialized shouldBe a[Real]
    materialized shouldBe Real.𝛾
    materialized.asInstanceOf[Real].toDouble shouldBe 0.57721566490153286060651209 +- 1e-20
  }

  it should "have correct isAtomic" in {
    L2.isAtomic shouldBe true
    LgE.isAtomic shouldBe true
    EulerMascheroni.isAtomic shouldBe true
  }

  behavior of "old tests"

  behavior of "Transcendental"
  it should "evaluate pi" in {
    Pi.evaluateAsIs shouldBe Some(Eager.pi)
  }
  it should "evaluate e" in {
    E.evaluateAsIs shouldBe Some(Eager.e)
  }
  it should "evaluate l2" in {
    L2.evaluateAsIs shouldBe None
    L2.fuzzy should matchPattern { case Real(_, _) => }
    L2.fuzzy.render shouldBe "0.693147180559945≈" // #906: ln is within one ULP (Wolfram: Log[2] = 0.69314718055994530942); was "0.69314718055995*"
  }
  // Test for (fixed) Issue #124
  it should "evaluate lg2e" in {
    LgE.evaluateAsIs shouldBe None
    (Two ∧ LgE.expression).materialize shouldEqual Eager.e
  }
  // NOTE both of these asserted the sixteen places a Double holds. gamma is known to fifty and
  // says so in its own fuzz, and now renders to fifty (#689).
  it should "evaluate gamma" in {
    val expected = "0.57721566490153286060651209008240243104215933593992*"
    EulerMascheroni.evaluateAsIs.get.render shouldBe expected
    EulerMascheroni.fuzzy.render shouldBe expected
  }
  // NOTE "expression pi" and "expression e" stood here, asserting that PiTranscendental and
  // ETranscendental wrapped Pi and E. With the wrappers gone the question no longer exists.
  it should "expression l2" in {
    L2.expression shouldEqual Two.ln
  }
  it should "simplify pi" in {
    val actual = Pi.simplify
    val expected = Pi
    actual shouldBe expected
  }
  it should "simplify e" in {
    E.simplify shouldBe E
  }
  it should "simplify l2" in {
    L2.simplify === Two.ln
  }
  // NOTE `function` belongs to Transcendental, which Pi is not -- it is a ScalarConstant -- so
  // this asks the same thing (sin π = 0) through UniFunction instead.
  it should "function 1" in {
    val result = UniFunction(Pi, Sine).materialize
    val expected = Eager.zero
    result shouldEqual expected
  }
  it should "function 2" in {
    val natLog2 = L2
    val result = natLog2.function(Exp).simplify
    result.materialize shouldEqual Eager.two
  }
  it should "render" in {
    Pi.render shouldBe "\uD835\uDED1"
    L2.render shouldBe "ln(2)"
  }

  behavior of "toString (#730)"

  // NOTE these are case objects, so what this replaces was the compiler's own toString -- "L2",
  // which says less than render's "ln(2)". render still gives the name alone, as it should.
  it should "show the name and the value, where render shows the name alone" in {
    L2.toString shouldBe "ln(2) \u2248 0.693147180559945≈" // #906
    L2.render shouldBe "ln(2)"
    LgE.toString shouldBe "log2e \u2248 1.44269504088896*" // #874: a Trapezoid is marked, as a Box is; #203 had "1.4426950408889634(15)"
    LgE.render shouldBe "log2e"
  }

  // NOTE this is #730's own test, written yesterday, and it pinned sixteen places because that is
  // what toString gave. The toString is unchanged -- it forces an approximation and renders it --
  // but what it renders now carries all fifty of gamma's places (#689).
  it should "show the value of an inexact Transcendental too" in {
    EulerMascheroni.isExact shouldBe false
    EulerMascheroni.toString shouldBe
        "\uD835\uDEFE \u2248 0.57721566490153286060651209008240243104215933593992*"
    EulerMascheroni.render shouldBe "\uD835\uDEFE"
  }

  // NOTE function builds an anonymous subclass, not a case object, so this used to be the
  // Object identity hash: AbstractTranscendental$$anon$1@8d00968f.
  it should "show the value of a Transcendental built by function" in {
    val negated = L2.function(Negate)
    negated.toString shouldBe "-(ln(2)) \u2248 -0.693147180559945≈" // #906
    negated.render shouldBe "-(ln(2))"
  }

  // NOTE this is a regression test for a HANG (#739), so it carries a time limit: without one a
  // regression would wedge CI rather than fail it. ln(ln 2) is about -0.367, so the outer ln is
  // the log of a negative, and toString forces an approximation -- which used not to terminate.
  it should "terminate for a Transcendental whose value has no real log" in {
    failAfter(Span(10, Seconds)) {
      val lnlnln = L2.function(Ln).function(Ln)
      lnlnln.render shouldBe "ln(ln(ln(2)))"
      lnlnln.toString shouldBe "ln(ln(ln(2)))"
    }
  }

  it should "not be used by render, which must never call toString" in {
    // NOTE Renderable's own NOTE warns against the other direction; this pins that we took
    // the safe one, since a render that called toString would recurse forever here.
    noException should be thrownBy L2.render
    noException should be thrownBy L2.toString
  }

  behavior of "a transcendental plus an algebraic number (#805)"

  it should "materialize phi + gamma, with the exact number on either side" in {
    // Wolfram: N[GoldenRatio + EulerGamma, 25] = 2.195249653651427708811099
    def value(x: Expression): Double = x.materialize.asInstanceOf[Real].asDouble
    value(BiFunction(Root.phi, EulerMascheroni, Sum)) shouldBe 2.1952496536514277 +- 1E-15
    value(BiFunction(EulerMascheroni, Root.phi, Sum)) shouldBe 2.1952496536514277 +- 1E-15
    value(BiFunction(One, EulerMascheroni, Sum)) shouldBe 1.5772156649015329 +- 1E-15
  }
}
