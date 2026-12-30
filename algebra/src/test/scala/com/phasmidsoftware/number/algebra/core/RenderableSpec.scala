/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.core

import cats.Show
import com.phasmidsoftware.number.algebra.eager.{Angle, Exponential, InversePower, NaturalExponential, RationalNumber, Real, WholeNumber}
import com.phasmidsoftware.number.core.inner.{Gaussian, Rational, RelativeFuzz}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Tests for the one `Show` instance this module declares (#755).
  *
  * Until #755 there were seven, one per type, each of them `Show.show(_.render)` written out
  * again. These tests are deliberately about the RULE rather than about any one type: what they
  * pin is that every `Renderable` here is served, which is the property a per-type declaration
  * cannot have -- `Angle` and `Exponential` each went months with their instance declared and
  * nothing asking for it.
  */
class RenderableSpec extends AnyFlatSpec with Matchers {

  behavior of "the one Show instance for Renderable (#755)"

  // NOTE the premise of the test below, asserted rather than assumed. `show` and `render` agree
  // for an exact Angle and can disagree for a fuzzy one, so a test that happened to pick an exact value
  // would report that the rule held whichever method the instance used. Since #683 both are in units of 𝛑,
  // and they differ in how the fuzz is written: render writes 1% of 0.25 as (25), show as a percentage.
  private val divergent: Angle = Angle(Real(0.25, Some(RelativeFuzz(0.01, Gaussian))))

  it should "have a value whose show and render differ" in {
    divergent.render shouldBe "0.2500(25)𝛑" // DERIVED: 1% of 0.25 is 0.0025
    divergent.show shouldBe "0.250±1%𝛑" // #683: it was 0.785±1%, in radians
    divergent.show should not be divergent.render
  }

  // The #732 contract, asked of `algebra` rather than of `core`: a Show emits what this library
  // can read back, and `show`'s percentage form is not that.
  it should "route through render and not through show" in {
    Show[Angle].show(divergent) shouldBe divergent.render
    Show[Angle].show(divergent) should not be divergent.show
  }

  // Seven types declared their own instance until #755; `Angle` and `Exponential` had been
  // commented out and restored at least once between them. All seven resolve from one place now.
  it should "serve every type that used to declare its own" in {
    val e: NaturalExponential = NaturalExponential(WholeNumber.one)
    Show[Angle].show(Angle.piBy2) shouldBe Angle.piBy2.render
    Show[Exponential].show(e) shouldBe e.render
    Show[NaturalExponential].show(e) shouldBe e.render
    Show[InversePower].show(WholeNumber(4).squareRoot) shouldBe WholeNumber(4).squareRoot.render
    Show[RationalNumber].show(RationalNumber(Rational.half)) shouldBe RationalNumber(Rational.half).render
    Show[Real].show(Real(2)) shouldBe Real(2).render
    Show[WholeNumber].show(WholeNumber(42)) shouldBe "42"
  }

  // NOTE this is the one a plain `Show[Renderable]` would also pass, and it is here because the
  // parameterized instance has to keep passing it: `A` can be `Renderable` itself.
  it should "serve a value typed as Renderable" in {
    val r: Renderable = WholeNumber(42)
    Show[Renderable].show(r) shouldBe "42"
  }

  // NOTE this is what makes the collapse safe to live with. A type that one day needs to show
  // itself differently declares its own instance and wins on specificity, with no ambiguity --
  // which is NOT what happens when two instances of equal specificity exist, as #732 found.
  it should "yield to a more specific instance" in {
    given specific: Show[WholeNumber] = Show.show(_ => "specific")

    Show[WholeNumber].show(WholeNumber(42)) shouldBe "specific"
    Show[Renderable].show(WholeNumber(42)) shouldBe "42"
  }
}
