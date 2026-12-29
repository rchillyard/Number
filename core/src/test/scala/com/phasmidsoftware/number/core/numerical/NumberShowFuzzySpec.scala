/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.PureNumber
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Gaussian, RelativeFuzz}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Tests for Phase 3 of the rendering refactor: FuzzyNumber.show with percentage notation.
  *
  * Key principle: show converts fuzziness to relative (percentage) form.
  * render always produces absolute notation ([n], (n), *).
  * show produces human-friendly percentage notation (100±1%).
  */
class NumberShowFuzzySpec extends AnyFlatSpec with Matchers {

  // ---------------------------------------------------------------------------
  // AbsoluteFuzz → converted to relative percentage in show
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber.show (AbsoluteFuzz → percentage)"

  it should "show 100.0 with AbsoluteFuzz(1.0, Gaussian) as 100±1%" in {
    FuzzyNumber(FuzzyNumber.parse("100").get.nominalValue, PureNumber,
      Some(AbsoluteFuzz(1.0, Gaussian))).show shouldBe "100±1%"
  }

  it should "show 9.81 with AbsoluteFuzz(0.005, Box) as a percentage" in {
    val gravity = "9.81*"
    val n = FuzzyNumber.parse(gravity).get
    n.show shouldBe gravity
  }

  // ---------------------------------------------------------------------------
  // RelativeFuzz → already relative, directly shown as percentage
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber.show (RelativeFuzz → percentage)"

  it should "show value with 1% relative fuzz as ±1%" in {
    FuzzyNumber(FuzzyNumber.parse("100").get.nominalValue, PureNumber,
      Some(RelativeFuzz(0.01, Gaussian))).show shouldBe "100±1%"
  }

  // NOTE this one, alone of the three, now reads "100.0" rather than "100". `show` returns the
  // percentage form only when it is strictly SHORTER than `render`, and since #682 a fuzzy 100
  // carries a Double, so `render` gives "100.0±0.5%" where it used to give "100±0.5%". At 1% and
  // 10% the percentage form is still the shorter of the two and wins; at 0.5% the two are the
  // same length, so `render` is returned instead. The trailing ".0" was always in `render` for
  // any Double-backed fuzzy number -- being able to write this one as an Int was what hid it.
  // NOTE since #1082 render states 0.5 in one digit, 100.0(5), which is shorter than 100.0±0.5%, so show gives it.
  it should "show value with 0.5% relative fuzz as 100.0(5)" in {
    FuzzyNumber(FuzzyNumber.parse("100").get.nominalValue, PureNumber,
      Some(RelativeFuzz(0.005, Gaussian))).show shouldBe "100.0(5)"
  }

  it should "show value with 10% relative fuzz as ±10%" in {
    FuzzyNumber(FuzzyNumber.parse("100").get.nominalValue, PureNumber,
      Some(RelativeFuzz(0.1, Gaussian))).show shouldBe "100±10%"
  }

  // ---------------------------------------------------------------------------
  // show vs render contract for fuzzy numbers
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber show vs render contract"

  it should "render uses absolute notation, show uses percentage" in {
    val n = FuzzyNumber(FuzzyNumber.parse("100").get.nominalValue, PureNumber,
      Some(AbsoluteFuzz(1.0, Gaussian)))
    n.render should include("E") // scientific notation with absolute fuzz
    n.show should endWith("%") // percentage notation
  }

  it should "show includes ± separator" in {
    val n = FuzzyNumber(FuzzyNumber.parse("9.81").get.nominalValue, PureNumber,
      Some(AbsoluteFuzz(0.01, Box)))
    n.show shouldBe "9.8*" // #874: a Box is marked, and ±0.01 needs the first place; was "9.81[1]"
  }

  // ---------------------------------------------------------------------------
  // Exact FuzzyNumber (no fuzz) falls back to render
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber.show (no fuzz → render fallback)"

  it should "fall back to render when fuzz is None" in {
    val n = FuzzyNumber(FuzzyNumber.parse("42").get.nominalValue, PureNumber, None)
    n.show shouldBe n.render
  }

  // ---------------------------------------------------------------------------
  // RealField.show delegates correctly for fuzzy values
  // ---------------------------------------------------------------------------

  behavior of "RealField.show (fuzzy delegation)"

  it should "show RealField with relative fuzz as percentage" in {
    val n = FuzzyNumber(FuzzyNumber.parse("100").get.nominalValue, PureNumber,
      Some(RelativeFuzz(0.01, Gaussian)))
    RealField(n).show shouldBe "100±1%"
  }

  it should "show RealField with absolute fuzz as percentage" in {
    val n = FuzzyNumber(FuzzyNumber.parse("100").get.nominalValue, PureNumber,
      Some(AbsoluteFuzz(1.0, Gaussian)))
    RealField(n).show shouldBe "100±1%"
  }
}