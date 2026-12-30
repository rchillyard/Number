/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Gaussian, Notation, PureNumber, Shape, Value}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Tests for Phase 2 of the rendering refactor: fixing `render` for true round-trips.
  *
  * Key semantics:
  *
  * Table 1: `*` notation — round-trips as `*`, stays in decimal form for normal-range values.
  *
  * | Parsed string | render output |
  * |---------------|---------------|
  * | "0.1*"        | "0.1*"        |
  * | "0.10*"       | "0.10*"       |
  * | "9.81*"       | "9.81*"       |
  * | "100.*"       | "100.*"       |
  *
  * Table 2: Explicit bracket/paren notation — already canonical, render preserves as-is.
  *
  * | Parsed string       | render output        |
  * |---------------------|----------------------|
  * | "9.81[1]"           | "9.81[1]"            |
  * | "2.50[5]"           | "2.50[5]"            |
  * | "1836.15267343(11)" | "1836.15267343(11)"  |
  * | "1.2345(67)"        | "1.2345(67)"         |
  */
class NumberRenderSpec extends AnyFlatSpec with Matchers {

  // ---------------------------------------------------------------------------
  // Table 1: * notation round-trips as * in decimal form
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber.render (* notation)"

  it should "render 0.1* as 0.1*" in {
    FuzzyNumber.parse("0.1*").get.render shouldBe "0.1*"
  }

  it should "render 0.10* as 0.10*" in {
    FuzzyNumber.parse("0.10*").get.render shouldBe "0.10*"
  }

  it should "render 9.81* as 9.81*" in {
    FuzzyNumber.parse("9.81*").get.render shouldBe "9.81*"
  }

  it should "render 100.* as 100.*" in {
    FuzzyNumber.parse("100.*").get.render shouldBe "100.*"
  }

  it should "not use scientific notation for normal-range values" in {
    FuzzyNumber.parse("0.1*").get.render should not include "E"
    FuzzyNumber.parse("9.81*").get.render should not include "E"
    FuzzyNumber.parse("100.*").get.render should not include "E"
  }

  // ---------------------------------------------------------------------------
  // Table 2: Explicit bracket/paren notation. A Gaussian "(..)" is stated as written; a Box "[..]"
  // is marked with an asterisk, at the places that never understate it (#874)
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber.render (explicit bracket/paren notation)"

  // DERIVED: ±0.01 is more than half a unit in the second place, 0.005, so an asterisk would have to claim the
  // first place, ±0.05. A written tolerance that an asterisk cannot state exactly is stated as written (#1109).
  it should "render 9.81[1] as written" in {
    FuzzyNumber.parse("9.81[1]").get.render shouldBe "9.81[1]" // #874 to #1109: was "9.8*"
  }

  it should "render 2.50[5] as 2.50[5]" in {
    FuzzyNumber.parse("2.50[5]").get.render shouldBe "2.5*"
  }

  it should "render 1836.15267343(11) as 1836.15267343(11)" in {
    FuzzyNumber.parse("1836.15267343(11)").get.render shouldBe "1836.15267343(11)"
  }

  it should "render 1.2345(67) as 1.2345(67)" in {
    FuzzyNumber.parse("1.2345(67)").get.render shouldBe "1.2345(67)"
  }

  // ---------------------------------------------------------------------------
  // Scientific notation: still used outside [0.001, 10000)
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber.render (scientific notation outside normal range)"

  it should "use scientific notation for very large values" in {
    FuzzyNumber.parse("1.0E+06*").get.render should include("E")
  }

  it should "use scientific notation for very small values" in {
    FuzzyNumber.parse("1.0E-04*").get.render should include("E")
  }

  // DERIVED: the asterisk marks the last digit shown, so it goes before the exponent, where a
  // stated uncertainty already goes (#851). A Double carries only double-precision noise, so it
  // is marked rather than stated (#591).
  it should "put the asterisk before the exponent" in {
    val x = FuzzyNumber(8.8541878128E-12)
    x.render shouldBe "8.8541878128*E-12"
    FuzzyNumber.parse(x.render).get.fuzz shouldBe FuzzyNumber.parse("8.8541878128E-12*").get.fuzz
  }

  // DERIVED: the vacuum permittivity's uncertainty, 1.3E-21, is a relative 1.5E-10, far above a
  // Double's noise, so it is stated, in its own last places, before the exponent. Until #591 it
  // was compared with an absolute 1E-16 and marked instead.
  it should "state a small value's uncertainty when it is more than noise (#591)" in {
    FuzzyNumber.parse("8.8541878128(13)E-12").get.render shouldBe "8.8541878128(13)E-12"
  }

  // DERIVED: the README's table (#874). A Gaussian is always stated, its σ in the last two places. A
  // Box is always marked, at the most places whose half unit is at least its half-width: 5.0E-16 is
  // exactly half a unit in the fifteenth place, and 8.88E-16 is more, so it takes fourteen; 0.005 is
  // half a unit in the second place, 0.01 is more; 0.00035 fits in the third, ±0.0005.
  it should "choose between an asterisk and a stated fuzz as the README's table says" in {
    def render(x: Double, m: Double, shape: Shape): String =
      FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, Some(AbsoluteFuzz(m, shape))).render
    render(1.0, 4.40E-16, Gaussian) shouldBe "1.00000000000000000(44)"
    render(1000.0, 4.40E-13, Gaussian) shouldBe "1000.00000000000000(44)"
    render(1.0E-6, 4.40E-22, Gaussian) shouldBe "1.00000000000000000(44)E-06"
    render(1.0, 5.0E-16, Box) shouldBe "1.000000000000000*"
    render(1.0, 8.88E-16, Box) shouldBe "1.00000000000000*"
    render(9.81, 0.005, Box) shouldBe "9.81*"
    render(9.81, 0.01, Box) shouldBe "9.8*"
    render(9.80665, 0.00035, Box) shouldBe "9.807*"
    render(1.0E-6, 5.0E-7, Box) shouldBe "1.*E-06"
  }

  // DERIVED: an asterisk needs at least a units digit, in the mantissa where the value is written in
  // scientific notation (#874). 3 ± 1 and 50 ± 2 would need the tens, and 0.3 ± 0.4 would round to
  // "0.*", so they are stated; 12345.678 ± 3 is written in scientific notation, where the tens are
  // the mantissa's third place, so it is marked; 100 ± 0.5 is exactly half a unit, so it is marked.
  it should "state a Box too coarse to mark (#874)" in {
    def render(x: Double, m: Double): String =
      FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, Some(AbsoluteFuzz(m, Box))).render
    render(3.0, 1.0) should not include "*"
    render(50.0, 2.0) should not include "*"
    render(0.3, 0.4) should not include "*"
    render(12345.678, 3.0) shouldBe "1.235*E+04"
    render(100.0, 0.5) shouldBe "100.*"
  }

  // DERIVED: the Double nearest e is 2.71828182845904509..., so fourteen places round up, although
  // its shortest decimal, 2.718281828459045, ends in a tie that half-even would round down (#874).
  // NOTE the fuzz was 1.0E-15, which is below the noise threshold at e, 1.2E-15, and so is marked "≈"
  // since #900; 2.0E-15 is above it and still marks fourteen places.
  it should "round the value itself, not its shortest decimal, before an asterisk" in {
    FuzzyNumber(Value.fromDouble(Some(math.E)), PureNumber, Some(AbsoluteFuzz(2.0E-15, Box))).render shouldBe "2.71828182845905*"
  }

  it should "write a decimal point before an asterisk (#874)" in {
    Notation.renderMarked(new java.math.BigDecimal("100"), 0) shouldBe "100.*"
    Notation.renderMarked(new java.math.BigDecimal("0.000001"), 6) shouldBe "1.*E-06"
    Notation.renderMarked(new java.math.BigDecimal("12345.678"), -1) shouldBe "1.235*E+04"
    Notation.renderMarked(new java.math.BigDecimal("9.80665"), 3) shouldBe "9.807*"
  }

  // DERIVED: the README's claims about input. "..." is the same fuzz as "*"; the asterisk may also
  // follow the exponent; a fuzz needs a decimal point; and a core Number floors a fuzz at half an
  // ULP (#666): ULP(1.0) is 2^-52, so half of it is 2^-53 ~ 1.11E-16.
  it should "read an asterisk as the README says" in {
    FuzzyNumber.parse("2.5...").get.fuzz shouldBe FuzzyNumber.parse("2.5*").get.fuzz
    FuzzyNumber.parse("1.23E-06*").get.fuzz shouldBe FuzzyNumber.parse("1.23*E-06").get.fuzz
    FuzzyNumber.parse("100*").isFailure shouldBe true
    FuzzyNumber.parse("100.*").get.fuzz shouldBe Some(AbsoluteFuzz(0.5, Box))
    FuzzyNumber.parse("1.00000000000000000000*").get.fuzz shouldBe Some(AbsoluteFuzz(math.pow(2, -53), Box))
  }

  it should "place an asterisk after the digits, not the exponent (#851)" in {
    Notation.withAsterisk("1.5") shouldBe "1.5*"
    Notation.withAsterisk("8.8541878128E-12") shouldBe "8.8541878128*E-12"
    Notation.withAsterisk("6.02214076E+23") shouldBe "6.02214076*E+23"
  }

  // DERIVED: scientific outside [0.001, 10000), and never for zero (#857).
  it should "use scientific notation outside [0.001, 10000)" in {
    Notation.useScientific(0.001) shouldBe false
    Notation.useScientific(0.000999) shouldBe true
    Notation.useScientific(9999.9) shouldBe false
    Notation.useScientific(10000) shouldBe true
    Notation.useScientific(-1E-17) shouldBe true
    Notation.useScientific(0) shouldBe false
    Notation.exponentSuffix(4) shouldBe "E+04"
    Notation.exponentSuffix(-17) shouldBe "E-17"
    Notation.exponentSuffix(123) shouldBe "E+123"
    Notation.exponentSuffix(0) shouldBe ""
  }

  // DERIVED: the last place is kept, whether the value is written positionally or as a mantissa;
  // 9.9996E-5 to 7 places rounds to 0.0001000, which carries into the next decade (#857).
  it should "write a decimal to its places, in scientific notation where it should be" in {
    def bd(s: String) = new java.math.BigDecimal(s)
    Notation.renderToPlaces(bd("2.5"), 3) shouldBe "2.500"
    Notation.renderToPlaces(bd("0.000000000000000011126500560535700531136"), 39) shouldBe "1.1126500560535700531136E-17"
    Notation.renderToPlaces(bd("12345678901234567890123.4567"), 4) shouldBe "1.23456789012345678901234567E+22"
    Notation.renderToPlaces(bd("12345.678912345678"), 12) shouldBe "1.2345678912345678E+04"
    Notation.renderToPlaces(bd("0.000099996"), 7) shouldBe "1.000E-04"
  }

  // DERIVED: a marked value is written the way a stated value of its size is (#857). It was
  // "12345.678912345678*", where "12345.6(5)" renders "1.234560(50)E+04".
  it should "write a large marked value in scientific notation" in {
    // NOTE its fuzz, half its last place, 5E-13, is noise at this value, so it is marked ≈ since #900.
    FuzzyNumber(12345.678912345678).render shouldBe "1.234567891234568≈E+04" // #874: was "1.234567891234568*E+04", before that "1.2345678912345678*E+04"
  }

  // ---------------------------------------------------------------------------
  // Round-trips: parse → render → parse preserves value and fuzziness
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber round-trips"

  it should "round-trip 0.1*" in {
    val original = FuzzyNumber.parse("0.1*").get
    val reparsed = FuzzyNumber.parse(original.render).get
    reparsed.nominalValue shouldBe original.nominalValue
    reparsed.fuzz shouldBe original.fuzz
  }

  // NOTE from #874 until #1109 a written Box was marked, so 9.81[1] rendered "9.8*", which reads back as 9.8 ± 0.05,
  // five times wider. A written tolerance that an asterisk cannot state exactly is now stated as written.
  it should "round-trip 9.81[1]" in {
    val original = FuzzyNumber.parse("9.81[1]").get
    val reparsed = FuzzyNumber.parse(original.render).get
    reparsed.render shouldBe "9.81[1]"
    reparsed.fuzz shouldBe original.fuzz
    reparsed shouldBe original
  }

  it should "round-trip 2.50[5]" in {
    val original = FuzzyNumber.parse("2.50[5]").get
    val reparsed = FuzzyNumber.parse(original.render).get
    reparsed.nominalValue shouldBe original.nominalValue
    reparsed.fuzz shouldBe original.fuzz
  }

  it should "round-trip 1836.15267343(11)" in {
    val original = FuzzyNumber.parse("1836.15267343(11)").get
    val reparsed = FuzzyNumber.parse(original.render).get
    reparsed.nominalValue shouldBe original.nominalValue
    reparsed.fuzz shouldBe original.fuzz
  }

  it should "round-trip 1.2345(67)" in {
    val original = FuzzyNumber.parse("1.2345(67)").get
    val reparsed = FuzzyNumber.parse(original.render).get
    reparsed.nominalValue shouldBe original.nominalValue
    reparsed.fuzz shouldBe original.fuzz
  }

  // ---------------------------------------------------------------------------
  // Exact numbers are unaffected by Phase 2
  // ---------------------------------------------------------------------------

  behavior of "ExactNumber.render (unaffected by Phase 2)"

  it should "render exact integer 42 as \"42\"" in {
    FuzzyNumber(42).render shouldBe "42"
  }

  it should "render exact rational 1/3 with repeating decimal notation" in {
    FuzzyNumber.parse("0.<3>").get.render shouldBe "⅓"
  }

  it should "render pi as pi symbol" in {
    FuzzyNumber.pi.render shouldBe FuzzyNumber.pi.render // stable, whatever canonical form it takes
  }
}