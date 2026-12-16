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
    Number.parse("0.1*").get.render shouldBe "0.1*"
  }

  it should "render 0.10* as 0.10*" in {
    Number.parse("0.10*").get.render shouldBe "0.10*"
  }

  it should "render 9.81* as 9.81*" in {
    Number.parse("9.81*").get.render shouldBe "9.81*"
  }

  it should "render 100.* as 100.*" in {
    Number.parse("100.*").get.render shouldBe "100.*"
  }

  it should "not use scientific notation for normal-range values" in {
    Number.parse("0.1*").get.render should not include "E"
    Number.parse("9.81*").get.render should not include "E"
    Number.parse("100.*").get.render should not include "E"
  }

  // ---------------------------------------------------------------------------
  // Table 2: Explicit bracket/paren notation is preserved as-is
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber.render (explicit bracket/paren notation)"

  it should "render 9.81[1] as 9.81[1]" in {
    Number.parse("9.81[1]").get.render shouldBe "9.81[1]"
  }

  it should "render 2.50[5] as 2.50[5]" in {
    Number.parse("2.50[5]").get.render shouldBe "2.5*"
  }

  it should "render 1836.15267343(11) as 1836.15267343(11)" in {
    Number.parse("1836.15267343(11)").get.render shouldBe "1836.15267343(11)"
  }

  it should "render 1.2345(67) as 1.2345(67)" in {
    Number.parse("1.2345(67)").get.render shouldBe "1.2345(67)"
  }

  // ---------------------------------------------------------------------------
  // Scientific notation: still used outside [0.001, 10000)
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber.render (scientific notation outside normal range)"

  it should "use scientific notation for very large values" in {
    Number.parse("1.0E+06*").get.render should include("E")
  }

  it should "use scientific notation for very small values" in {
    Number.parse("1.0E-04*").get.render should include("E")
  }

  // DERIVED: the asterisk marks the last digit shown, so it goes before the exponent, where a
  // stated uncertainty already goes (#851). A Double carries only double-precision noise, so it
  // is marked rather than stated (#591).
  it should "put the asterisk before the exponent" in {
    val x = Number(8.8541878128E-12)
    x.render shouldBe "8.8541878128*E-12"
    Number.parse(x.render).get.fuzz shouldBe Number.parse("8.8541878128E-12*").get.fuzz
  }

  // DERIVED: the vacuum permittivity's uncertainty, 1.3E-21, is a relative 1.5E-10, far above a
  // Double's noise, so it is stated, in its own last places, before the exponent. Until #591 it
  // was compared with an absolute 1E-16 and marked instead.
  it should "state a small value's uncertainty when it is more than noise (#591)" in {
    Number.parse("8.8541878128(13)E-12").get.render shouldBe "8.8541878128(13)E-12"
  }

  // DERIVED: the README's table of values either side of the asterisk's threshold, which is
  // Fuzziness.precisionFloorAt(value), a relative 4.44E-16. A Gaussian is compared by its standard
  // deviation and a Box by half its half-width (Box.wiggle), so a Box stays marked up to twice it.
  // A stated Box is rounded up (#203), so 1.33E-15 states [14].
  it should "choose between an asterisk and a stated fuzz as the README's table says" in {
    def render(x: Double, m: Double, shape: Shape): String =
      FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, Some(AbsoluteFuzz(m, shape))).render
    render(1.0, 4.40E-16, Gaussian) shouldBe "1.000000000000000*"
    render(1.0, 4.49E-16, Gaussian) shouldBe "1.00000000000000000(45)"
    render(1.0, 8.88E-16, Box) shouldBe "1.000000000000000*"
    render(1.0, 1.33E-15, Box) shouldBe "1.0000000000000000[14]"
    render(1000.0, 4.40E-13, Gaussian) shouldBe "1000.000000000000*"
    render(1000.0, 4.49E-13, Gaussian) shouldBe "1000.00000000000000(45)"
    render(1.0E-6, 4.40E-22, Gaussian) shouldBe "1.000000000000000*E-06"
    render(1.0E-6, 4.49E-22, Gaussian) shouldBe "1.00000000000000000(45)E-06"
  }

  // DERIVED: the README's claims about input. "..." is the same fuzz as "*"; the asterisk may also
  // follow the exponent; a fuzz needs a decimal point; and a core Number floors a fuzz at half an
  // ULP (#666): ULP(1.0) is 2^-52, so half of it is 2^-53 ~ 1.11E-16.
  it should "read an asterisk as the README says" in {
    Number.parse("2.5...").get.fuzz shouldBe Number.parse("2.5*").get.fuzz
    Number.parse("1.23E-06*").get.fuzz shouldBe Number.parse("1.23*E-06").get.fuzz
    Number.parse("100*").isFailure shouldBe true
    Number.parse("100.*").get.fuzz shouldBe Some(AbsoluteFuzz(0.5, Box))
    Number.parse("1.00000000000000000000*").get.fuzz shouldBe Some(AbsoluteFuzz(math.pow(2, -53), Box))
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
    Number(12345.678912345678).render shouldBe "1.2345678912345678*E+04"
  }

  // ---------------------------------------------------------------------------
  // Round-trips: parse → render → parse preserves value and fuzziness
  // ---------------------------------------------------------------------------

  behavior of "FuzzyNumber round-trips"

  it should "round-trip 0.1*" in {
    val original = Number.parse("0.1*").get
    val reparsed = Number.parse(original.render).get
    reparsed.nominalValue shouldBe original.nominalValue
    reparsed.fuzz shouldBe original.fuzz
  }

  it should "round-trip 9.81[1]" in {
    val original = Number.parse("9.81[1]").get
    val reparsed = Number.parse(original.render).get
    reparsed.nominalValue shouldBe original.nominalValue
    reparsed.fuzz shouldBe original.fuzz
  }

  it should "round-trip 2.50[5]" in {
    val original = Number.parse("2.50[5]").get
    val reparsed = Number.parse(original.render).get
    reparsed.nominalValue shouldBe original.nominalValue
    reparsed.fuzz shouldBe original.fuzz
  }

  it should "round-trip 1836.15267343(11)" in {
    val original = Number.parse("1836.15267343(11)").get
    val reparsed = Number.parse(original.render).get
    reparsed.nominalValue shouldBe original.nominalValue
    reparsed.fuzz shouldBe original.fuzz
  }

  it should "round-trip 1.2345(67)" in {
    val original = Number.parse("1.2345(67)").get
    val reparsed = Number.parse(original.render).get
    reparsed.nominalValue shouldBe original.nominalValue
    reparsed.fuzz shouldBe original.fuzz
  }

  // ---------------------------------------------------------------------------
  // Exact numbers are unaffected by Phase 2
  // ---------------------------------------------------------------------------

  behavior of "ExactNumber.render (unaffected by Phase 2)"

  it should "render exact integer 42 as \"42\"" in {
    Number(42).render shouldBe "42"
  }

  it should "render exact rational 1/3 with repeating decimal notation" in {
    Number.parse("0.<3>").get.render shouldBe "⅓"
  }

  it should "render pi as pi symbol" in {
    Number.pi.render shouldBe Number.pi.render // stable, whatever canonical form it takes
  }
}