/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Rendering under the strict-GUM setting, `number.render.strict-gum` (#856).
  *
  * Off, the default, a fuzz too fine to state is marked with an asterisk. On, every fuzz is stated
  * in brackets, as the GUM writes it (JCGM 100:2008, 7.2.2), and nothing is marked. These specs
  * render both ways through `renderWith`, since the setting itself is read once per JVM.
  *
  * DERIVED throughout: a stated fuzz is read in units of the last place written, so "0.10[5]" is
  * ±5 × 0.01 = ±0.05, which is what "0.1*" means (`Fuzziness.halfLastPlace`).
  */
class StrictGumRenderSpec extends AnyFlatSpec with Matchers {

  private def fuzzy(w: String): FuzzyNumber = FuzzyNumber.parse(w).get match {
    // NOTE since #330 every Number is a FuzzyNumber: what the type test meant is that it has a fuzz.
    case f if f.fuzz.isDefined => f
    case x => fail(s"expected a fuzzy number from $w, got $x")
  }

  behavior of "the strict-gum setting"

  it should "be off by default, in core's reference.conf" in {
    Notation.strictGum shouldBe false
  }

  behavior of "Notation.markHalfLastPlace"

  it should "mark with an asterisk when not strict" in {
    Notation.markHalfLastPlace("2.5", strict = false) shouldBe "2.5*"
    Notation.markHalfLastPlace("8.8541878128E-12", strict = false) shouldBe "8.8541878128*E-12"
  }

  it should "state half a unit in the last place when strict, before any exponent" in {
    Notation.markHalfLastPlace("2.5", strict = true) shouldBe "2.50[5]"
    Notation.markHalfLastPlace("2", strict = true) shouldBe "2.0[5]" // ±0.5, as "2*" means
    Notation.markHalfLastPlace("100.", strict = true) shouldBe "100.0[5]"
    Notation.markHalfLastPlace("1.23E-06", strict = true) shouldBe "1.230[5]E-06"
  }

  behavior of "FuzzyNumber.renderWith"

  it should "state what an asterisk on input meant, when strict" in {
    fuzzy("0.1*").renderWith(true) shouldBe "0.10[5]"
    fuzzy("9.81*").renderWith(true) shouldBe "9.810[5]"
    fuzzy("100.*").renderWith(true) shouldBe "100.0[5]"
    fuzzy("1.0E-04*").renderWith(true) shouldBe "1.00[5]E-04"
    fuzzy("8.8541878128E-12*").renderWith(true) shouldBe "8.85418781280[5]E-12"
  }

  it should "render as the default does when not strict" in {
    fuzzy("0.1*").renderWith(false) shouldBe "0.1*"
    fuzzy("1.0E-04*").renderWith(false) shouldBe "1.0*E-04"
    fuzzy("0.1*").render shouldBe fuzzy("0.1*").renderWith(false)
  }

  it should "leave a stated 0[5] as it is when strict, where the default makes it an asterisk (#335)" in {
    fuzzy("2.50[5]").renderWith(false) shouldBe "2.5*"
    fuzzy("2.50[5]").renderWith(true) shouldBe "2.50[5]"
  }

  it should "state double-precision noise when strict, rather than mark it" in {
    // These are the values the specs for #591 record as "was": 1 + π's fuzz is 6.8E-16 and
    // 2.5 + 2.5's is 7.9E-16, each a Box, so each is stated in its own last places.
    val onePlusPi = (Constants.one `add` Constants.pi).asInstanceOf[RealField].x.asInstanceOf[FuzzyNumber]
    onePlusPi.renderWith(false) shouldBe "4.141592653589793≈" // #900: was "4.14159265358979*"
    // NOTE (#895) was [68], from pi's fuzz of 5E-16; pi's rounding is half an ULP, 2.22E-16.
    // DERIVED: Sqrt[(2^-52)^2 + (2^-53 4.141592653589793)^2] = 5.106E-16, pi's Box in quadrature with
    // the addition's own rounding (#702).
    onePlusPi.renderWith(true) shouldBe "4.14159265358979300[52]"
    val f25 = FuzzyNumber(Value.fromDouble(Some(2.5)), PureNumber, Some(Fuzziness.doublePrecision.normalize(2.5, relative = false).get))
    val sum = RealField(f25).add(RealField(f25)).asInstanceOf[RealField].x.asInstanceOf[FuzzyNumber]
    sum.renderWith(false) shouldBe "5.≈" // #900: was "5.00000000000000*"
    sum.renderWith(true) shouldBe "5.0000000000000000[8]"
  }

  it should "leave a fuzz coarse enough to state as it is, either way" in {
    fuzzy("9.81[1]").renderWith(true) shouldBe "9.81[1]"
    fuzzy("8.8541878128(13)E-12").renderWith(true) shouldBe "8.8541878128(13)E-12"
  }

  it should "never write an asterisk when strict" in {
    for (w <- Seq("0.1*", "0.10*", "9.81*", "100.*", "2.50[5]", "1.0E-04*", "1.234*", "16.5*", "8.8541878128E-12*"))
      fuzzy(w).renderWith(true) should not include "*"
  }

  it should "parse back what it renders when strict" in {
    for (w <- Seq("0.1*", "9.81*", "100.*", "1.0E-04*", "8.8541878128E-12*")) {
      val strict = fuzzy(w).renderWith(true)
      val reparsed = fuzzy(strict)
      reparsed.renderWith(true) shouldBe strict
      reparsed.fuzz shouldBe fuzzy(w).fuzz
    }
  }

  behavior of "Value.valueToString"

  it should "state, when strict, the half unit an asterisk marks on a Double meant to be exact" in {
    val v = Value.fromDouble(Some(2.5))
    Value.valueToString(v, skipOne = false, exact = true, strict = false) shouldBe "2.5*"
    Value.valueToString(v, skipOne = false, exact = true, strict = true) shouldBe "2.50[5]"
    Value.valueToString(v, skipOne = false) shouldBe "2.5*"
  }
}
