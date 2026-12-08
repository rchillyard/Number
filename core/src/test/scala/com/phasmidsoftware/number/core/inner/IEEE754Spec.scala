/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import java.math.MathContext
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Tests for `IEEE754` (#744).
  *
  * NOTE every assertion here checks the claim against something OTHER than the declaration that
  * makes it, because a test that restates `math.pow(2, -53)` checks nothing. `MachineEpsilon` is
  * checked against the JDK's own `Math.ulp(1.0)`, and the two digit counts are checked by actually
  * performing the round trip they describe -- including the case that FAILS one digit short, which
  * is the only part that distinguishes 17 from any larger number.
  */
class IEEE754Spec extends AnyFlatSpec with should.Matchers {

  behavior of "IEEE754"

  it should "give the unit roundoff as the literal the standard model is stated in" in {
    // DERIVED Wolfram: 2^-53 = 1.1102230246251565404236316680908203125E-16 exactly, which is
    // representable, so the nearest Double prints as 1.1102230246251565E-16.
    IEEE754.UnitRoundoff.toDouble shouldBe 1.1102230246251565E-16
  }

  it should "give the machine epsilon as the JDK's own ulp of one" in {
    // NOTE `Math.ulp(1.0)` is the independent check: it comes from the JDK rather than from this
    // object's own arithmetic, and it is the definition -- the gap between 1.0 and its successor.
    IEEE754.MachineEpsilon.toDouble shouldBe Math.ulp(1.0)
    // DERIVED Wolfram: 2^-52 = 2.220446049250313080847263336181640625E-16 exactly.
    IEEE754.MachineEpsilon.toDouble shouldBe 2.220446049250313E-16
  }

  // NOTE this is the relationship the two are routinely conflated over: epsilon is the SPACING at
  // 1.0 and u is the ROUNDING BOUND, which is half of it because rounding goes to nearest.
  it should "make the machine epsilon exactly twice the unit roundoff" in {
    IEEE754.MachineEpsilon.toDouble shouldBe (IEEE754.UnitRoundoff * 2).toDouble
  }

  // NOTE 0.1 + 0.2 is the standard witness: the sum is the Double nearest
  // 0.3000000000000000444089209850062616169452667236328125, which needs all seventeen digits to
  // be told apart from 0.3. Rounded to sixteen it IS 0.3, and parses back to a different Double.
  it should "round-trip every Double through its significant decimal digits, where one fewer does not" in {
    val x = 0.1 + 0.2
    val seventeen = BigDecimal(x).round(new MathContext(IEEE754.SignificantDecimalDigits))
    val sixteen = BigDecimal(x).round(new MathContext(IEEE754.SignificantDecimalDigits - 1))
    seventeen.toDouble shouldBe x
    sixteen.toDouble should not be x
    sixteen.toDouble shouldBe 0.3
  }

  it should "round-trip a spread of Doubles through its significant decimal digits" in {
    val xs = Seq(0.1, 1.0 / 3, math.Pi, math.E, 1.0E-300, 1.0E300, 2.5, -7.125, Double.MinPositiveValue)
    for (x <- xs)
      withClue(s"x=$x: ") {
        BigDecimal(x).round(new MathContext(IEEE754.SignificantDecimalDigits)).toDouble shouldBe x
      }
  }

  // NOTE the other direction, and the reason both counts are named: a decimal of this many digits
  // survives a trip through a Double, which is NOT the same statement as the one above.
  it should "preserve a decimal of its guaranteed digits through a Double" in {
    val d = BigDecimal("1.23456789012345") // fifteen significant digits
    d.precision shouldBe IEEE754.GuaranteedDecimalDigits
    BigDecimal(d.toDouble).round(new MathContext(IEEE754.GuaranteedDecimalDigits)) shouldBe d
  }
}
