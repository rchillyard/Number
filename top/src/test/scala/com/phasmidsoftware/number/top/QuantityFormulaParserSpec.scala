/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.core.CellReference
import com.phasmidsoftware.number.algebra.eager.{Eager, Real, WholeNumber}
import com.phasmidsoftware.number.dimensions.core.*
import com.phasmidsoftware.number.parse.UnitsParser
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Success

/**
  * Formulas whose numerals carry units, evaluated to a `Quantity` (#1074).
  */
class QuantityFormulaParserSpec extends AnyFlatSpec with Matchers {

  private val p = QuantityFormulaParser

  /**
    * The value, materialized and rendered, and the unit's symbol.
    */
  private def evaluated(w: String): scala.util.Try[(String, String)] =
    p(w).map(q => (q.value.materialize.render, q.unit.symbol))

  private def failure(w: String): Option[String] =
    p(w).failed.toOption.map(_.getMessage)

  private def unit(s: String): Unit[?] = UnitsParser.parse(s).toOption.get

  behavior of "QuantityFormulaParser"

  it should "evaluate the Foucault pendulum's length from g and its period, as in #1074" in {
    // DERIVED: L = g (T / 2π)² = 9.81 × 16.5² / (4π²) = 67.65 m; the uncertainty propagates from both readings.
    val q = p("9.810(5) m/s² * (16.50(5) s / (2*pi))^2")
    q.map(_.unit.dimensionWitness) shouldBe Success(unit("m").dimensionWitness)
    evaluated("9.810(5) m/s² * (16.50(5) s / (2*pi))^2") shouldBe Success(("67.65(41)", "m"))
  }

  it should "give a dimensionless quantity for a formula with no units" in {
    evaluated("1 + 2") shouldBe Success(("3", ""))
    evaluated("sin(pi/6)") shouldBe Success(("½", ""))
  }

  it should "read a unit after a numeral, with or without a space, and only at a word boundary" in {
    evaluated("9.81 m") shouldBe Success(("9.81", "m"))
    evaluated("9.81m") shouldBe Success(("9.81", "m"))
    evaluated("3 A") shouldBe Success(("3", "A"))
    evaluated("2 min") shouldBe Success(("2", "min"))
    // NOTE A1 is a cell, not amperes followed by 1; and ms is not a unit, nor m followed by s.
    p("3 A1").isFailure shouldBe true
    p("3 ms").isFailure shouldBe true
  }

  it should "add quantities of one dimension in the left operand's unit where both convert to a decimal, Robin's rule on #1074" in {
    // DERIVED: m and cm convert by 100 and 0.01, so the left operand's unit: 2 m + 0.3 m = 2.3 m; 30 cm + 200 cm = 230 cm.
    evaluated("2 m + 30 cm") shouldBe Success(("2.3", "m"))
    evaluated("30 cm + 2 m") shouldBe Success(("230", "cm"))
    evaluated("2 m - 30 cm") shouldBe Success(("1.7", "m"))
  }

  it should "add quantities in the unit reached by a factor with an exact decimal, judged by the factor, Robin's rule on #1074" in {
    // DERIVED: in to mm is 25.4, mm to in is 5/127, so 1 in + 1 mm = 25.4 mm + 1 mm = 26.4 mm.
    evaluated("1 in + 1 mm") shouldBe Success(("26.4", "mm"))
    evaluated("1 mm + 1 in") shouldBe Success(("26.4", "mm"))
    // DERIVED: ft to m is 0.3048, so 2 ft + 1 m = 0.6096 m + 1 m = 1.6096 m.
    evaluated("2 ft + 1 m") shouldBe Success(("1.6096", "m"))
    // DERIVED: mi to km is 1.609344, so 1 mi + 1 km = 2.609344 km.
    evaluated("1 mi + 1 km") shouldBe Success(("2.609344", "km"))
    // DERIVED: min to h is 1/60, h to min is 60, so the sum is in minutes though 30 min is 0.5 h: 120 + 30 = 150 min.
    evaluated("2 h + 30 min") shouldBe Success(("150", "min"))
  }

  it should "multiply, divide and raise units, writing a unit whose factor is one in base units" in {
    // DERIVED: (2 m)² = 4 m²; √(4 m²) = 2 m; 10 m / 2 s = 5 m/s; 2 kg × 3 m/s² = 6 kg·m/s²; (m/s²)·s² = m.
    evaluated("2 m^2") shouldBe Success(("2", "m²"))
    evaluated("(2 m)^2") shouldBe Success(("4", "m²"))
    evaluated("sqrt(4 m^2)") shouldBe Success(("2", "m"))
    evaluated("10 m / 2 s") shouldBe Success(("5", "m/s"))
    evaluated("2 kg * 3 m/s²") shouldBe Success(("6", "kg·m/s²"))
    evaluated("2 m/s² * 3 s^2") shouldBe Success(("6", "m"))
    evaluated("-2 m") shouldBe Success(("-2", "m"))
    evaluated("2 m * 3") shouldBe Success(("6", "m"))
  }

  it should "divide by a parenthesized expression after units, since units contain no space" in {
    // DERIVED: 16.5 / (2π) = 2.6260...; the "/" after the space is a division, not part of the units.
    p("16.50 s / (2*pi)").map(_.unit.symbol) shouldBe Success("s")
    p("16.50 s/(2*pi)").map(_.unit.symbol) shouldBe Success("s")
  }

  it should "say where a formula fails to parse, and why (#1087)" in {
    // NOTE A1 is a cell reference, which cannot follow a numeral as units can.
    failure("3 A1") shouldBe Some("3 A1\n  ^ 'A1' is not expected here")
    failure("2 m +") shouldBe Some("2 m +\n     ^ the formula ends too soon: expected a number, a constant, a function or a parenthesized expression")
  }

  it should "refuse units that do not combine" in {
    failure("2 m + 3 s").exists(_.contains("cannot add")) shouldBe true
    failure("sin(2 m)").exists(_.contains("dimensionless")) shouldBe true
    failure("2^(3 m)").exists(_.contains("dimensionless")) shouldBe true
    failure("(3 m)^pi").exists(_.contains("exact rational")) shouldBe true
  }

  it should "take the units of a cell reference from what it resolves to" in {
    // DERIVED: A1 = 2 m, so 3·A1 = 6 m and A1 + 50 cm = 2.5 m; B2 is unresolved, and dimensionless.
    val a1 = CellReference("A1")
    val twoMetres: Quantity[?] = Quantity(WholeNumber(2), unit("m"))
    val parser = new QuantityFormulaParser(r => Option.when(r == a1)(twoMetres))
    parser("A1 * 3").map(q => (q.value.materialize.render, q.unit.symbol)) shouldBe Success(("6", "m"))
    parser("A1 + 50 cm").map(q => (q.value.materialize.render, q.unit.symbol)) shouldBe Success(("2.5", "m"))
    parser("B2").map(_.unit) shouldBe Success(Dimensionless)
  }

  it should "read the sequence formulas of #1101 as dimensionless quantities (#1111)" in {
    // OEIS:A000040 the tenth prime is 29, and the first ten sum to 129; OEIS:A000045 F(10) = 55.
    evaluated("term(primes, 10)") shouldBe Success(("29", ""))
    evaluated("sum(primes, 10)") shouldBe Success(("129", ""))
    evaluated("term(fibonacci, 10)") shouldBe Success(("55", ""))
    // DERIVED: 29 × 2 m = 58 m.
    evaluated("term(primes, 10) * 2 m") shouldBe Success(("58", "m"))
    // OEIS:A002485/A002486 the fourth convergent of pi is 355/113.
    p("convergent(pi, 4)").map(q => (q.value.materialize, q.unit)) shouldBe Success((com.phasmidsoftware.number.algebra.eager.RationalNumber(355, 113), Dimensionless))
    p("primes").map(_.unit) shouldBe Success(Dimensionless)
    p("convergents(pi)").map(_.unit) shouldBe Success(Dimensionless)
  }

  it should "refuse a sequence formula with units, or one the expression algebra refuses (#1111)" in {
    failure("convergents(2 m)") shouldBe Some("the argument of convergents must be dimensionless, not in m")
    failure("term(primes, 3 s)") shouldBe Some("the index of term must be dimensionless, not in s")
    failure("term(primes, 1/2)").exists(_.contains("is not a whole number")) shouldBe true
    failure("term(primes, 0)").exists(_.contains("is not a whole number")) shouldBe true
  }

  it should "read a series and its limit as dimensionless quantities, as #1113 asks" in {
    // DERIVED: sin(𝛑/6) = ½, so twice it in metres is 1 m, to within the tolerance.
    p("taylor(sin, 0, pi/6)").map(_.unit) shouldBe Success(Dimensionless)
    p("limit(taylor(sin, 0, pi/6), 10^-10) * 2 m").map(q => (math.abs(Eager.materialize(q.value).asInstanceOf[Real].value.toDouble - 1) < 1E-9, q.unit.symbol)) shouldBe Success((true, "m"))
    // DERIVED: 2 + 3 + 5 = 10.
    evaluated("limit(series(take(primes, 3)), 1)") shouldBe Success(("10", ""))
  }

  it should "refuse a series whose arguments have units (#1113)" in {
    failure("taylor(sin, 0, 2 m)") shouldBe Some("the point a Taylor series of sin is at must be dimensionless, not in m")
    failure("limit(taylor(sin, 0, 1), 3 s)") shouldBe Some("the tolerance of limit must be dimensionless, not in s")
  }
}
