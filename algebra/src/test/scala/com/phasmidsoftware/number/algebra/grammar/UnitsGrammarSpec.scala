/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * The units grammar on its own, with the rendering algebra: what it reads, and that reading the
  * canonical text back gives the same text (#793).
  */
class UnitsGrammarSpec extends AnyFlatSpec with Matchers {

  private object Rendering extends UnitsGrammar[String] {
    val unitAlgebra: UnitAlgebra[String] = UnitRendering(Seq("m", "min", "kg", "s", "N", "J"))

    def read(input: String): Option[String] = parseAll(unitsParser, input) match {
      case Success(u, _) => Some(u)
      case _ => None
    }
  }

  behavior of "UnitsGrammar"

  it should "read the canonical text back as itself" in {
    for (text <- Seq("m", "kg·m", "m/s", "kg·m/s²", "m³/(kg·s²)", "s⁻¹", "N·m", "J/(kg·m)"))
      Rendering.read(text) shouldBe Some(text)
  }

  it should "read a caret power and an asterisk as their canonical forms" in {
    Rendering.read("m^2") shouldBe Some("m²")
    Rendering.read("s^-1") shouldBe Some("s⁻¹")
    Rendering.read("kg*m") shouldBe Some("kg·m")
  }

  it should "try the longest symbol first" in {
    Rendering.read("min") shouldBe Some("min")
  }

  it should "fail for a power the algebra does not support, and for an unknown symbol" in {
    Rendering.read("m^4") shouldBe None
    Rendering.read("xyz") shouldBe None
    Rendering.read("m//s") shouldBe None
  }
}
