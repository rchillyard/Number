/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Notation.{sE, sEItalic, sMiddleDot, sPi, sPower, sSquareRoot}
import com.phasmidsoftware.number.core.parse.Spellings
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import scala.util.parsing.combinator.RegexParsers

class LexiconSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Lexicon (#772)"

  it should "begin each set with the spelling the library writes" in {
    Lexicon.piSymbols.head shouldBe sPi
    Lexicon.pi.head shouldBe sPi
    Lexicon.e.head shouldBe sE
    Lexicon.power.head shouldBe sPower
    Lexicon.squareRoot.head shouldBe sSquareRoot
    Lexicon.unitProduct.head shouldBe sMiddleDot
  }

  it should "hold each spelling of pi once, the Greek letter apart from the bold one" in {
    Lexicon.pi shouldBe Seq(sPi, "π", "pi", "PI")
    Lexicon.pi.distinct shouldBe Lexicon.pi
    "π" should not be sPi
  }

  it should "hold the alternative operators" in {
    Lexicon.e shouldBe Seq(sE, sEItalic) // #906: e is written, the italic epsilon still read
    Lexicon.minus shouldBe Seq("-", "−", "–")
    Lexicon.times shouldBe Seq("*", "×", sMiddleDot) // the middle dot since #828
    Lexicon.divide shouldBe Seq("/", "÷")
    Lexicon.power shouldBe Seq(sPower, "^")
    Lexicon.squareRoot shouldBe Seq(sSquareRoot, "sqrt")
    Lexicon.unitProduct shouldBe Seq(sMiddleDot, "*")
  }

  behavior of "Spellings.anyOf (#772)"

  private object P extends RegexParsers with Spellings

  it should "accept every spelling in a set, and yield the one it matched" in {
    for (w <- Lexicon.pi) P.parseAll(P.anyOf(Lexicon.pi), w).get shouldBe w
    for (w <- Lexicon.minus) P.parseAll(P.anyOf(Lexicon.minus), w).get shouldBe w
  }

  it should "reject what is not in the set" in {
    P.parseAll(P.anyOf(Lexicon.pi), "p").successful shouldBe false
    P.parseAll(P.anyOf(Lexicon.times), "x").successful shouldBe false
  }

  it should "try the longest spelling first, so that none is shadowed by a shorter one" in {
    // NOTE "s" alone would match the start of "sqrt" and leave "qrt" unparsed, if tried first.
    P.parseAll(P.anyOf(Seq("s", "sqrt")), "sqrt").get shouldBe "sqrt"
  }

  it should "refuse an empty set" in {
    an[IllegalArgumentException] should be thrownBy P.anyOf(Nil)
  }
}
