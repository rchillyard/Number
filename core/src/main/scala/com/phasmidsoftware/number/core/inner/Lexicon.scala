/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Notation.{sE, sEItalic, sMiddleDot, sPi, sPower, sSquareRoot}

/**
  * The spellings a parser accepts, where `Notation` holds the one the library writes.
  *
  * Each set begins with `Notation`'s spelling, when there is one, and goes on to the
  * alternatives a reader might type: the Greek letter "π" for the bold "𝛑" the library writes,
  * "×" for "*". A parser accepts a whole set, through `Spellings.anyOf`, so that the parsers in
  * every module agree on what they read; before this, each wrote its own list, and the lists
  * differed (#772, step 1 of #768).
  *
  * NOTE what only the LaTeX parser accepts -- `\mathrm{\pi}`, `\e`, `\phi` -- stays with it.
  */
object Lexicon {

  /**
    * Pi as a symbol: the bold "𝛑" (U+1D6D1) the library writes, and the Greek letter "π" (U+03C0).
    */
  val piSymbols: Seq[String] = Seq(sPi, "π")

  /**
    * Pi as a word.
    */
  val piWords: Seq[String] = Seq("pi", "PI")

  /**
    * Every spelling of pi.
    */
  val pi: Seq[String] = piSymbols ++ piWords

  /**
    * The base of natural logarithms: the letter "e" every module writes, and the italic "𝜀" that a
    * representation wrote until 1.15.0 (#906). NOTE in core's number parser "e" followed by digits is an
    * exponent: "2e5" is 200000, and "2e" is 2e.
    */
  val e: Seq[String] = Seq(sE, sEItalic)

  /**
    * Subtraction: the hyphen-minus, the minus sign (U+2212) and the en dash (U+2013).
    */
  val minus: Seq[String] = Seq("-", "−", "–")

  /**
    * Multiplication: the asterisk, the multiplication sign, and the middle dot an expression
    * writes between factors, as in "2·(𝛑 + 1)" (#828).
    */
  val times: Seq[String] = Seq("*", "×", sMiddleDot)

  /**
    * Division: the solidus and the division sign.
    */
  val divide: Seq[String] = Seq("/", "÷")

  /**
    * Raising to a power: the "∧" the library writes, and the caret.
    */
  val power: Seq[String] = Seq(sPower, "^")

  /**
    * The square root, as an operator: the radical sign, and the word.
    */
  val squareRoot: Seq[String] = Seq(sSquareRoot, "sqrt")

  /**
    * The product of two units: the middle dot the library writes, and the asterisk.
    */
  val unitProduct: Seq[String] = Seq(sMiddleDot, "*")
}
