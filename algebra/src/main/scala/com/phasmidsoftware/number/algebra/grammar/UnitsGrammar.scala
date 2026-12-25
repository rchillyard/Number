/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.core.inner.Lexicon
import com.phasmidsoftware.number.core.inner.Notation.{sCubed, sMiddleDot, sSquared, sSuperscriptMinus, sSuperscriptOne}
import com.phasmidsoftware.number.core.parse.Spellings

import scala.util.parsing.combinator.RegexParsers

/**
  * What the units grammar needs from whatever it builds: the known unit symbols, and how to combine
  * units. A unit is not a number, so this is an interface of its own rather than `MathAlgebra` (#793).
  *
  * The dimensions module supplies the instance for its `Unit`s (through `UnitsParser`, in the parse
  * module); `UnitRendering` builds the canonical text, for round-trip tests.
  *
  * @tparam U the type of a unit.
  */
trait UnitAlgebra[U] {
  /**
    * @return every unit symbol the grammar should recognize. The grammar tries the longest first, so that
    *         "min" is not read as "m" followed by "in".
    */
  def symbols: Seq[String]

  /**
    * @param symbol one of `symbols`.
    * @return the unit with that symbol, if there is one.
    */
  def unit(symbol: String): Option[U]

  /**
    * @return the product of `a` and `b`.
    */
  def product(a: U, b: U): U

  /**
    * @return `a` divided by `b`.
    */
  def quotient(a: U, b: U): U

  /**
    * @param u a unit.
    * @param n the power, which the grammar reads from a superscript (², ³, ⁻¹, ⁻², ⁻³) or a caret (^n).
    * @return `u` to the power `n`, or `None` if this algebra does not support that power.
    */
  def power(u: U, n: Int): Option[U]
}

/**
  * The grammar of a unit expression, generic over what it builds, as `PlainGrammar` and `LaTeXGrammar`
  * are over `MathAlgebra` (#768, #793): unit symbols, products joined by "·" or "*", one optional
  * solidus, parentheses, and powers written as superscripts or with a caret.
  *
  * NOTE this is a trait with an abstract `unitAlgebra`, not a class taking it as a `using` parameter
  * as `PlainGrammar` does, because `QuantityParser` mixes it into a parser of its own: a parser's type is
  * path-dependent, so the units parser and the number parser must belong to the same `RegexParsers`.
  *
  * Units have no spaces, so `skipWhitespace` is false.
  *
  * @tparam U the type of a unit.
  */
trait UnitsGrammar[U] extends RegexParsers with Spellings {

  /**
    * @return the algebra that this grammar builds with.
    */
  def unitAlgebra: UnitAlgebra[U]

  override val skipWhitespace: Boolean = false

  /**
    * Parses a complete unit expression with an optional division, e.g. "kg·m/s²".
    */
  def unitsParser: Parser[U] =
    (unitProductParser ~ ("/" ~> unitProductParser).?) ^^ {
      case num ~ None => num
      case num ~ Some(den) => unitAlgebra.quotient(num, den)
    }

  /**
    * Tries each known unit symbol, longest first.
    */
  private def knownUnitParser: Parser[U] = {
    val units = for {
      symbol <- unitAlgebra.symbols.sortBy(-_.length)
      u <- unitAlgebra.unit(symbol)
    } yield literal(symbol) ^^^ u
    units.reduceOption(_ | _).getOrElse(failure("no unit symbols are known"))
  }

  /**
    * Parses a superscript power (², ³, ⁻¹, ⁻², ⁻³) or a caret power (^n) into an integer.
    */
  private def superscriptParser: Parser[Int] = {
    val unicodePowers: Parser[Int] =
      (s"$sSuperscriptMinus$sCubed" ^^^ -3) | (s"$sSuperscriptMinus$sSquared" ^^^ -2) | (s"$sSuperscriptMinus$sSuperscriptOne" ^^^ -1) | (sCubed ^^^ 3) | (sSquared ^^^ 2)
    val caretPower: Parser[Int] =
      "^" ~> "-?[0-9]+".r ^^ (_.toInt)
    unicodePowers | caretPower
  }

  /**
    * Parses a known unit with an optional power. A power the algebra does not support is a parse
    * failure that says so.
    */
  private def unitPowerParser: Parser[U] =
    (knownUnitParser ~ superscriptParser.?) >> {
      case u ~ None => success(u)
      case u ~ Some(n) => unitAlgebra.power(u, n).fold(failure(s"Unsupported exponent: $n"))(success)
    }

  /**
    * Parses a unit expression, optionally in parentheses.
    */
  private def unitTermParser: Parser[U] =
    ("(" ~> unitProductParser <~ ")") | unitPowerParser

  /**
    * Parses a product of units joined by "·" or "*".
    */
  private def unitProductParser: Parser[U] =
    (unitTermParser ~ (anyOf(Lexicon.unitProduct) ~> unitTermParser).*) ^^ {
      case first ~ rest => rest.foldLeft(first)(unitAlgebra.product)
    }
}

/**
  * A `UnitAlgebra` that builds the canonical text of a unit expression: products with "·", a
  * quotient with "/", parentheses around a product in the denominator, and the powers that the grammar
  * reads as superscripts (², ³, ⁻¹, ⁻², ⁻³). Reading its output back gives the same text, which is the
  * grammar's round-trip test, as `PlainRendering` is for the infix grammar.
  *
  * @param symbols the unit symbols to recognize.
  */
case class UnitRendering(symbols: Seq[String]) extends UnitAlgebra[String] {
  def unit(symbol: String): Option[String] = Option.when(symbols.contains(symbol))(symbol)

  def product(a: String, b: String): String = s"$a$sMiddleDot$b"

  def quotient(a: String, b: String): String =
    if (b.contains(sMiddleDot)) s"$a/($b)" else s"$a/$b"

  def power(u: String, n: Int): Option[String] = n match {
    case 2 => Some(u + sSquared)
    case 3 => Some(u + sCubed)
    case -1 => Some(u + sSuperscriptMinus + sSuperscriptOne)
    case -2 => Some(u + sSuperscriptMinus + sSquared)
    case -3 => Some(u + sSuperscriptMinus + sCubed)
    case _ => None
  }
}
