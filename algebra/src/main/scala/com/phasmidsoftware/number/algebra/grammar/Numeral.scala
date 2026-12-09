/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import scala.util.parsing.combinator.RegexParsers

/**
  * The lexical rule for an unsigned numeral: digits, an optional fraction, and an optional
  * exponent, with no whitespace between them.
  *
  * It is shared by `PlainGrammar` and `LaTeXGrammar` (#779), each of which adapts it to its own
  * `Parser` type.
  *
  * NOTE combinators rather than one regex, which Codacy's ReDoS detector flags (PRs #775, #778).
  */
private[grammar] object Numeral extends RegexParsers {

  override val skipWhitespace: Boolean = false

  private def digits: Parser[String] = "[0-9]+".r

  private def exponent: Parser[String] =
    (("e" | "E") ~> ("+" | "-").? ~ digits) ^^ {
      case sign ~ ds => "e" + sign.getOrElse("") + ds
    }

  def numeral: Parser[String] =
    (digits ~ ("." ~> digits).? ~ exponent.?) ^^ {
      case whole ~ fraction ~ e => whole + fraction.fold("")("." + _) + e.getOrElse("")
    }
}
