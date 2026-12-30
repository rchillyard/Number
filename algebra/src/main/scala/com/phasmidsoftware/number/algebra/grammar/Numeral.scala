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

  // NOTE a stated uncertainty in the last places, as in "1836.15267343(11)", is part of the numeral,
  // as it is for core's parser and `Real("...")`. It needs a fraction and no space before it, so
  // "2(3)" and "1.5 (3)" are still products (#906).
  // NOTE a Box in bracket form, as in "9.810[5]", is read the same way, with the same rule: only after a
  // fraction, so "68[1]" is a parse error, as "68(1)" is not a numeral (#1092). Core reads both forms.
  private def fraction: Parser[String] =
    ("." ~> digits ~ (("(" ~> digits <~ ")") ^^ ("(" + _ + ")") | ("[" ~> digits <~ "]") ^^ ("[" + _ + "]")).?) ^^ {
      case ds ~ u => "." + ds + u.getOrElse("")
    }

  // NOTE the mark that `render(width)` writes, as in "9.81*", "0.33333*", "68.*" and "7.*E+01" (#1072).
  // It always follows a decimal point, and is a mark only where it ends the operand: what follows it,
  // after any whitespace, is the end, a closing parenthesis, a comma, +, / or =, or it is followed at
  // once by an exponent with a capital E, as render writes it. Anywhere else the asterisk is a product,
  // so "1.5*2", "1.5 * x", "1.5*-2" and "9.81* - 1" mean what they meant before.
  private def endOfOperand: Parser[Unit] = Parser { in =>
    val rest = in.source.subSequence(in.offset, in.source.length).toString.dropWhile(_.isWhitespace)
    if rest.isEmpty || ")+/,=".contains(rest.head) then Success((), in)
    else Failure("an asterisk followed by an operand is a product", in)
  }

  private def capitalExponent: Parser[String] =
    ("E" ~> ("+" | "-").? ~ digits) ^^ {
      case sign ~ ds => "E" + sign.getOrElse("") + ds
    }

  private def marked: Parser[String] =
    (("." ~> digits.? <~ "*") ~ (capitalExponent ^^ (Some(_)) | (endOfOperand ^^^ None))) ^^ {
      case ds ~ e => "." + ds.getOrElse("") + "*" + e.getOrElse("")
    }

  // NOTE an exact repeating decimal, as `render(width)` and the Decimal style write it: "3.<142857>",
  // "0.41<6>", "0.<3>" (#1079). Core's RationalParser reads it.
  private def repeating: Parser[String] =
    ("." ~> digits.? ~ ("<" ~> digits <~ ">")) ^^ {
      case ds ~ period => "." + ds.getOrElse("") + "<" + period + ">"
    }

  def numeral: Parser[String] =
    (digits ~ (repeating | marked | (fraction.? ~ exponent.?) ^^ {
      case f ~ e => f.getOrElse("") + e.getOrElse("")
    })) ^^ {
      case whole ~ rest => whole + rest
    }

  /**
    * A stated tolerance after a numeral, as `render` writes a relative fuzz: "±0.61%", or an absolute
    * one, "±0.005" (#1072). Only `PlainGrammar` reads it.
    *
    * @return the tolerance as written, without its sign or percent sign, and whether it is a percentage.
    */
  def tolerance: Parser[(String, Boolean)] =
    ("±" ~> digits ~ ("." ~> digits).? ~ exponent.? ~ "%".?) ^^ {
      case whole ~ f ~ e ~ percent => (whole + f.fold("")("." + _) + e.getOrElse(""), percent.isDefined)
    }
}
