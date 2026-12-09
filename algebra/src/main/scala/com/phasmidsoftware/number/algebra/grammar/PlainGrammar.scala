/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.eager.Eager
import com.phasmidsoftware.number.core.inner.Lexicon
import com.phasmidsoftware.number.core.parse.Spellings

import scala.util.Try
import scala.util.parsing.combinator.RegexParsers

/**
  * The grammar of plain-text infix expressions, such as "2 * (pi + 1)^2", generic over what a
  * parse builds (#777).
  *
  * It is the infix grammar's second surface syntax, beside `LaTeXGrammar`, and it calls the
  * same `MathAlgebra`, so an input written either way builds the same result.
  * Every operator and constant is spelled as `Lexicon` spells it.
  *
  * The precedence, loosest first:
  *
  * - sum and difference, left to right;
  * - product and quotient, left to right;
  * - a leading minus, so that -2^2 is -(2^2);
  * - power, right to left, so that 2^3^2 is 2^(3^2), and whose exponent may itself be negated, as in 2^-1.
  *
  * The algebra is a `using` parameter, as for `LaTeXGrammar` (#780).
  *
  * @param algebra the constructors for the result.
  * @tparam E the type of the result.
  */
class PlainGrammar[E](using algebra: MathAlgebra[E]) extends RegexParsers with Spellings {

  /**
    * Parses a plain-text expression, all of which must be consumed.
    *
    * @param input the expression.
    * @return a `ParseResult[E]`.
    */
  def parse(input: String): ParseResult[E] =
    parseAll(expr, input)

  def expr: Parser[E] = {
    val operator: Parser[(E, E) => E] =
      ("+" ^^^ algebra.sum) | (anyOf(Lexicon.minus) ^^^ difference)
    (term ~ rep(operator ~ term)) ^^ {
      case first ~ rest => rest.foldLeft(first) { case (left, op ~ right) => op(left, right) }
    }
  }

  def term: Parser[E] = {
    val operator: Parser[(E, E) => E] =
      (anyOf(Lexicon.times) ^^^ algebra.product) | (anyOf(Lexicon.divide) ^^^ quotient)
    (unary ~ rep(operator ~ unary)) ^^ {
      case first ~ rest => rest.foldLeft(first) { case (left, op ~ right) => op(left, right) }
    }
  }

  def unary: Parser[E] =
    (anyOf(Lexicon.minus) ~> unary ^^ algebra.negate) | power

  def power: Parser[E] =
    (atom ~ (anyOf(Lexicon.power) ~> unary).?) ^^ {
      case base ~ Some(exponent) => algebra.power(base, exponent)
      case base ~ None => base
    }

  def atom: Parser[E] =
    number |
      (anyOf(Lexicon.pi) ^^^ algebra.pi) |
      (anyOf(Lexicon.e) ^^^ algebra.e) |
      ("(" ~> expr <~ ")") |
      failure("expected a number, a constant or a parenthesized expression")

  // NOTE unsigned: a sign is a leading minus, so that -2^2 is read as -(2^2).
  // A numeral that core cannot read, such as "1e3" (core wants "1.0e3"), fails to parse here,
  // rather than throwing out of `parse` as `Eager.apply` would.
  // The numeral is read by `Numeral`, which does not skip whitespace, so "1 . 5" is not a numeral;
  // only the whitespace before it is skipped here.
  def number: Parser[E] = Parser { in =>
    val start = in.drop(handleWhiteSpace(in.source, in.offset) - in.offset)
    Numeral.numeral(start) match {
      case Numeral.Success(w, next) =>
        Try(Eager(w)).fold(_ => Failure(s"not a number core can read: $w", start), x => Success(algebra.number(x), next))
      case _ =>
        Failure("expected a numeral", start)
    }
  }

  private def difference(a: E, b: E): E = algebra.sum(a, algebra.negate(b))

  private def quotient(a: E, b: E): E = algebra.product(a, algebra.reciprocal(b))
}

/**
  * The lexical rule for an unsigned numeral: digits, an optional fraction, and an optional
  * exponent, with no whitespace between them.
  *
  * NOTE combinators rather than one regex, which Codacy's ReDoS detector flags (PR #778).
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
