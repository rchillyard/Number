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
  * @param algebra the constructors for the result.
  * @tparam E the type of the result.
  */
class PlainGrammar[E](algebra: MathAlgebra[E]) extends RegexParsers with Spellings {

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
  def number: Parser[E] =
    """\d+(\.\d+)?([eE][+-]?\d+)?""".r >> { w =>
      Try(Eager(w)).fold(_ => failure(s"not a number core can read: $w"), x => success(algebra.number(x)))
    }

  private def difference(a: E, b: E): E = algebra.sum(a, algebra.negate(b))

  private def quotient(a: E, b: E): E = algebra.product(a, algebra.reciprocal(b))
}
