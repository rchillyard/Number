/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

/**
  * Why a formula did not parse, in the user's terms, and where (#1087).
  *
  * A combinator parser's failure names the last alternative it tried, which is rarely the fault: after
  * the numeral 7 in "7. * E+01" it asks for a '^'. A `Diagnosis` looks at the input where the parse
  * stopped and names what is there: a decimal point with no digit after it, a name the grammar does not
  * know, the end of the formula. Spacing does not change it: "7 * E+01" and "7*E+01" get the same one.
  *
  * @param problem what is wrong, as a phrase: "expected a digit after the decimal point".
  * @param input   the formula as typed.
  * @param offset  where the fault is, as an index into `input` (UTF-16 units, as a `String` counts).
  */
case class Diagnosis(problem: String, input: String, offset: Int) {

  /**
    * The column of the fault, counted in characters as the user sees them: a 𝛑 before it counts as one.
    */
  lazy val column: Int = input.codePointCount(0, math.min(offset, input.length))

  /**
    * The formula with a caret under the fault, and the problem after the caret:
    * {{{
    * 7. * E+01
    *   ^ expected a digit after the decimal point
    * }}}
    */
  lazy val display: String = s"$input\n${" " * column}^ $problem"
}

object Diagnosis {

  /**
    * The diagnosis of a failure that a parser reported at `offset` with `message`.
    *
    * @param input   the formula.
    * @param offset  where the parser stopped.
    * @param message the parser's own message, kept where it already says what is wrong.
    * @return a `Diagnosis`.
    */
  def apply(input: String, offset: Int, message: String): Diagnosis = {
    def at(i: Int): Option[Char] = if i >= 0 && i < input.length then Some(input.charAt(i)) else None

    def isDigit(i: Int) = at(i).exists(_.isDigit)

    def name(i: Int): String = input.drop(i).takeWhile(_.isLetter)

    // NOTE a parser may stop on the whitespace before a token; the fault is the token.
    val o = Iterator.from(offset).find(i => !at(i).exists(_.isWhitespace)).get

    // NOTE the parser's "'x' expected" names the last alternative it tried, as '^' after "7." (#1087), so the
    // parentheses are judged from the input: a ) is missing where one is still open, and a ( after a name.
    val unclosed = input.take(o).count(_ == '(') > input.take(o).count(_ == ')')
    val afterName = input.take(o).reverse.dropWhile(_.isWhitespace).headOption.exists(_.isLetter)

    at(o) match {
      case None =>
        Diagnosis(s"the formula ends too soon: expected ${if unclosed then ")" else "a number, a constant, a function or a parenthesized expression"}", input, o)
      // NOTE a decimal point after a digit is part of a numeral, which needs a digit after it; the mark * after
      // it ends the operand, or takes an exponent with a capital E, as render writes "7.*E+01" (#1072).
      case Some('.') if isDigit(o - 1) && at(o + 1).contains('*') =>
        Diagnosis("after the mark *, an exponent is written with a capital E", input, o + 2)
      case Some('.') if isDigit(o - 1) && !isDigit(o + 1) =>
        Diagnosis("expected a digit after the decimal point", input, o + 1)
      // NOTE 68[1] is not a numeral: like the round bracket, the square one follows a decimal point (#1092).
      case Some('[') if isDigit(o - 1) =>
        Diagnosis("an uncertainty in square brackets follows a decimal point, as in 9.810[5]", input, o)
      case Some(c) if c.isLetter && at(o - 1).contains('\\') =>
        Diagnosis(s"unknown command \\${name(o)}", input, o - 1)
      case Some(c) if c.isLetter =>
        val w = name(o)
        // NOTE letters then digits, such as A1, are a cell reference, which is known but not allowed here.
        if isDigit(o + w.length) then Diagnosis(s"'${input.drop(o).takeWhile(_.isLetterOrDigit)}' is not expected here", input, o)
        else Diagnosis(s"unknown ${if at(o + w.length).contains('(') then "function" else "name"} $w", input, o)
      case Some(_) if afterName && message.startsWith("'(' expected") =>
        Diagnosis("expected (", input, o)
      case Some(c) if unclosed && c != ')' && message.startsWith("')' expected") =>
        Diagnosis("expected )", input, o)
      case Some(_) if message.startsWith("expected ") =>
        Diagnosis(message, input, o)
      case Some(c) =>
        Diagnosis(s"'$c' is not expected here", input, o)
    }
  }
}
