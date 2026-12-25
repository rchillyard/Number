/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.grammar.PlainGrammar
import com.phasmidsoftware.number.expression.expr.Expression

import scala.util.Try

/**
  * Parses a plain-text infix expression, such as "2 * (pi + 1)^2", into an `Expression`.
  *
  * The grammar is `PlainGrammar`, in algebra, and `ExpressionAlgebra` supplies the constructors,
  * the same ones `LaTeXParser` uses, so "pi / 2" here and `\frac{\pi}{2}` there build the same
  * `Expression` (#777).
  *
  * NOTE this replaced an older `expression.parse.ExpressionParser`, which built a sequence of tokens
  * that nothing read. Until 1.15.0 it sat in the parse module, beside `LaTeXParser`, because a parser
  * that built an `Expression` in the old `expression.parse` would have joined that package's cycle
  * with `mill` to `expr`'s cycle with `algebraic`. #768 moved the mill down to `algebra.grammar.mill`,
  * which removed that cycle, so the three front ends now live here, in a new `expression.parse` that
  * depends on `expr` and nothing in `expr` depends on (#800).
  */
object PlainParser extends PlainGrammar[Expression] {

  /**
    * Parses all of the given string.
    *
    * @param s the input string to be parsed.
    * @return a `Success` of the `Expression`, or a `Failure` of a `PlainParserException`.
    */
  def apply(s: String): Try[Expression] = parse(s) match {
    case Success(x, _) =>
      scala.util.Success(x)
    case Failure(m, x) =>
      scala.util.Failure(PlainParserException(s"""$m did not match "${x.source}" at offset ${x.offset}"""))
    case Error(m, _) =>
      scala.util.Failure(PlainParserException(m))
  }
}

/**
  * This exception is thrown when an error occurs while parsing plain-text input.
  *
  * @param message Descriptive message providing details about the exception.
  */
case class PlainParserException(message: String) extends RuntimeException(message)
