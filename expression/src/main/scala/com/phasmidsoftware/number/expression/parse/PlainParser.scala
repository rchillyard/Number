/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.core.CellReference
import com.phasmidsoftware.number.algebra.grammar.{Diagnosis, PlainGrammar}
import com.phasmidsoftware.number.expression.expr.{Expression, ExpressionAlgebra}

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
  *
  * A cell reference, such as "A2" or "Sheet2!A2", looks its value up with `resolve` (#1037). The
  * companion object is the parser whose `resolve` finds nothing; a spreadsheet makes its own.
  *
  * @param resolve how to look up the value of a cell reference.
  */
class PlainParser(resolve: CellReference.Resolver) extends PlainGrammar[Expression](using new ExpressionAlgebra(resolve)) {

  /**
    * Parses all of the given string.
    *
    * @param s the input string to be parsed.
    * @return a `Success` of the `Expression`, or a `Failure` of a `PlainParserException`.
    */
  def apply(s: String): Try[Expression] = parse(s) match {
    case Success(x, _) =>
      scala.util.Success(x)
    // NOTE the message is the formula with a caret under the fault and what is wrong there (#1087); until 1.16.0
    // it named the last alternative the grammar tried and gave an offset.
    case Failure(m, x) =>
      scala.util.Failure(PlainParserException(Diagnosis(s, x.offset, m).display))
    case Error(m, _) =>
      scala.util.Failure(PlainParserException(m))
  }
}

/**
  * The plain-text parser in which no cell reference has a value.
  */
object PlainParser extends PlainParser(CellReference.unresolved)

/**
  * This exception is thrown when an error occurs while parsing plain-text input.
  *
  * @param message Descriptive message providing details about the exception.
  */
case class PlainParserException(message: String) extends RuntimeException(message)
