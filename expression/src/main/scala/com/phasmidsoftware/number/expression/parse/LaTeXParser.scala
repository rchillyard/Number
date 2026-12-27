/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.core.CellReference
import com.phasmidsoftware.number.algebra.grammar.LaTeXGrammar
import com.phasmidsoftware.number.expression.expr.{Expression, ExpressionAlgebra}

/**
  * Object responsible for parsing LaTeX-style mathematical expressions
  * into an internal representation (`MathExpr`).
  *
  * The grammar is `LaTeXGrammar`, in algebra, which knows nothing of `Expression`;
  * `ExpressionAlgebra` supplies the constructors (#774).
  *
  * A cell reference, written \mathrm{A2}, looks its value up with `resolve` (#1037). The companion
  * object is the parser whose `resolve` finds nothing.
  *
  * @param resolve how to look up the value of a cell reference.
  */
class LaTeXParser(resolve: CellReference.Resolver) extends LaTeXGrammar[Expression](using new ExpressionAlgebra(resolve)) {

  type MathExpr = Expression
}

/**
  * The LaTeX parser in which no cell reference has a value.
  */
object LaTeXParser extends LaTeXParser(CellReference.unresolved)

/**
  * This exception is thrown when an error occurs while parsing LaTeX input.
  *
  * @param message Descriptive message providing details about the exception.
  */
case class LaTeXParserException(message: String) extends RuntimeException(message)