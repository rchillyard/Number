/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.grammar.LaTeXGrammar
import com.phasmidsoftware.number.expression.expr.Expression

/**
  * Object responsible for parsing LaTeX-style mathematical expressions
  * into an internal representation (`MathExpr`).
  *
  * The grammar is `LaTeXGrammar`, in algebra, which knows nothing of `Expression`;
  * `ExpressionAlgebra` supplies the constructors (#774), found in `Expression`'s implicit scope (#780).
  */
object LaTeXParser extends LaTeXGrammar[Expression] {

  type MathExpr = Expression
}

/**
  * This exception is thrown when an error occurs while parsing LaTeX input.
  *
  * @param message Descriptive message providing details about the exception.
  */
case class LaTeXParserException(message: String) extends RuntimeException(message)