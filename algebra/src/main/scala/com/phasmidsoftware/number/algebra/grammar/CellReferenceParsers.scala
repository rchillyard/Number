/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.core.CellReference

import scala.util.parsing.combinator.RegexParsers

/**
  * The parser for a cell reference, such as "A2" or "Sheet2!A2", that `PlainGrammar` and
  * `LaTeXGrammar` share (#1037).
  */
trait CellReferenceParsers extends RegexParsers {

  /**
    * A cell reference: the longest run of the characters a reference may be written with,
    * after any whitespace, provided that run is a reference.
    *
    * NOTE a run that is not a reference, such as "pi", fails without consuming anything, so the
    * grammar goes on to try its other alternatives.
    */
  def cellReference: Parser[CellReference] = Parser { in =>
    val start = in.drop(handleWhiteSpace(in.source, in.offset) - in.offset)
    val n = CellReference.span(start.source, start.offset)
    CellReference.parse(start.source.subSequence(start.offset, start.offset + n).toString) match {
      case Some(r) => Success(r, start.drop(n))
      case None => Failure("expected a cell reference", start)
    }
  }
}
