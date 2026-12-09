/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.parse

import scala.util.parsing.combinator.RegexParsers

/**
  * Turns a set of spellings, such as one of `Lexicon`'s, into a parser that accepts any of them.
  *
  * Mix it into any `RegexParsers`. The set itself is declared elsewhere -- in `core.inner.Lexicon`,
  * which this package cannot see, since `core.inner` depends on it (#772).
  */
trait Spellings {
  self: RegexParsers =>

  /**
    * A parser for any one of the given spellings, yielding the spelling it matched.
    *
    * The longest are tried first, so that no spelling is shadowed by a shorter one it begins with.
    *
    * @param spellings the spellings to accept; there must be at least one.
    * @return a `Parser[String]`.
    */
  def anyOf(spellings: Seq[String]): Parser[String] = {
    require(spellings.nonEmpty, "Spellings.anyOf: no spellings")
    spellings.sortBy(-_.length).map(literal).reduce(_ | _)
  }
}
