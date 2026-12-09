/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import scala.util.matching.Regex

/**
  * The characters this library uses to write a number down.
  *
  * These say nothing about fuzziness, repetition or any other property of a value: they say only
  * how such a property is spelled when a number is rendered, and what to look for when one is
  * parsed. They are therefore a concern of the representation layer, and they are used from it --
  * `Value.render` appends `Asterisk`, and `Rational` writes a repeating sequence between
  * `RepeatOpen` and `RepeatClose`.
  *
  * NOTE: these used to live in `object WithFuzziness` in `core.numerical`, which put `Value` and
  * `Rational` in the position of importing from the numeric tower in order to spell a string
  * (issue #636). The move is one of the upward edges described in #631.
  */
object Notation {

  /**
    * Written after a value whose last digit is uncertain by half a unit: "1.100*".
    */
  val Asterisk: String = "*"

  /**
    * Written after a value that continues beyond the digits shown: "1.100...".
    */
  val Ellipsis: String = "..."

  /**
    * Brackets around a Gaussian uncertainty in the last places: "6.67430(15)".
    */
  val GaussianOpen: String = "("
  val GaussianClose: String = ")"

  /**
    * Brackets around a Box uncertainty in the last places: "1.00[5]".
    */
  val BoxOpen: String = "["
  val BoxClose: String = "]"

  /**
    * The bracketed-uncertainty forms, as patterns to parse.
    */
  val GaussianPattern: Regex = """\((\d{1,2})\)""".r
  val BoxPattern: Regex = """\[(\d{1,2})]""".r

  /**
    * Brackets around the repeating part of a decimal: "0.08&lt;3&gt;" for one twelfth.
    */
  val RepeatOpen: String = "<"
  val RepeatClose: String = ">"

  /**
    * The Unicode spellings of the values a zero denominator gives: "∞" for `1/0`, "-∞" for `-1/0`
    * and "NaN" for `0/0`. Their LaTeX spellings live with the LaTeX renderer, in `LatexRenderer`.
    */
  val sInfinity: String = "∞"
  val sMinusInfinity: String = "-∞"
  val sNaN: String = "NaN"
}
