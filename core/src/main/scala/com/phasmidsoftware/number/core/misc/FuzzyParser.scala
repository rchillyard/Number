/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.misc

import scala.util.parsing.combinator._

/**
  * @author scalaprof
  */
@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
class FuzzyParser extends JavaTokenParsers {
  self =>
  def fuzzy: Parser[Fuzzy] = wholeNumber ~ opt(fraction) ~ opt(fuzz) ~ opt(exponent) ^^ { case i ~ x ~ f ~ e => Fuzzy(i, x, f, e) }

  /**
    * Parser for a Gaussian in concise notation, such as "6.67430(15)E-11".
    * The digits in parentheses are the standard deviation in units of the last decimal place,
    * so "1.5(2)" is Gaussian(1.5, 0.2) and "6.67430(15)E-11" is Gaussian(6.67430E-11, 0.00015E-11).
    */
  def fuzzyGaussian: Parser[Fuzzy] = wholeNumber ~ opt(fraction) ~ fuzz ~ opt(exponent) ^^ {
    case i ~ x ~ f ~ e =>
      val places = x.fold(0)(_.length - 1)
      val power = e.fold(0)(_.toInt)
      val mu = BigDecimal(i + x.getOrElse("")) * BigDecimal(1, -power)
      val sigma = BigDecimal(BigInt(f), places - power)
      Gaussian(mu.toDouble, sigma.toDouble)
  }

  def fraction: Parser[String] = """\.\d*""".r

  def exponent: Parser[String] = ("E" | "e") ~> """[+-]?\d+""".r

  def fuzz: Parser[String] = "(" ~> """\d+""".r <~ ")"

  def fuzzBox: Parser[String] = "[" ~> """\d+""".r <~ "]"

  // The following are for testing purposes
  def fuzzyRep: Parser[(String, Option[String], Option[String], Option[String])] = wholeNumber ~ opt(fraction) ~ opt(fuzz) ~ opt(exponent) ^^ { case i ~ x ~ f ~ e => (i, x, f, e) }

  def nominal: Parser[(String, Option[String], Option[String])] = wholeNumber ~ opt(fraction) ~ opt(exponent) ^^ { case i ~ x ~ e => (i, x, e) }
}
