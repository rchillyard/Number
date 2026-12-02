/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.parse

import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.numerical.Complex
import scala.annotation.nowarn
import scala.util.Try

/**
  * A parser of Rational objects.
  */
@deprecated("use com.phasmidsoftware.number.expression.parse.ComplexParser instead", "1.6.5")
class ComplexParser extends BaseNumberParser {

  def doParse(w: String): Try[Complex] = parseAll(complexNumber, w) match {
    case Success(c, _) => scala.util.Success(c)
    case Failure(m, x) => scala.util.Failure(CoreException(s"ComplexParser.parse: unable to parse '$w' because $m:$x"))
    case Error(m, x) => scala.util.Failure(CoreException(s"ComplexParser.parse: unable to parse '$w' because $m:$x"))
  }

  private def complexNumber: Parser[Complex] = (opt(number) ~ opt(sign) ~ opt("i" ~> number)) :| "complexNumber" ^^ {
    case maybeR ~ maybeSign ~ maybeI => Complex.create(maybeR, maybeSign, maybeI)
  }

  val sign: Parser[String] = "+" | "-"
}

object ComplexParser {


  // core can't use the replacement, which is in the expression module, so it keeps the deprecated parser.
  @nowarn("cat=deprecation")
  def parse(w: String): Try[Complex] = new ComplexParser().doParse(w)
}