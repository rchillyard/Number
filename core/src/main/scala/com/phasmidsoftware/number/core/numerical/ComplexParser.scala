/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.inner.Notation
import com.phasmidsoftware.number.core.numerical.Complex
import scala.util.Try

/**
  * A parser of Rational objects.
  *
  * NOTE: this was deprecated in 1.6.5 in favour of the copy in the `expression` module, but every
  * caller is in `core` or `algebra`, both of which sit below `expression`, so the advice could not
  * be followed by anyone it applied to (issue #396). The duplicate has been deleted and this is now
  * the one implementation.
  */
class ComplexParser extends BaseNumberParser {

  def doParse(w: String): Try[Complex] = parseAll(complexNumber, w) match {
    case Success(c, _) => scala.util.Success(c)
    case Failure(m, x) => scala.util.Failure(CoreException(s"ComplexParser.parse: unable to parse '$w' because $m:$x"))
    case Error(m, x) => scala.util.Failure(CoreException(s"ComplexParser.parse: unable to parse '$w' because $m:$x"))
  }

  private def complexNumber: Parser[Complex] = (opt(number) ~ opt(sign) ~ opt(Notation.sI ~> number)) :| "complexNumber" ^^ {
    case maybeR ~ maybeSign ~ maybeI => Complex.create(maybeR, maybeSign, maybeI)
  }

  val sign: Parser[String] = "+" | "-"
}

object ComplexParser {

  def parse(w: String): Try[Complex] = new ComplexParser().doParse(w)
}