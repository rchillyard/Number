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

  /**
    * NOTE a bare i has the coefficient one, as `render` writes it: i, -i, 1+i, 1-i (#1032).
    * A number directly before a bare i is its coefficient, as in mathematics and Mathematica:
    * 2i is 0 + 2i, not 2 + i. Where a number follows the i, the i is the separator of this
    * notation, so 1i1 is still 1 + i.
    */
  private def complexNumber: Parser[Complex] = {
    // NOTE number never fails: where there is no number it gives NaN, so i alone was read with a NaN
    // real part and a NaN coefficient. A part that is absent must be None, so a NaN is not a number here.
    val definedNumber: Parser[FuzzyNumber] = number ^? ({ case x if x.isValid => x }, _ => "expected a number")
    (opt(definedNumber) ~ opt(sign) ~ opt(Notation.sI ~> opt(definedNumber))) :| "complexNumber" ^? (
      {
        case Some(coefficient) ~ None ~ Some(None) =>
          Complex.create(None, None, Some(coefficient))
        case maybeR ~ maybeSign ~ maybeI =>
          Complex.create(maybeR, maybeSign, maybeI.map(_ getOrElse FuzzyNumber.one))
      },
      _ => "complexNumber: not a complex number"
    )
  }

  val sign: Parser[String] = "+" | "-"
}

object ComplexParser {

  def parse(w: String): Try[Complex] = new ComplexParser().doParse(w)
}