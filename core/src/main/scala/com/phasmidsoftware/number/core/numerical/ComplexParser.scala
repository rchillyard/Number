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
    * It is read only where nothing stands between a real part and the i: in 2i the i would
    * be a separator with no imaginary part after it, so 2i is still an error.
    */
  private def complexNumber: Parser[Complex] = {
    // NOTE number never fails: where there is no number it gives NaN, so i alone was read with a NaN
    // real part and a NaN coefficient. A part that is absent must be None, so a NaN is not a number here.
    val definedNumber: Parser[FuzzyNumber] = number ^? ({ case x if x.isValid => x }, _ => "expected a number")
    (opt(definedNumber) ~ opt(sign) ~ opt(Notation.sI ~> opt(definedNumber))) :| "complexNumber" ^? (
      {
        case maybeR ~ maybeSign ~ maybeI if !(maybeR.isDefined && maybeSign.isEmpty && maybeI.contains(None)) =>
          Complex.create(maybeR, maybeSign, maybeI.map(_ getOrElse FuzzyNumber.one))
      },
      _ => "complexNumber: an i after a real part needs a sign (1+i) or a coefficient (1i1)"
    )
  }

  val sign: Parser[String] = "+" | "-"
}

object ComplexParser {

  def parse(w: String): Try[Complex] = new ComplexParser().doParse(w)
}