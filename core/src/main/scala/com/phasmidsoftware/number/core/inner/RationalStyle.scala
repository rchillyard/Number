/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

/**
  * How a `Rational` that is not a whole number is written (#927). Every style is lossless: the
  * string reads back as the same `Rational`. The default is `Auto` (#1024).
  *
  * The choice of a vulgar-fraction glyph, ⅓ rather than 1/3 or 0.<3>, is separate:
  * `Notation.useVulgarFractions`.
  */
enum RationalStyle:
  /**
    * A decimal wherever the value has one -- terminating, 0.125, or repeating, 0.<3> -- and `n/d`
    * only where it does not, or where its period is longer than `Notation.longestPeriod`.
    */
  case Decimal

  /**
    * Always `n/d`: 1/8, 1/3.
    */
  case Fraction

  /**
    * A terminating decimal where the value has one, 0.125 or 3.14; otherwise `n/d` where that is at
    * most `Notation.fractionWidth` characters, 22/7 rather than 3.<142857>; otherwise as `Decimal`,
    * a repeating decimal whose period is at most `Notation.longestPeriod`, and `n/d` beyond it (#1024).
    *
    * NOTE a terminating decimal is never written as a fraction, since an exact decimal is a
    * `Rational` too: a parsed 3.14 is 157/50, and it should come back as it went in.
    */
  case Auto

object RationalStyle:
  /**
    * The style a setting names, case ignored: "decimal", "fraction" or "auto".
    *
    * @param w the name.
    * @return the style.
    * @note Throws an IllegalArgumentException for any other name.
    */
  def parse(w: String): RationalStyle =
    values.find(_.toString.equalsIgnoreCase(w)).getOrElse(throw new IllegalArgumentException(s"RationalStyle: not a style: $w (decimal, fraction or auto)"))
