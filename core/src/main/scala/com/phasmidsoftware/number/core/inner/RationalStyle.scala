/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

/**
  * How a `Rational` that is not a whole number is written (#927). Both styles are lossless: the
  * string reads back as the same `Rational`.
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

object RationalStyle:
  /**
    * The style a setting names, case ignored: "decimal" or "fraction".
    *
    * @param w the name.
    * @return the style.
    * @note Throws an IllegalArgumentException for any other name.
    */
  def parse(w: String): RationalStyle =
    values.find(_.toString.equalsIgnoreCase(w)).getOrElse(throw new IllegalArgumentException(s"RationalStyle: not a style: $w (decimal or fraction)"))
