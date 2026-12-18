/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

/**
  * Test helpers for Rational. `hasCorrectRatio` was a public method of the Rational companion that only
  * the specs used (#276).
  */
object RationalTesting {

  /**
    * Checks if the given Rational number has the correct ratio defined by the provided numerator (top)
    * and denominator (bottom).
    *
    * @param r      the Rational number to verify
    * @param top    the expected numerator of the ratio
    * @param bottom the expected denominator of the ratio
    * @return true if the Rational number has the correct ratio, false otherwise
    * @note Throws RationalException if the ratio is incorrect
    */
  def hasCorrectRatio(r: Rational, top: BigInt, bottom: BigInt): Boolean = {
    val _a = r * bottom
    val result = bottom == 0 || _a.isInfinite || (_a.isWhole && _a.toBigInt == top)
    if (!result)
      throw RationalException(s"incorrect ratio: r=${r.n}/${r.d}, top=$top, bottom=$bottom, _a=${_a}, gcd=${top.gcd(bottom)}")
    result
  }
}
