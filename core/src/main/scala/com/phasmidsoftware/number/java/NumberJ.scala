/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.java

import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.misc.FP.getOrThrow
import com.phasmidsoftware.number.core.numerical.FuzzyNumber
import java.math.BigInteger

object NumberJ {

  /**
    * Method to convert a Java BigDecimal to a Number.
    *
    * @param x a java.math.BigDecimal.
    * @return a Number.
    */
  def bigDecimalToNumber(x: java.math.BigDecimal): FuzzyNumber = FuzzyNumber(x)

  /**
    * Method to convert a Number to a Java BigDecimal
    *
    * @param x a Number.
    * @return a java.math.BigDecimal.
    */
  def numberToBigDecimal(x: FuzzyNumber): java.math.BigDecimal = getOrThrow(x.toBigDecimal.map(_.bigDecimal), CoreException("Cannot convert $x to a BigDecimal"))

  /**
    * Method to convert a Java BigInteger to a Number.
    *
    * @param x a java.math.BigInteger.
    * @return a Number.
    */
  def bigIntegerToNumber(x: BigInteger): FuzzyNumber = FuzzyNumber(x)

  /**
    * Method to convert a Number to a Java BigInteger
    *
    * @param x a Number.
    * @return a java.math.BigInteger.
    */
  def numberToBigInteger(x: FuzzyNumber): BigInteger = getOrThrow(x.toBigInt.map(_.bigInteger), CoreException("Cannot convert $x to a BigInteger"))

  /**
    * Method to convert a Java Long to a Number.
    *
    * @param l a java.lang.Long.
    * @return a Number.
    */
  def longToNumber(l: java.lang.Long): FuzzyNumber = FuzzyNumber(BigInt(l))

  /**
    * Method to convert a Number to a Java Long.
    *
    * @param x a Number.
    * @return a java.lan.Long.
    */
  def numberToLong(x: FuzzyNumber): java.lang.Long = x.toLong match {
    case Some(l) => l
    case None => throw CoreException("Cannot convert $x to a Long")
  }

  /**
    * Method to convert a Java Double to a Number.
    *
    * @param x a java.lang.Double.
    * @return a Number.
    */
  def doubleToNumber(x: java.lang.Double): FuzzyNumber = FuzzyNumber(x)

  /**
    * Method to convert a Number to a Java Double.
    *
    * @param x a Number.
    * @return a java.lang.Double.
    */
  def numberToDouble(x: FuzzyNumber): java.lang.Double = x.toNominalDouble match {
    case Some(d) => d
    case None => throw CoreException("Cannot convert $x to a Double")
  }


  /**
    * Method to convert a String to a Number.
    * The String may be in number form (e.g. "22/7") or a decimal number.
    *
    * @param s a String.
    * @return a Number.
    */
  def stringToNumber(s: String): FuzzyNumber = FuzzyNumber(s)

}
