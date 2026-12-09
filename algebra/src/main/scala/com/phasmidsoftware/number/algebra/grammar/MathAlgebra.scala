/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.eager.Eager

/**
  * The constructors that the infix grammar calls to build its result (#774).
  *
  * A grammar written against this trait, such as `LaTeXGrammar`, decides what the input says;
  * an instance decides what to build from it. The syntax stays in the grammar: a difference
  * is a sum with a negation, a quotient a product with a reciprocal, and `\tan` a sine times
  * the reciprocal of a cosine. Everything that is a decision about the result type belongs to
  * the instance.
  *
  * It is used as a typeclass (#780). A type with one canonical instance, as `Expression` has,
  * declares it as a `given` in its companion, where implicit scope finds it. A type with several,
  * as `String` has (one rendering for each surface syntax), declares none, and each is passed
  * explicitly with `using`.
  *
  * @tparam E the type of the result.
  */
trait MathAlgebra[E] {

  /**
    * A numeral without a suffix.
    * An instance may recognize it as one of its named constants, such as zero or one.
    *
    * @param x the value of the numeral.
    * @return the result for the numeral.
    */
  def number(x: Eager): E

  /**
    * A numeral with a unit suffix: a percentage or an angle in degrees.
    * An instance keeps it as it is, without recognizing it as a named constant.
    *
    * @param x the value of the numeral, already in its unit.
    * @return the result for the numeral.
    */
  def literal(x: Eager): E

  /**
    * A numeral that the grammar matched but could not read as a value.
    *
    * @param message a description of the numeral.
    * @return the result for an invalid numeral.
    */
  def invalid(message: String): E

  /** The constant pi. */
  def pi: E

  /** Euler's number, e. */
  def e: E

  /** The golden ratio, phi. */
  def phi: E

  /** The conjugate of the golden ratio, psi. */
  def psi: E

  /** The Euler-Mascheroni constant, gamma. */
  def gamma: E

  /** One half. */
  def half: E

  /** Infinity. */
  def infinity: E

  /** The imaginary unit, i. */
  def i: E

  /** The sum a + b. */
  def sum(a: E, b: E): E

  /** The product a times b. */
  def product(a: E, b: E): E

  /** a raised to the power b. */
  def power(a: E, b: E): E

  /** The negation of x. */
  def negate(x: E): E

  /** The reciprocal of x. */
  def reciprocal(x: E): E

  /** The square root of x. */
  def squareRoot(x: E): E

  /** The sine of x. */
  def sine(x: E): E

  /** The cosine of x. */
  def cosine(x: E): E

  /** The natural logarithm of x. */
  def ln(x: E): E

  /** e raised to the power x. */
  def exp(x: E): E

  /** The hyperbolic sine of x. */
  def sinh(x: E): E

  /** The hyperbolic cosine of x. */
  def cosh(x: E): E
}
