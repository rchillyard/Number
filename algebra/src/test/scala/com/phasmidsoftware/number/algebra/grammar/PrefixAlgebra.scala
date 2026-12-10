/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.eager.Eager

/**
  * A `MathAlgebra` that writes each parse as a fully parenthesised prefix expression, such as
  * "(+ 1 (* 2 3))", so that a test of a grammar sees the structure the grammar found and
  * nothing else (#774).
  */
object PrefixAlgebra extends MathAlgebra[String] {
  def number(x: Eager): String = x.render
  def literal(x: Eager): String = s"[${x.render}]"
  def invalid(message: String): String = s"!$message"
  val pi: String = "pi"
  val e: String = "e"
  override val phi: String = "phi"
  override val psi: String = "psi"
  val gamma: String = "gamma"
  val half: String = "half"
  val infinity: String = "infinity"
  val i: String = "i"
  def sum(a: String, b: String): String = s"(+ $a $b)"
  def product(a: String, b: String): String = s"(* $a $b)"
  def power(a: String, b: String): String = s"(^ $a $b)"
  def negate(x: String): String = s"(- $x)"
  def reciprocal(x: String): String = s"(/ $x)"
  def squareRoot(x: String): String = s"(sqrt $x)"
  def sine(x: String): String = s"(sin $x)"
  def cosine(x: String): String = s"(cos $x)"
  def ln(x: String): String = s"(ln $x)"
  def exp(x: String): String = s"(exp $x)"
  def sinh(x: String): String = s"(sinh $x)"
  def cosh(x: String): String = s"(cosh $x)"
}
