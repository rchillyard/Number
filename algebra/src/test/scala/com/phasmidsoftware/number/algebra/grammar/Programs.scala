/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.eager.WholeNumber

/**
  * Programs that use every constructor of `MathAlgebra`, and every place where a grammar needs
  * parentheses (#781).
  *
  * NOTE each numeral is a non-negative whole number: the round-trip law is stated for those,
  * since a negative numeral is written, and read back, as a negation.
  */
object Programs {

  private def w(k: Int) = WholeNumber(k)

  // NOTE this was written here until #786, which put it in main as Program.golden.
  val golden: Program = Program.golden

  val all: Seq[(String, Program)] = Seq(
    "golden" -> golden,
    "golden conjugate" -> Program.goldenConjugate,
    "difference" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.number(w(1)), a.negate(a.number(w(2))))),
    "left sum" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.sum(a.number(w(1)), a.number(w(2))), a.number(w(3)))),
    "right sum" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.number(w(1)), a.sum(a.number(w(2)), a.number(w(3))))),
    "right difference" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.number(w(1)), a.negate(a.sum(a.number(w(2)), a.number(w(3)))))),
    "right product" -> Program([E] => (a: MathAlgebra[E]) => a.product(a.number(w(2)), a.product(a.number(w(3)), a.number(w(4))))),
    "product of sums" -> Program([E] => (a: MathAlgebra[E]) => a.product(a.sum(a.number(w(1)), a.number(w(2))), a.sum(a.pi, a.e))),
    "quotient" -> Program([E] => (a: MathAlgebra[E]) => a.product(a.number(w(1)), a.reciprocal(a.number(w(2))))),
    "quotient of a product" -> Program([E] => (a: MathAlgebra[E]) => a.product(a.number(w(1)), a.reciprocal(a.product(a.number(w(2)), a.number(w(3)))))),
    "reciprocal" -> Program([E] => (a: MathAlgebra[E]) => a.reciprocal(a.number(w(2)))),
    "reciprocal times" -> Program([E] => (a: MathAlgebra[E]) => a.product(a.reciprocal(a.number(w(2))), a.number(w(3)))),
    "negated power" -> Program([E] => (a: MathAlgebra[E]) => a.negate(a.power(a.number(w(2)), a.number(w(2))))),
    "power of a negation" -> Program([E] => (a: MathAlgebra[E]) => a.power(a.negate(a.number(w(2))), a.number(w(2)))),
    "double negation" -> Program([E] => (a: MathAlgebra[E]) => a.negate(a.negate(a.number(w(2))))),
    "times a negation" -> Program([E] => (a: MathAlgebra[E]) => a.product(a.number(w(2)), a.negate(a.number(w(3))))),
    "minus a negation" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.number(w(1)), a.negate(a.negate(a.number(w(2)))))),
    "right power" -> Program([E] => (a: MathAlgebra[E]) => a.power(a.number(w(2)), a.power(a.number(w(3)), a.number(w(2))))),
    "left power" -> Program([E] => (a: MathAlgebra[E]) => a.power(a.power(a.number(w(2)), a.number(w(3))), a.number(w(2)))),
    "negative exponent" -> Program([E] => (a: MathAlgebra[E]) => a.power(a.number(w(2)), a.negate(a.number(w(1))))),
    "sum exponent" -> Program([E] => (a: MathAlgebra[E]) => a.power(a.number(w(2)), a.sum(a.number(w(1)), a.number(w(2))))),
    "power of a quotient" -> Program([E] => (a: MathAlgebra[E]) => a.power(a.product(a.number(w(1)), a.reciprocal(a.number(w(2)))), a.number(w(2)))),
    "Euler" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.power(a.e, a.product(a.i, a.pi)), a.number(w(1)))),
    "functions" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.sine(a.product(a.pi, a.half)), a.cosine(a.number(w(0))))),
    "logs" -> Program([E] => (a: MathAlgebra[E]) => a.product(a.ln(a.exp(a.number(w(1)))), a.exp(a.ln(a.number(w(2)))))),
    "hyperbolic" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.sinh(a.number(w(1))), a.negate(a.cosh(a.number(w(1)))))),
    "root of a sum" -> Program([E] => (a: MathAlgebra[E]) => a.squareRoot(a.sum(a.number(w(1)), a.number(w(2))))),
    "function squared" -> Program([E] => (a: MathAlgebra[E]) => a.power(a.sine(a.number(w(1))), a.number(w(2)))),
    "constants" -> Program([E] => (a: MathAlgebra[E]) => a.sum(a.sum(a.sum(a.phi, a.psi), a.gamma), a.product(a.infinity, a.i))),
  )
}
