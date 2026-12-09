/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.eager.WholeNumber

/**
  * An expression written once against `MathAlgebra`, which each instance interprets in its own
  * way (#781): as an `Expression`, as LaTeX or plain text, or as a `Double`.
  *
  * For example, the golden ratio, which is `Program.golden`:
  *
  * {{{
  * Program([E] => (a: MathAlgebra[E]) =>
  *   a.product(a.sum(a.number(WholeNumber(1)), a.squareRoot(a.number(WholeNumber(5)))), a.half))
  * }}}
  */
trait Program {

  /**
    * Interprets this program in the given algebra.
    *
    * @tparam E the type of the result.
    * @return the result.
    */
  def apply[E](using algebra: MathAlgebra[E]): E
}

object Program {

  /**
    * A program from a polymorphic function, for example
    * `Program([E] => (a: MathAlgebra[E]) => a.sum(a.pi, a.e))`.
    *
    * @param f the program, as a function of its algebra.
    * @return a `Program`.
    */
  def apply(f: [E] => MathAlgebra[E] => E): Program = new Program {
    def apply[E](using algebra: MathAlgebra[E]): E = f[E](algebra)
  }

  /**
    * The golden ratio, phi = (1 + √5) · ½, the positive root of x² − x − 1.
    *
    * NOTE this is the ONE place the formula is written (#786). `MathAlgebra.phi` runs it by
    * default, and an instance overrides that only where it has a better representation: the
    * renderers write the symbol, and `ExpressionAlgebra` gives the exact root `Root.phi`, which is
    * tested against this program.
    */
  val golden: Program =
    Program([E] => (a: MathAlgebra[E]) => a.product(a.sum(a.number(WholeNumber(1)), a.squareRoot(a.number(WholeNumber(5)))), a.half))

  /**
    * The conjugate of the golden ratio, psi = (1 − √5) · ½, the negative root of x² − x − 1.
    * `MathAlgebra.psi` runs it by default; see `golden`.
    */
  val goldenConjugate: Program =
    Program([E] => (a: MathAlgebra[E]) => a.product(a.sum(a.number(WholeNumber(1)), a.negate(a.squareRoot(a.number(WholeNumber(5))))), a.half))
}
