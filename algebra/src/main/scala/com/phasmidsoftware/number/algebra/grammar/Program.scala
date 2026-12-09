/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

/**
  * An expression written once against `MathAlgebra`, which each instance interprets in its own
  * way (#781): as an `Expression`, as LaTeX or plain text, or as a `Double`.
  *
  * For example, the golden ratio:
  *
  * {{{
  * val golden: Program = new Program {
  *   def apply[E](using a: MathAlgebra[E]): E =
  *     a.product(a.sum(a.number(Eager(1)), a.squareRoot(a.number(Eager(5)))), a.half)
  * }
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
}
