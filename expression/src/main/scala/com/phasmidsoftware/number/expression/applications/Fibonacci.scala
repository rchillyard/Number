/*
 * Copyright (c) 2025-2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.applications

import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.expression.expr.Expression.ExpressionOps
import com.phasmidsoftware.number.expression.expr.{Expression, Root}

import scala.annotation.tailrec

/**
  * The Fibonacci sequence, expressed two ways: by the recurrence, and by Binet's formula
  * written as an `Expression` over the golden ratio φ and its conjugate ψ.
  *
  * The second is the interesting one. It is a worked example of the expression algebra
  * carrying an irrational quantity symbolically: φ and ψ are the two roots of
  * `x² - x - 1 = 0`, and `(φⁿ - ψⁿ) / √5` is an integer for every `n`, although no step of
  * the calculation is.
  *
  * NOTE: this object lived in `core.applications` until 1.12.0, commented out from its first
  * line to its last. It could not compile there: `Expression` and `Root` are in the
  * `expression` module, which sits above `core`, so the file was stranded by the move to a
  * multi-module build in 2025. It is reinstated here, in the module that holds the types it
  * needs.
  */
object Fibonacci {

  /**
    * φ, the golden ratio: the branch-0 root of `x² - x - 1 = 0`, approximately 1.6180339887.
    */
  val phi: Expression = Root.phi

  /**
    * ψ, the conjugate of φ: the branch-1 root of the same equation, approximately -0.6180339887.
    */
  val psi: Expression = Root.psi

  /**
    * √5, which is `φ - ψ`.
    *
    * NOTE: it is written as `5 ∧ ½` rather than as `phi - psi`, which would read better and
    * would be the same number. `phi - psi` currently simplifies to `0`
    * (https://github.com/rchillyard/Number/issues/655), so writing it that way makes every
    * `fibExpression` divide by zero. Change this to `phi - psi` when that issue is fixed.
    */
  val root5: Expression = Expression(5) ∧ Expression(Rational.half)

  /**
    * The nth Fibonacci number as an `Expression`, by Binet's formula.
    *
    * The result materializes to a fuzzy `Real` whose nominal value is the Fibonacci number:
    * the φⁿ and ψⁿ terms are irrational and the cancellation that makes the answer an integer
    * happens numerically, so the fuzz grows with `n`. For an exact answer, use `fib`.
    *
    * NOTE: `fibExpression(1)` is wrong today. It is `(φ - ψ) / √5`, which is 1, but `φ - ψ`
    * simplifies to `0` (https://github.com/rchillyard/Number/issues/655) so it materializes as
    * 0. Every other `n` is correct, including `n = 0`. `FibonacciSpec` pins this.
    *
    * @param n the index into the sequence, counting `fib(0) = 0`.
    * @return the expression `(φⁿ - ψⁿ) / √5`.
    */
  def fibExpression(n: Int): Expression =
    ((phi ∧ n) - (psi ∧ n)) / root5

  /**
    * The nth Fibonacci number, exactly.
    *
    * This is the recurrence, not Binet's formula, and deliberately so: `fibExpression`
    * materializes to a fuzzy `Real` whose error grows with `n`, so reading an exact `BigInt`
    * off it would be sound only for small `n` and would silently stop being sound later.
    * The two are cross-checked against each other in `FibonacciSpec`.
    *
    * @param n the index into the sequence, counting `fib(0) = 0`; must be non-negative.
    * @return the nth Fibonacci number.
    * @throws java.lang.IllegalArgumentException if `n` is negative.
    */
  def fib(n: Int): BigInt = {
    require(n >= 0, s"Fibonacci.fib: n must be non-negative, not $n")

    @tailrec
    def inner(k: Int, a: BigInt, b: BigInt): BigInt =
      if (k == 0) a else inner(k - 1, b, a + b)

    inner(n, BigInt(0), BigInt(1))
  }
}
