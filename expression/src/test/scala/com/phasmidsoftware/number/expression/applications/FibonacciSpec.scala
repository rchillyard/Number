/*
 * Copyright (c) 2025-2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.applications

import com.phasmidsoftware.number.expression.applications.Fibonacci.{fib, fibExpression, phi, psi, root5}
import com.phasmidsoftware.number.expression.expr.Expression.ExpressionOps
import com.phasmidsoftware.number.expression.expr.{Expression, MinusOne, One}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class FibonacciSpec extends AnyFlatSpec with should.Matchers {

  /**
    * The nominal value of an expression as a Double, via its approximation.
    */
  private def approx(e: Expression): Double =
    e.approximation.map(_.toDouble).getOrElse(fail(s"no approximation for $e"))

  behavior of "fib"

  it should "give the base cases" in {
    fib(0) shouldBe BigInt(0)
    fib(1) shouldBe BigInt(1)
    fib(2) shouldBe BigInt(1)
  }

  it should "give the first fifteen" in {
    val expected = Seq(0, 1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377) map (BigInt(_))
    (0 to 14) map fib shouldBe expected
  }

  it should "satisfy the recurrence" in {
    for (n <- 2 to 60)
      fib(n) shouldBe fib(n - 1) + fib(n - 2)
  }

  it should "go beyond Long" in {
    fib(100) shouldBe BigInt("354224848179261915075")
    fib(300) shouldBe BigInt("222232244629420445529739893461909967206666939096499764990979600")
  }

  it should "reject a negative index" in {
    an[IllegalArgumentException] should be thrownBy fib(-1)
  }

  behavior of "the golden ratio"

  it should "have the defining values" in {
    approx(phi) shouldBe 1.618033988749895 +- 1E-12
    approx(psi) shouldBe -0.618033988749895 +- 1E-12
    approx(root5) shouldBe 2.23606797749979 +- 1E-12
  }

  it should "simplify the sum and the product of the two roots" in {
    // phi + psi is -p for the equation x^2 - x - 1 = 0, which is 1
    approx(phi `plus` psi) shouldBe 1.0 +- 1E-12
    // phi * psi is q, which is -1
    (phi * psi).simplify shouldBe MinusOne
  }

  it should "simplify phi squared to one plus phi" in {
    (phi ∧ 2).simplify shouldBe (One `plus` phi)
    approx(phi ∧ 2) shouldBe 2.618033988749895 +- 1E-12
  }

  behavior of "fibExpression"

  it should "agree with fib, for n up to 30" in {
    // n = 1 is excluded: see the next test, and issue 655
    for (n <- (0 to 30) filterNot (_ == 1)) {
      val d = approx(fibExpression(n))
      BigInt(math.round(d)) shouldBe fib(n)
    }
  }

  it should "stay close, not merely round correctly" in {
    // Binet is evaluated numerically, so the error grows with n; at n = 30 it is still tiny
    // relative to fib(30) = 832040.
    val d = approx(fibExpression(30))
    d shouldBe 832040.0 +- 1E-6
  }

  // NOTE: this test asserts the WRONG answer, on purpose.
  //
  // fibExpression(1) is (phi - psi) / root5, which is 1. It materializes as 0, because
  // phi - psi simplifies to 0: see https://github.com/rchillyard/Number/issues/655. Pinning
  // the defect here means that fixing 655 makes this test fail rather than leaving the bug
  // silently covered by a loop that skips n = 1.
  //
  // When 655 is fixed: delete this test, drop the filterNot above, and change
  // Fibonacci.root5 to be phi - psi.
  it should "get fibExpression(1) wrong until issue 655 is fixed" in {
    approx(fibExpression(1)) shouldBe 0.0
    fib(1) shouldBe BigInt(1) // which is what it should be
  }
}
