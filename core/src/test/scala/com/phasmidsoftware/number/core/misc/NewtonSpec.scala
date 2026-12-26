/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.misc

import com.phasmidsoftware.number.core.inner.ContinuedFraction
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.{Failure, Success}

class NewtonSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Newton"

  it should "solve x = cos(x)" in {
    val newton = Newton({ x => math.cos(x) - x }, { x => -math.sin(x) - 1 })
    newton.solve(10, 1E-10, 1.0) match {
      case Success(x) => x shouldBe 0.73908513322 +- 1E-11
      case Failure(t) => fail(t.getLocalizedMessage)
    }
  }

  it should "solve x * x = 2" in {
    val expected = 1.41421356237309504
    val newton = Newton({ x => x * x - 2 }, { x => 2 * x })
    val initialGuess = ContinuedFraction.root2.coefficients.take(4).last.toRational.toDouble
    newton.solve(100, 1E-15, initialGuess) match {
      case Success(x) => x shouldBe expected +- 1E-15
      case Failure(t) => fail(t.getLocalizedMessage)
    }
  }

  it should "fail at a stationary point that is not a root (#307)" in {
    // DERIVED: x² + 1 has no real root, and its slope 2x is zero at the initial guess 0, where f is 1.
    // This used to be Success(0.0).
    val newton = Newton({ x => x * x + 1 }, { x => 2 * x })
    val result = newton.solve(10, 1E-10, 0.0)
    result.isFailure shouldBe true
    result.failed.get.getMessage should include("slope is zero")
  }

  it should "still succeed at a stationary point that is a root" in {
    // DERIVED: x² has a double root at 0, where the slope is zero too; f(0) = 0 is within the threshold.
    val newton = Newton({ x => x * x }, { x => 2 * x })
    newton.solve(10, 1E-10, 0.0) shouldBe Success(0.0)
  }

  // NOTE a commented-out test named "worksheet", under a "Newton Worksheet" heading, was deleted
  // here in #677. It had no assertions at all: five `println`s of Euler's identity and the
  // half-pi trig values, which is a scratchpad rather than a test, and it has nothing to do with
  // Newton's method in any case. It would not compile either, since `Expression` lives in a
  // module above `core`. The facts it printed are asserted in `NumberSpec` and in the expression
  // module's own specs.
}
