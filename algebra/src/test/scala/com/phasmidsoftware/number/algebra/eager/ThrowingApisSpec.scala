/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import com.phasmidsoftware.number.algebra.util.AlgebraException
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.misc.CoreExceptionWithCause
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.Success

/**
  * Methods in algebra that threw on legitimate input (#945). Where the answer exists, the method now
  * gives it; where it does not, the method throws as documented and a Try-valued sibling fails instead.
  * The core module's counterparts are in core's ThrowingApisSpec.
  */
class ThrowingApisSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Number.compare(Scalar) with an Angle (#945)"
  it should "compare an exact number with an angle, as Real already did" in {
    // DERIVED: 1 < pi < 4, and an angle of zero is 0.
    WholeNumber(1).compare(Angle.pi) shouldBe -1
    WholeNumber(4).compare(Angle.pi) shouldBe 1
    WholeNumber(1).compare(Angle.zero) shouldBe 1
    Real(1).compare(Angle.pi) shouldBe -1
  }

  behavior of "Exponential + across bases (#945)"
  it should "rebase the binary exponential: e^1 + 2^1 is e^(1 + ln 2)" in {
    // Wolfram: N[1 + Log[2], 17] = 1.6931471805599453
    val natural = NaturalExponential(WholeNumber.one)
    val binary = BinaryExponential(WholeNumber.one)
    for (z <- Seq(natural + binary, binary + natural)) z match {
      case NaturalExponential(x) => x.toDouble shouldBe 1.6931471805599453 +- 1E-15
      case other => fail(s"expected a NaturalExponential, got $other")
    }
  }

  behavior of "Valuable.sum and product of an Angle and a Real (#945)"
  it should "convert the angle to a Real, as subtract and divide already do" in {
    // Wolfram: N[Pi + 2, 17] = 5.1415926535897932; N[2 Pi, 17] = 6.2831853071795865
    Angle.pi.sum(Real(2)) match {
      case r: Real => r.asDouble shouldBe 5.1415926535897932 +- 1E-14
      case other => fail(s"expected a Real, got $other")
    }
    Real(2).sum(Angle.pi) match {
      case r: Real => r.asDouble shouldBe 5.1415926535897932 +- 1E-14
      case other => fail(s"expected a Real, got $other")
    }
    Angle.pi.product(Real(2)) match {
      case r: Real => r.asDouble shouldBe 6.2831853071795865 +- 1E-14
      case other => fail(s"expected a Real, got $other")
    }
  }

  behavior of "LinearSolution.add (#945)"
  it should "add an angle and a number, where it threw a ClassCastException" in {
    // Wolfram: N[Pi + 1, 17] = 4.1415926535897932
    LinearSolution(Angle.pi).add(LinearSolution(WholeNumber.one)) match {
      case Success(LinearSolution(r: Real)) => r.asDouble shouldBe 4.1415926535897932 +- 1E-14
      case other => fail(s"expected a LinearSolution of a Real, got $other")
    }
  }
  it should "keep + as an operator that throws where add fails, and * where there is no Structure" in {
    // NOTE 2e is not a Structure, so there is no exact answer: a documented precondition.
    an[AlgebraException] should be thrownBy (LinearSolution(NaturalExponential(WholeNumber.one)) * Rational(2))
  }

  behavior of "parsing a String that is not a number (#945)"
  it should "fail from Eager.parse, and throw from Eager.apply and Real.apply as FuzzyNumber does" in {
    Eager.parse("abc").isFailure shouldBe true
    Eager.parse("2.5") shouldBe Success(Eager("2.5"))
    a[CoreExceptionWithCause] should be thrownBy Eager("abc")
    a[CoreExceptionWithCause] should be thrownBy Real("abc")
  }
}
