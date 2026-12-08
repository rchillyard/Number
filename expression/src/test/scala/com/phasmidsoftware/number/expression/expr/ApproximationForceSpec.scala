/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.{Angle, NaturalExponential, Real, WholeNumber}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Tests of the `force` flag on `approximation` (#731, extended to the leaves by #735).
  *
  * The rule, documented on `Approximate.approximation` and implemented by
  * `Expression.approximateUnlessExact`, is that `force` governs the node it is given to and not
  * the tree below it: an exact node declines unless forced, an inexact one answers either way,
  * and every composite forces its own operands regardless.
  *
  * Before #731 only `BiFunction` forced its operands, and it had no gate of its own, so the answer
  * to `approximation(false)` depended on which node simplification happened to leave on top.
  */
class ApproximationForceSpec extends AnyFlatSpec with should.Matchers {

  private val fuzzy: Expression = Literal(Real("2.5*"))

  behavior of "approximation(force) on a composite Expression"

  it should "decline for an exact BiFunction and answer when forced" in {
    val x: Expression = Two plus Two
    x.isExact shouldBe true
    x.approximation(false) shouldBe None
    x.approximation(true) shouldBe Some(Real(4))
  }

  it should "answer for an inexact BiFunction either way" in {
    val x: Expression = Two plus fuzzy
    x.isExact shouldBe false
    x.approximation(false) shouldBe x.approximation(true)
    x.approximation(false).map(_.toDouble) shouldBe Some(4.5)
  }

  it should "decline for an exact UniFunction and answer when forced" in {
    val x: Expression = Two.ln
    x.isExact shouldBe true
    x.approximation(false) shouldBe None
    x.approximation(true).map(_.toDouble) shouldBe Some(math.log(2))
  }

  it should "decline for an exact Root and answer when forced" in {
    val x: Expression = Root.phi
    x.isExact shouldBe true
    x.approximation(false) shouldBe None
    x.approximation(true).map(_.toDouble) shouldBe Some((1 + math.sqrt(5)) / 2)
  }

  behavior of "approximation(force) on a Transcendental"

  it should "treat L2 and LgE alike, both being exact" in {
    // NOTE before #731 these disagreed: L2 wraps a UniFunction, which read the flag, and LgE
    // simplifies to a BiFunction, which did not -- so LgE answered Some(1.4426...) unforced.
    L2.isExact shouldBe true
    LgE.isExact shouldBe true
    L2.approximation(false) shouldBe None
    LgE.approximation(false) shouldBe None
    L2.approximation(true).map(_.toDouble) shouldBe Some(math.log(2))
    LgE.approximation(true).map(_.toDouble) shouldBe Some(1 / math.log(2))
  }

  it should "answer for the inexact EulerMascheroni either way" in {
    EulerMascheroni.isExact shouldBe false
    EulerMascheroni.approximation(false) shouldBe EulerMascheroni.approximation(true)
    EulerMascheroni.approximation(false).isDefined shouldBe true
  }

  behavior of "approximation(force) on an Aggregate"

  it should "decline when exact and yield a Real when forced" in {
    // NOTE the forced case used to throw ClassCastException (#394): the fold over two exact terms
    // stays a WholeNumber, and the result was cast to Real rather than asked for its approximation.
    val x: Expression = Aggregate.create(Sum, Seq(Two, Literal(3)))
    x.isExact shouldBe true
    x.approximation(false) shouldBe None
    x.approximation(true) shouldBe Some(Real(5))
  }

  it should "answer when inexact, though one of its terms is exact" in {
    // NOTE before #731 this was None: the terms were asked with `force`, so the exact Two declined
    // and FP.sequence failed on it, whatever the Aggregate's own exactness.
    val x: Expression = Aggregate.create(Sum, Seq(Two, fuzzy))
    x.isExact shouldBe false
    x.approximation(false).map(_.toDouble) shouldBe Some(4.5)
    x.approximation(false) shouldBe x.approximation(true)
  }

  behavior of "approximation(force) on a leaf"

  it should "decline an exact Real unless forced, and answer a fuzzy one either way" in {
    Literal(Real(1)).approximation(false) shouldBe None
    Literal(Real(1)).approximation(true) shouldBe Some(Real(1))
    fuzzy.approximation(false).isDefined shouldBe true
    fuzzy.approximation(true).isDefined shouldBe true
  }

  it should "decline to convert a non-Real value unless forced" in {
    Two.isExact shouldBe true
    Two.approximation(false) shouldBe None
    Two.approximation(true) shouldBe Some(Real(2))
  }

  it should "keep an exact Angle or NaturalExponential exact unless forced (#735)" in {
    Literal(Angle.pi).isExact shouldBe true
    Literal(Angle.pi).approximation(false) shouldBe None
    Literal(Angle.pi).approximation(true).map(_.toDouble) shouldBe Some(math.Pi)
    val e = NaturalExponential(WholeNumber.one)
    e.isExact shouldBe true
    e.approximation(false) shouldBe None
    e.approximation(true).map(_.toDouble) shouldBe Some(math.E)
  }
}
