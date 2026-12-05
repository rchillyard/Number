/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.CoreContext.{AnyLog, AnyRoot, AnyScalar}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class ContextSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Context"
  it should "or" in {
    val representation = NatLog
    val natLogContext = RestrictedContext(representation)
    natLogContext.repQualifies(representation) shouldBe true
    ImpossibleContext.repQualifies(representation) shouldBe false
    val contextOr = natLogContext `or` ImpossibleContext
    contextOr.repQualifies(representation) shouldBe true
  }
  it should "and" in {
    val representation = NatLog
    val natLogContext = RestrictedContext(representation)
    natLogContext.repQualifies(representation) shouldBe true
    ImpossibleContext.repQualifies(representation) shouldBe false
    val contextOr = natLogContext `and` ImpossibleContext
    contextOr.repQualifies(representation) shouldBe false
  }
  it should "not" in {
    val notLogContext = RestrictedContext(NatLog).not
    notLogContext.repQualifies(NatLog) shouldBe false
    notLogContext.repQualifies(PureNumber) shouldBe true
  }
  it should "AnyRoot" in {
    AnyRoot.repQualifies(NatLog) shouldBe false
    AnyRoot.repQualifies(SquareRoot) shouldBe true
    AnyRoot.repQualifies(SquareRoot) shouldBe true
    AnyRoot.repQualifies(PureNumber) shouldBe false
  }
  it should "AnyLog" in {
    AnyLog.repQualifies(NatLog) shouldBe true
    AnyLog.repQualifies(Log2) shouldBe true
    AnyLog.repQualifies(Log10) shouldBe true
    // NOTE Euler is one of the four, although e∧i𝛑 is not a logarithm in the way the other
    // three are: it is here because it is built from NatLog.
    AnyLog.repQualifies(Euler) shouldBe true
    AnyLog.repQualifies(PureNumber) shouldBe false
    AnyLog.repQualifies(Radian) shouldBe false
    AnyLog.repQualifies(SquareRoot) shouldBe false
  }
  it should "AnyScalar" in {
    AnyScalar.repQualifies(PureNumber) shouldBe true
    AnyScalar.repQualifies(Radian) shouldBe true
    // NOTE Degree and Percent are Scalar representations too, but AnyScalar names only two of
    // them, so neither qualifies.
    AnyScalar.repQualifies(Degree) shouldBe false
    AnyScalar.repQualifies(Percent) shouldBe false
    AnyScalar.repQualifies(NatLog) shouldBe false
    AnyScalar.repQualifies(SquareRoot) shouldBe false
  }
}
