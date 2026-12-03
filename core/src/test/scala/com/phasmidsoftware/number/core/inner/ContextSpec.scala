/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.CoreContext.AnyRoot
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

  }
  it should "AnyScalar" in {

  }
}
