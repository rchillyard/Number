/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar.mill

import com.phasmidsoftware.number.core.misc.Stack
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Tests of `core.misc.Stack`, the contract #286 extracted from the mill.
  *
  * NOTE this spec lives in `algebra` because `Mill` is the only implementation and `core` sits
  * below `algebra` (it lived in `expression` until #768 moved the mill down). It used to exercise each case twice, once through `core.mill.CoreMill` as
  * well; #760 removed that mill, so the second half is gone with it. Every case still goes through
  * a `Stack` reference rather than a `Mill` one, so the spec fails if `Mill` stops implementing
  * the trait.
  */
class StackSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Stack"

  private val item: Item = Item("1")
  private val item2: Item = Item("2")

  it should "report an empty stack as empty" in {
    val s: Stack[Item] = Mill.empty
    s.isEmpty shouldBe true
  }

  it should "report a stack with one element as not empty" in {
    val s: Stack[Item] = Mill.empty.push(item)
    s.isEmpty shouldBe false
  }

  it should "pop what was pushed, leaving an empty stack" in {
    val (xo, s) = (Mill.empty.push(item): Stack[Item]).pop
    xo shouldBe Some(item)
    s.isEmpty shouldBe true
  }

  it should "pop in last-in-first-out order" in {
    val (xo, _) = (Mill.empty.push(item).push(item2): Stack[Item]).pop
    xo shouldBe Some(item2)
  }

  it should "give a fresh iterator on every traversal" in {
    val s: Stack[Item] = Mill(item, item2)
    s.iterator.toList shouldBe List(item2, item)
    s.iterator.toList shouldBe List(item2, item)
  }

  it should "survive repeated Iterable traversal" in {
    // NOTE the regression test for the defect #700's extraction removed: the mill that declared
    // `iterator` as a `lazy val` answered 0 the second time round.
    val m = Mill(item, item2)
    m.size shouldBe 2
    m.size shouldBe 2
  }

  it should "pop (None, empty) from an empty stack" in {
    val (xo, s) = (Mill.empty: Stack[Item]).pop
    xo shouldBe None
    s.isEmpty shouldBe true
  }
}
