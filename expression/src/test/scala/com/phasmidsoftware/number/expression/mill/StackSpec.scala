/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.mill

import com.phasmidsoftware.number.core.mill.{CoreMill, CoreMillItem}
import com.phasmidsoftware.number.core.misc.Stack
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

/**
  * Tests of `core.misc.Stack`, the contract extracted by #286 from `CoreMill` and `Mill`.
  *
  * NOTE this spec lives in `expression` because that is the only module that can see BOTH
  * implementations: `core` sits below `expression` and cannot name `Mill`. Each case therefore
  * exercises the same behavior twice, once through each, and does so through a `Stack` reference
  * rather than through `CoreMill` or `Mill`, so that it fails if either mill stops implementing
  * the shared trait.
  */
class StackSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Stack"

  private val coreItem: CoreMillItem = CoreMillItem("1")
  private val item: Item = Item("1")

  it should "report an empty stack as empty" in {
    val s: Stack[CoreMillItem] = CoreMill.empty
    val t: Stack[Item] = Mill.empty
    s.isEmpty shouldBe true
    t.isEmpty shouldBe true
  }

  it should "report a stack with one element as not empty" in {
    val s: Stack[CoreMillItem] = CoreMill.empty.push(coreItem)
    val t: Stack[Item] = Mill.empty.push(item)
    s.isEmpty shouldBe false
    t.isEmpty shouldBe false
  }

  it should "pop what was pushed, leaving an empty stack" in {
    val (xo, s) = CoreMill.empty.push(coreItem).pop
    val (yo, t) = Mill.empty.push(item).pop
    xo shouldBe Some(coreItem)
    yo shouldBe Some(item)
    s.isEmpty shouldBe true
    t.isEmpty shouldBe true
  }

  it should "pop in last-in-first-out order" in {
    val coreItem2: CoreMillItem = CoreMillItem("2")
    val item2: Item = Item("2")
    val (xo, _) = (CoreMill.empty.push(coreItem).push(coreItem2): Stack[CoreMillItem]).pop
    val (yo, _) = (Mill.empty.push(item).push(item2): Stack[Item]).pop
    xo shouldBe Some(coreItem2)
    yo shouldBe Some(item2)
  }

  it should "give a fresh iterator on every traversal" in {
    val coreItem2: CoreMillItem = CoreMillItem("2")
    val item2: Item = Item("2")
    val s: Stack[CoreMillItem] = CoreMill(coreItem, coreItem2)
    val t: Stack[Item] = Mill(item, item2)
    s.iterator.toList shouldBe List(coreItem2, coreItem)
    s.iterator.toList shouldBe List(coreItem2, coreItem)
    t.iterator.toList shouldBe List(item2, item)
    t.iterator.toList shouldBe List(item2, item)
  }

  it should "survive repeated Iterable traversal of either mill" in {
    // NOTE this is the regression test for the defect the extraction removed: `CoreMill` declared
    // `iterator` as a `lazy val`, so the SECOND call of each pair below answered 0 (#700).
    val m = CoreMill(coreItem, CoreMillItem("2"))
    val n = Mill(item, Item("2"))
    m.size shouldBe 2
    m.size shouldBe 2
    n.size shouldBe 2
    n.size shouldBe 2
  }

  it should "pop (None, empty) from an empty stack" in {
    val (xo, s) = (CoreMill.empty: Stack[CoreMillItem]).pop
    val (yo, t) = (Mill.empty: Stack[Item]).pop
    xo shouldBe None
    yo shouldBe None
    s.isEmpty shouldBe true
    t.isEmpty shouldBe true
  }
}
