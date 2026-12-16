package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.core.misc.Newton
import com.phasmidsoftware.number.top.SortCutoffModel.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.Try

/**
  * Specification of the SortCutoff worksheet: the theoretical cutoff point for transitioning
  * between MergeSort and InsertionSort, based on the estimated number of comparisons
  * performed by each sorting algorithm.
  *
  * Newton's method approximates the size at which the two comparison counts are equal.
  * If we approximate the problem by solving n^2/4 - n lg n = 0, we get n = 16.
  * Here we use a slightly more precise formula, from `SortCutoffModel`:
  * - InsertionSort: `(x - 1) * (x / 4 + 0.5)`
  * - MergeSort: `x * lg(x) + (lg(x) / 2 + 1) / 2`
  *
  * The worksheet and this spec share `SortCutoffModel`, so what is tested here is what the
  * worksheet runs (#721).
  */
class SortCutoffSpec extends AnyFlatSpec with should.Matchers {

  behavior of "SortCutoff"
  it should "evaluate lg(2) as 1 and lg(16) as 4" in {
    lg(2) shouldBe 1
    lg(16) shouldBe 4
  }

  // DERIVED: 15 × 4.5 = 67.5, 14 × 4.25 = 59.5 and 13 × 4 = 52.
  it should "evaluate insertionSortComparisons(16) as 67.5" in {
    insertionSortComparisons(16) shouldBe 67.5
    insertionSortComparisons(15) shouldBe 59.5
    insertionSortComparisons(14) shouldBe 52
  }

  // DERIVED: 16 × 4 + (4/2 + 1)/2 = 65.5.
  it should "evaluate mergeSortComparisons(16) as 65.5" in {
    mergeSortComparisons(16) shouldBe 65.5
    mergeSortComparisons(15) shouldBe 60.080081583029916
    mergeSortComparisons(14) shouldBe 54.75480763932085
  }

  // DERIVED: 67.5 - 65.5 = 2.
  it should "evaluate difference(16) as 2" in {
    difference(16) shouldBe 2
    difference(15) shouldBe -0.5800815830299157
    difference(14) shouldBe -2.754807639320852
  }

  it should "use Newton's method to solve for the cutoff value" in {
    val newton = Newton(difference, derivative)
    val result: Try[Double] = newton.solve(25, 1E-4, 16)
    result.isSuccess shouldBe true
    result.get shouldBe 15.24 +- 0.02
  }

}
