/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner
import scala.annotation.nowarn
import org.scalatest.flatspec
import org.scalatest.matchers.should

/**
  * @author scalaprof
  */
@nowarn("cat=deprecation") // NOTE tests the deprecated lazy-number prototype, removed in 1.15.0 (#930)
class LazyNumberRationalSpec extends flatspec.AnyFlatSpec with should.Matchers {

  val rat1: LazyRational = LazyRational(1)
  val rat2: LazyRational = LazyRational(Rational(2))
  val square: Named[Rational] = Named[Rational]("square", { x => x * x })
  val rat4: LazyNumber[Rational] = rat2 `map` square

  "rat1" should "be 1" in {
    rat1.get shouldBe Rational.one
  }

  it should "be -1 after negate" in {
    (-rat1).get shouldBe (-Rational.one)
  }

  it should "be 0 after minus(1)" in {
    rat1.-(rat1).get shouldBe Rational.zero
  }

  "rat2" should "be 2" in {
    rat2.get shouldBe (Rational.one + Rational.one)
  }

  it should "be 4 when multiplied by itself" in {
    (rat2 * rat2).get shouldBe Rational(4)
  }

  it should "be 1 when divided by itself" in {
    (rat2 / rat2).get shouldBe Rational.one
  }

  it should "be 3 when added to one" in {
    (rat2 + rat1).get shouldBe Rational(3)
  }

  it should "be 6 when added to one and three" in {
    (rat2 + rat1 + LazyRational(3)).get shouldBe Rational(6)
  }

  it should "be 3 when added to one by explicit function" in {
    val lr = rat2 `map` Named("add Rat.1", { x => x + Rational.one })
    lr.get shouldBe (Rational.one * 3)
  }

  "for comprehension" should "give 4" in {
    val z = for (x <- rat2) yield square(x)
    z.get should be(Rational(4))
  }

  it should "give 8" in {
    val z = for (x <- rat2; y <- rat4) yield x * y
    z.get should be(Rational(8))
  }

  // NOTE a commented-out test named "give NoFunction" was deleted here in #677. It could not be
  // re-enabled: it needs a guard in the for-comprehension, so `withFilter` on `LazyNumber`, which
  // does not exist, and it names `NoFunction`, which is itself commented out in `LazyFunction`
  // with the remark that it would be needed if `LazyNumber` had a filter. It also used `two` and
  // `four`, which this spec has not had since they became `rat2` and `rat4`. So it is a sketch of
  // a feature nobody built, not a test of one that broke, and there is nothing here to assert
  // until filtering exists.

}