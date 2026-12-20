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
class LazyFunctionSpec extends flatspec.AnyFlatSpec with should.Matchers {

  //  private val one = LazyRational(1)
  private val double = Product(Rational(2))
  private val half = Product(Rational.one / 2)
  private val genericDouble = Named("double", { (x: Rational) => x * 2 })

  "Compose" should "yield identity result when complementary functions composed" in {
    val doubleHalf = double.compose(half)
    doubleHalf.apply(Rational.one) shouldBe Rational.one
  }

  it should "form Identity when complementary functions provided" in {
    val doubleHalf = double.compose(half)
    doubleHalf shouldBe Identity[Rational]()
  }

  it should "form Composed when non-complementary functions provided (1)" in {
    val doubleHalf = genericDouble.compose(half)
    doubleHalf should matchPattern { case Composed(_, _) => }
    doubleHalf(Rational.one) should be(Rational.one)
  }

  it should "form Composed when non-complementary functions provided (2)" in {
    val increment = Sum(Rational.one)
    val halveAndAddOne = increment.compose(half)
    //    println(halveAndAddOne)
    halveAndAddOne should matchPattern { case Composed(_, _) => }
    halveAndAddOne(Rational.one) should be(Rational(3) / 2)
  }

  //  "differentiable composition" should "work" in {
  //    ComposedDifferentiable(ExpDifferentiable[Fuzzy](),Product[Fuzzy](2))
  //  }

}