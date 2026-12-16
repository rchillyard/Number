/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.applications

import com.phasmidsoftware.number.core.applications.Approximation
import com.phasmidsoftware.number.core.applications.Approximation.evaluateWithoutDerivative
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.negate
import com.phasmidsoftware.number.core.numerical.{FuzzyEquality, FuzzyNumber}
import org.scalatest.PrivateMethodTester
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.{Success, Try}

class ApproximationSpec extends AnyFlatSpec with should.Matchers with PrivateMethodTester with FuzzyEquality {

  behavior of "Approximation"
  /**
    * NOTE you can find a discussion of the solution of this polynomial at [[https://en.wikipedia.org/wiki/Householder%27s_method#Example]].
    */
  val newtonsPolynomial: Double => Double = x => x * x * x + 6 * x * x + 10 * x - 1
  val newtonsDerivative: Double => Double = x => 3 * x * x + 12 * x + 10
  val newtonsSecondDerivative: Double => Double = x => 6 * x + 12
  val cosineFunction: Double => Double = x => math.cos(x) - x
  val cosineDerivative: Double => Double = x => -math.sin(x) - 1
  val cosineSecondDerivative: Double => Double = x => -math.cos(x)
  it should "solve Newton's original problem" in {
    val result = Approximation.solve(0.99,
      newtonsPolynomial,
      newtonsDerivative
    )(FuzzyNumber.ten.getInverse)
    result.isSuccess shouldBe true
    result.get should ===(FuzzyNumber(0.0945514815423266))
  }
  it should "solve cosine problem" in {
    val result = Approximation.solve(0.9,
      cosineFunction,
      cosineDerivative
    )(FuzzyNumber.half)
    result.isSuccess shouldBe true
    val expected = FuzzyNumber.parse("0.73908513321516070(49)").get
    result.get should ===(expected)
  }
  it should "solve cosine problem using Halley's method" in {
    val result = Approximation.solve(0.9,
      cosineFunction,
      cosineDerivative,
      cosineSecondDerivative
    )(FuzzyNumber.half)
    result.isSuccess shouldBe true
    val expected = FuzzyNumber.parse("0.73908513321516070(44)").get
    result.get should ===(expected)
  }
  // NOTE: the iteration values are not exactly the same as in Wikipedia
  it should "solve Newton's original problem using Halley's method" in {
    val result = Approximation.solve(0.9,
      newtonsPolynomial,
      newtonsDerivative,
      newtonsSecondDerivative,
    )(FuzzyNumber.ten.getInverse)
    result.isSuccess shouldBe true
    val expected = FuzzyNumber.parse("0.0945514815423266*").get
    result.get should ===(expected)
  }
  it should "solve Wikipedia example using Halley's method" in {
    val result = Approximation.solve(0.1,
      newtonsPolynomial,
      newtonsDerivative,
      newtonsSecondDerivative,
    )(FuzzyNumber.zero)
    result.isSuccess shouldBe true
  }
  it should "solve the inverse square root problem for 0.15625" in {
    val x = 0.15625
    val inverseSquareRoot: Double => Double = y => y * y - 1.0 / x
    val inverseDerivative: Double => Double = y => 2 * y

    val result = Approximation.solve(0.2, inverseSquareRoot, inverseDerivative)(FuzzyNumber(2.5))
    result.isSuccess shouldBe true
  }
  it should "evaluate newtonsPolynomial" in {
    newtonsPolynomial(0.1) shouldBe 0.06099999999999994
    newtonsPolynomial(0.094) shouldBe -0.006153416000000078
    newtonsPolynomial(0.09455) shouldBe -1.653612862495546E-5
  }
  it should "evaluate newtonsDerivative" in {
    newtonsDerivative(0.1) shouldBe 11.23
    newtonsDerivative(0.094) shouldBe 11.154508
    newtonsDerivative(0.09455) shouldBe 11.1614191075
  }
  it should "evaluate newtonsSecondDerivative" in {
    newtonsSecondDerivative(0.1) shouldBe 12.6
    newtonsSecondDerivative(0.094) shouldBe 12.564
    newtonsSecondDerivative(0.09455) shouldBe 12.5673
  }
  it should "evaluate newtons method" in {
    0.1 - newtonsPolynomial(0.1) / newtonsDerivative(0.1) shouldBe 0.09456812110418523
    0.094 - newtonsPolynomial(0.094) / newtonsDerivative(0.094) shouldBe 0.09455165283847572
    0.09455 - newtonsPolynomial(0.09455) / newtonsDerivative(0.09455) shouldBe 0.0945514815435623
  }
  it should "converged" in {
    Approximation.converged(newtonsPolynomial, newtonsDerivative)(0.9)(FuzzyNumber(0.0945514815423266), FuzzyNumber.zero) shouldBe Success(true)
  }
  it should "iterate" in {
    val iterate: FuzzyNumber => Try[FuzzyNumber] = Approximation.iterate(newtonsPolynomial, newtonsDerivative)
    val zy = iterate(FuzzyNumber(0.1))
    zy.isSuccess shouldBe true
  }
  it should "delta" in {
    val zy = Approximation.evaluate(newtonsPolynomial, newtonsDerivative)(FuzzyNumber(0.09456812110))
    zy.isSuccess shouldBe true

  }
  it should "do correction for Newton's polynomial" in {
    val correctionSymbol = Symbol("correction")
    val z = PrivateMethod[Try[FuzzyNumber]](correctionSymbol)
    val x = FuzzyNumber(0.1)
    val py = evaluateWithoutDerivative(newtonsPolynomial)(x) // x∧3 + 6x∧2 + 10x - 1
    val qy = evaluateWithoutDerivative(newtonsDerivative)(x) // 3x∧2 + 12x + 10
    val ry = for (p <- py; q <- qy) yield p `doDivide` q
    val cy: Try[FuzzyNumber] = Approximation invokePrivate z(qy.get, x, negate(ry.get), Seq(newtonsPolynomial, newtonsDerivative, newtonsSecondDerivative))
    cy.isSuccess shouldBe true
    cy.get.toNominalDouble.isDefined shouldBe true
    cy.get.toNominalDouble.get shouldBe -0.00544848 +- 1E-7
  }
  it should "do correction for cosine problem" in {
    val correctionSymbol = Symbol("correction")
    val z = PrivateMethod[Try[FuzzyNumber]](correctionSymbol)
    val x = FuzzyNumber.half
    val py = evaluateWithoutDerivative(cosineFunction)(x) // cos(x) - x
    val qy = evaluateWithoutDerivative(cosineDerivative)(x) // -sin(x) - 1
    val ry = for (p <- py; q <- qy) yield p `doDivide` q
    val cy: Try[FuzzyNumber] = Approximation invokePrivate z(qy.get, x, negate(ry.get), Seq(cosineFunction, cosineDerivative, cosineSecondDerivative))
    cy.isSuccess shouldBe true
    cy.get.toNominalDouble.isDefined shouldBe true
    cy.get.toNominalDouble.get shouldBe 0.23726217439 +- 1E-7
  }
}
