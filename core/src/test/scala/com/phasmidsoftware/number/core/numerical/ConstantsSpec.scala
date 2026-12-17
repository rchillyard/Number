package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{Log2, Rational}
import com.phasmidsoftware.number.core.numerical.Constants.gammaDigits
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.language.postfixOps
import scala.math.Numeric.Implicits.infixNumericOps

class ConstantsSpec extends AnyFlatSpec with should.Matchers with FuzzyEquality {

//  implicit object ExpressionEquality extends Equality[Expression] {
//    def areEqual(a: Expression, b: Any): Boolean = b match {
//      case n: Number => new ExpressionOps(a).compare(Literal(n)) == 0
//      case n: Expression => a.compare(n) == 0
//      case _ => false
//    }
//  }


  val gDigits = "6.67430(15)E-11" // m ∧ 3 kg ∧ -1 s ∧ -2
  val boltzmannDigits = "1380649.E-29" // J K ∧ -1
  val sPlanck = "6.6260701500E-34" // J Hz ∧ -1
  val sC = "299792458" // m sec ∧ -1
  val sMu = "1836.15267343(11)" // (dimensionless)

  behavior of "constants"
  it should "have root2" in {
    val target = Constants.root2
    val value = target.normalize
    value match {
      case RealField(n) => n should ===(FuzzyNumber(math.sqrt(2)))
      case _ => fail(s"wrong result: $value")
    }
    target.multiply(target) shouldBe Constants.two
  }
  it should "have root2 a" in {
    val target: Field = Constants.root2
    val expected = RealField(FuzzyNumber(Rational.half, Log2))
    target should ===(expected)
  }
  it should "have root3" in {
    val target = Constants.root3
    target.isExact shouldBe true
    val value = target.normalize
    value should ===(RealField(math.sqrt(3)))
    target.multiply(target) shouldBe RealField(3)
  }
  it should "have root5" in {
    val target = Constants.root5
    target.isExact shouldBe true
    val value = target.normalize
    value should ===(RealField(math.sqrt(5)))
    target.multiply(target) shouldBe RealField(5)
  }
  it should "have G" in {
    val target = Constants.G
    target.isExact shouldBe false
    target should ===(FuzzyNumber(6.67430E-11))
    target.render shouldBe gDigits
  }
  it should "have gamma" in {
    val target = Constants.gamma
    target.isExact shouldBe false
    target should ===(FuzzyNumber(0.577215664901533))
    target.render shouldBe (gammaDigits.substring(0, 16) + "3≈") // #900: its fuzz is noise, so the shortest decimal within it, marked ≈; #874 had the same digits marked *, and before that sixteen
  }
  it should "have avagadro" in {
    val target = Constants.avagadro
    target.isExact shouldBe true
    target shouldBe RealField("6.0221407600E23")
    target.render shouldBe "602214076000000000000000"
    // NOTE GeneralNumber.specialize treats a Double as exact when its decimal form has at most two
    // places after the point. This one is whole, so the Double literal is exact too (#383).
    RealField(6.0221407600E23) shouldBe target
  }
  it should "have boltzmann" in {
    val target = Constants.boltzmann
    target.isExact shouldBe true
    target shouldBe RealField("1.38064900E-23")
    target.render shouldBe "1.380649E-23"
  }
  it should "have planck" in {
    val target = Constants.planck
    target.isExact shouldBe true
    // NOTE the quotes make the value exact, as Constants.planck is. GeneralNumber.specialize treats a
    // Double as exact only when its decimal form has at most two places after the point; this one
    // has 42, so the Double literal gives a fuzzy RealField, which shouldBe rejects. Avogadro's is
    // whole, which is why it needed no quotes (#383).
    target shouldBe RealField("6.6260701500E-34")
    RealField(6.6260701500E-34).isExact shouldBe false
    target.render shouldBe "6.62607015E-34"
  }
  it should "have c" in {
    val target: RealField = Constants.c
    target.isExact shouldBe true
    target.toInt shouldBe 299792458
    target.render shouldBe sC
  }
  it should "have mu" in {
    val target = Constants.mu
    target.isExact shouldBe false
    target shouldBe RealField("1836.15267343(11)")
    target.render shouldBe "1836.15267343(11)"
  }
  it should "show proton/electron ratio with appropriate precision" in {
    val n = FuzzyNumber.parse("1836.15267343(11)").get
    n.fuzz.foreach { f =>
      val v = n.toNominalDouble.getOrElse(0.0)
      f.normalize(v, relative = true).foreach { relFuzz =>
        val tolerance = relFuzz.wiggle()
        println(s"wiggle=$tolerance sigFigs=${FuzzyNumber.sigFigsForTolerance(tolerance)}")
      }
    }
    println(n.show)
    n.show should include("1836.15")
  }
  // NOTE a commented-out test named "have phi" was deleted here in #677. Nothing in it can be
  // said from `core`: `Constants` has no `phi`, and `Root`, `Field` and `materialize` all live in
  // modules above this one. Nor is anything lost. The golden ratio is `QuadraticSolution.phi` in
  // `algebra`, where `QuadraticSolutionSpec` checks its base, offset, coefficient, name, render
  // and arithmetic, and `Root.phi` in `expression`, where `AlgebraicSpec` checks its render,
  // approximation and materialized form. Its one unique assertion, `render shouldBe
  // "1.6180339887498950(12)"`, is stale: phi materializes to "(0.5 + \u221A1.25)" since #655, and
  // AlgebraicSpec asserts that form.
  it should "have alpha" in {
    val target = Constants.alpha
    target.isExact shouldBe false
    val alpha = for (number <- (target invert).asNumber; x <- number.toNominalDouble) yield x
    alpha.get shouldBe 137.0 +- 0.04
  }

  behavior of "toString"
  it should "work for G" in {
    val target = Constants.G
    target.toString shouldBe "FuzzyNumber(Left(Left(Some(6.6743E-11))),,Some(AbsoluteFuzz(1.5E-15,Gaussian)))"
    target.render shouldBe gDigits
  }
}
