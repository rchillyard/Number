package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.inner.Rational.r
import com.phasmidsoftware.number.core.numerical.Complex.{ComplexHelper, convertToCartesian, convertToPolar}
import com.phasmidsoftware.number.core.numerical.Field.convertToNumber
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.{half, inverse, negate, one, pi, piBy2, root3, zeroR, √}
import org.scalactic.Equality
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class ComplexSpec extends AnyFlatSpec with should.Matchers {

  implicit object ComplexCartesianEquality extends Equality[ComplexCartesian] {
    def areEqual(a: ComplexCartesian, b: Any): Boolean = b match {
      case n: Complex => (a - n).isZero
      case _ => false
    }
  }

  implicit object ComplexPolarEquality extends Equality[ComplexPolar] {
    def areEqual(a: ComplexPolar, b: Any): Boolean = b match {
      case n: ComplexPolar => (a - n).isZero
      case _ => false
    }
  }

  behavior of "Complex"
  /**
    * (1,2)
    */
  private val c1_2 = ComplexCartesian(FuzzyNumber.one, FuzzyNumber.two)
  /**
    * 2
    */
  private val c2_0 = Complex(FuzzyNumber.two)
  /**
    * -1
    */
  private val p1_pi = ComplexPolar(FuzzyNumber.one, FuzzyNumber.pi)
  /**
    * 1
    */
  private val p1_0 = ComplexPolar(FuzzyNumber.one, FuzzyNumber.zeroR)
  /**
    * i
    */
  private val p1_pi_2 = ComplexPolar(FuzzyNumber.one, FuzzyNumber.piBy2)
  /**
    * e to the power of i
    */
  private val p1_1 = ComplexPolar(FuzzyNumber.one, FuzzyNumber(1, Radian, None))
  it should "real" in {
    c1_2.real shouldBe FuzzyNumber.one
    c2_0.real shouldBe FuzzyNumber.two
    p1_pi.real shouldBe FuzzyNumber.one
  }
  it should "imag" in {
    c1_2.imag shouldBe FuzzyNumber.two
    c2_0.imag shouldBe FuzzyNumber.zero
    p1_pi.imag shouldBe FuzzyNumber.pi
  }
  it should "isInfinite" in {
    p1_pi_2.divide(Constants.zero).isInfinite shouldBe true
    p1_pi.isInfinite shouldBe false
    c2_0.divide(Constants.one).isInfinite shouldBe false
    c1_2.isInfinite shouldBe false
  }
  it should "asNumber" in {
    c2_0.asNumber shouldBe Some(FuzzyNumber.two)
    c1_2.asNumber shouldBe None
    p1_pi_2.asNumber shouldBe Some(FuzzyNumber.i)
    ComplexCartesian(0, FuzzyNumber.two).asNumber shouldBe Some(FuzzyNumber(-4, SquareRoot))
  }
  it should "add1" in {
    val c3 = c1_2 `add` c2_0
    c3 should matchPattern { case ComplexCartesian(FuzzyNumber(Right(3), PureNumber, None), FuzzyNumber(Right(2), PureNumber, None)) => }
  }
  it should "add2" in {
    val c3 = p1_pi `add` c2_0
    c3 shouldBe ComplexCartesian(FuzzyNumber.one, FuzzyNumber.zero)
  }
  // NOTE this and "divide" below were commented out because they went through `Expression` and
  // `materialize`, which live in a module above `core` (the same casualty as `MillSpec`, #610).
  // `multiply` and `divide` are `BaseComplex`'s own members, taking a `Field`, so the arithmetic
  // they assert is sayable here directly — and it is the arithmetic, not the Expression wrapper,
  // that these are about (#677). Backticks because `-Werror` rejects alphanumeric infix.
  it should "multiply" in {
    val z1 = c1_2 `multiply` c2_0
    z1 shouldBe ComplexCartesian(FuzzyNumber.two, 4)
  }
  it should "unary_$minus" in {
    val z = -c1_2
    z shouldBe ComplexCartesian(FuzzyNumber.negOne, -2)
  }
  it should "divide" in {
    val z = ComplexCartesian(FuzzyNumber.two, 4)
    val z1 = z `divide` c2_0
    z1 shouldBe c1_2
    (z1 `multiply` c2_0) shouldBe z
  }
  it should "- Constants" in {
    -Constants.one shouldBe Constants.minusOne
  }
  it should "- Number" in {
    -FuzzyNumber.one shouldBe Constants.minusOne
  }
  it should "- ComplexPolar" in {
    val field = -ComplexPolar(one, FuzzyNumber.piBy2)
    field shouldBe ComplexPolar(one, negate(FuzzyNumber.piBy2))
  }
  it should "- ComplexCartesian" in {
    val field = -ComplexCartesian(one, FuzzyNumber.piBy2)
    field shouldBe ComplexCartesian(negate(one), negate(FuzzyNumber.piBy2))
  }

  behavior of "power"
  it should "c1_2∧1" in {
    val z: Field = c1_2 `power` 1
    z shouldBe c1_2
  }
  it should "c1_2∧2" in {
    val z: Field = c1_2 `power` 2
    z should matchPattern { case ComplexCartesian(FuzzyNumber(Right(-3), PureNumber, None), FuzzyNumber(Right(4), PureNumber, None)) => }
  }
  it should "c1_2∧0" in {
    val z = c1_2 `power` 0
    z shouldBe Constants.one
  }
  it should "c1_2∧-1" in {
    val z = c1_2 `power` -1
    z shouldBe ComplexCartesian(FuzzyNumber(r"1/5"), FuzzyNumber(r"-2/5"))
  }
  it should "c1_2∧1/2" in {
    //    val z: Field = convertToPolar(c1_2)
    val result: Complex = c1_2 `power` half
    // result should be 1.27201965 + i0.786151378
    result should matchPattern { case ComplexPolar(_, _, _) => }
    result match {
      case c@ComplexPolar(_, _, _) =>
        val modulus = c.modulus.scale(PureNumber).toNominalDouble.get
        modulus shouldBe 1.495348781221220 +- 1E-9
        c.theta.scale(PureNumber).toNominalDouble.get shouldBe 0.553574358897045 +- 1E-9
    }
    (result * result).isSame(c1_2) shouldBe true
  }
  it should "c2_0∧1/2" in {
    val result: Field = c2_0 `power` half
    result should matchPattern { case ComplexPolar(_, _, 2) => }
    val squaredResult = result * result
    squaredResult.isSame(c2_0) shouldBe true
  }
  it should "p1_pi_2∧1" in {
    val z: Field = p1_pi_2 `power` 1
    z shouldBe p1_pi_2
  }
  it should "p1_pi_2∧2" in {
    val z: Field = p1_pi_2 `power` 2
    z shouldBe p1_pi
  }
  it should "p1_pi_2∧0" in {
    val z = p1_pi_2 `power` 0
    z shouldBe Constants.one
  }
  it should "p1_pi_2∧-1" in {
    val z: Field = p1_pi_2 `power` -1
    (z * p1_pi_2).normalize shouldBe Constants.one
    val normalized = z.normalize
    normalized shouldBe p1_pi_2.conjugate
  }
  it should "p1_1∧-1/2" in {
    p1_1 `power` half shouldBe ComplexPolar(FuzzyNumber.one, FuzzyNumber.piBy2, 2)
  }
  it should "c2_0∧1/3" in {
    val cubeRootOfTwo = c2_0.power(FuzzyNumber(Rational(3).invert))
    cubeRootOfTwo shouldBe ComplexPolar(FuzzyNumber(2, CubeRoot), FuzzyNumber.zeroR, 3)
  }
  it should "e^i𝛑" in {
    val z = Constants.e.power(Constants.iPi)
    z shouldBe Constants.minusOne
  }

  behavior of "other"
  it should "modulus" in {
    c2_0.modulus shouldBe FuzzyNumber.two
    p1_pi.modulus shouldBe FuzzyNumber.one
  }
  it should "argument" in {
    c2_0.argument.isZero shouldBe true
    p1_pi.argument shouldBe FuzzyNumber.pi
  }
  it should "conjugate (1)" in {
    c2_0.conjugate shouldBe c2_0
    c1_2.conjugate shouldBe ComplexCartesian(1, -2)
    (p1_pi_2.conjugate `doAdd` p1_pi_2).modulus shouldBe FuzzyNumber.zero
  }
  it should "conjugate (2)" in {
    p1_pi.conjugate shouldBe ComplexPolar(one, negate(pi), 1)
  }
  it should "invert" in {
    val z = c1_2.invert
    z shouldBe ComplexCartesian(r"1/5", r"-2/5")
  }
  it should "numberProduct" in {
    ComplexCartesian(1, 1).numberProduct(FuzzyNumber.two) shouldBe ComplexCartesian(2, 2)
    FuzzyNumber.i.asComplex.numberProduct(FuzzyNumber.two) shouldBe ComplexCartesian(0, 2)
    val actual = FuzzyNumber.i.asComplex.numberProduct(FuzzyNumber.two).numberProduct(FuzzyNumber.half)
    actual.isSame(Constants.i) shouldBe true
    FuzzyNumber.i.asComplex.numberProduct(FuzzyNumber.i) shouldBe ComplexCartesian(-1, 0)
  }
  it should "convertToPolar" in {
    val expected: Complex = ComplexPolar(√(5), FuzzyNumber(0.35241638235, Radian))
    val actual: ComplexPolar = convertToPolar(c1_2).asInstanceOf[ComplexPolar]
    convertToCartesian(actual).isSame(c1_2) shouldBe true
    actual.isSame(c1_2) shouldBe true
    actual shouldEqual expected
  }
  it should "convertToPolar 2" in {
    val z: Complex = √(5).asComplex
    z shouldBe ComplexPolar(√(5), zeroR, 2)
    z.render shouldBe "±√5"
  }
  it should "convertToPolar 3" in {
    val c: ComplexCartesian = c2_0.asInstanceOf[ComplexCartesian]
    val z = Complex.convertToPolar(c)
    z shouldBe ComplexPolar(FuzzyNumber.two, zeroR, 1)
    z.render shouldBe "2"
  }
  it should "convertToPolar 4" in {
    val c = ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.two)
    val z = Complex.convertToPolar(c)
    z shouldBe ComplexPolar(FuzzyNumber.two, piBy2, 1)
    z.render shouldBe "2e∧i½\uD835\uDED1"
  }
  it should "check that math.atan really works 1" in {
    val tangent = 2.0
    val theta = math.atan2(tangent, 1)
    val result = math.tan(theta)
    result shouldBe tangent +- 1E-8
    // TODO understand why the math.atan method seems to be so imprecise (#381)
    theta * 3 shouldBe math.Pi +- 2E-1
  }
  it should "check that math.atan really works 2" in {
    val tangent: FuzzyNumber = root3
    val theta = one.atan(tangent)
    theta shouldBe FuzzyNumber(Left(Right(Rational(1, 3))), Radian, None)
    val z = theta.tan
    z shouldBe tangent
  }
  it should "check that math.atan really works 3" in {
    val tangent: FuzzyNumber = inverse(root3)
    val theta = one.atan(tangent)
    theta shouldBe FuzzyNumber(Left(Right(Rational(1, 6))), Radian, None)
    val z = theta.tan
    z shouldBe tangent
  }
  it should "check that math.atan really works for many fractions" in {
    for (i <- 0 to 10; j <- 0 to 10)
      if (i != 0 || j != 0) checkAtan2(i, j)
  }

  private def checkAtan2(opposite: Int, adjacent: Int): Unit = {
    val theta = math.atan2(opposite, adjacent)
    val result = math.tan(theta)
    val expected = opposite * 1.0 / adjacent
    // NOTE expected is +∞ exactly when adjacent is 0, since opposite is then positive (the caller
    // skips 0/0, and opposite is never negative). atan2 gives π/2 there, and since π/2 is not
    // exact as a Double, tan of it is large and finite, about 1.6E16, rather than infinite (#382).
    if (expected == Double.PositiveInfinity)
      result should be > 1E15: Unit
    else
      result shouldBe expected +- 1E-6: Unit
  }

  it should "convertToCartesian" in {
    convertToCartesian(p1_pi) shouldBe ComplexCartesian(-1, 0)
  }

  behavior of "render"
  it should "work for various Complex values" in {
    c2_0.render shouldBe "2"
    c1_2.render shouldBe "(1+i2)"
    p1_0.render shouldBe "1"
    p1_pi.render shouldBe "-1"
    p1_pi_2.render shouldBe "1e∧i\u00BD\uD835\uDED1"
  }
  it should "work for negative polar angle" in {
    val conjugate = p1_pi_2.conjugate
    conjugate.render shouldBe "1e∧-i\u00BD\uD835\uDED1"
  }
  it should "work for iPi" in {
    val target = Constants.iPi
    target.render shouldBe "i\uD835\uDED1"
  }
  it should "work for zero" in {
    p1_pi.add(Constants.one).render shouldBe "0"
  }
  it should "work for root 2 in c2_0∧1/2" in {
    val result: Field = c2_0 `power` half
    result.render shouldBe "±√2"
  }
  it should "render c2_0∧1/3" in {
    val cubeRootOfTwo = c2_0.power(FuzzyNumber(Rational(3).invert))
    cubeRootOfTwo.render shouldBe "{∛2, ±∛2e∧i⅔\uD835\uDED1}"
  }
  it should "render root2s" in {
    val target = Constants.root2s
    target.render shouldBe "±√2"
  }

  behavior of "Number.asComplex"
  it should "work" in {
    FuzzyNumber(2).asComplex shouldBe ComplexPolar(2, zeroR, 1)
  }

  behavior of "numberProduct"
  it should "work" in {
    ComplexCartesian(1, 0).numberProduct(FuzzyNumber.two) shouldBe c2_0
    ComplexCartesian(0, -2).numberProduct(FuzzyNumber.i) shouldBe c2_0
  }
  it should "work when i is scaled by two (prefix)" in {
    (FuzzyNumber.two `multiply` Constants.i).isSame(ComplexCartesian(0, 2)) shouldBe true
  }
  it should "work when i is scaled by two (postfix)" in {
    (FuzzyNumber.i.asComplex `multiply` Constants.two).isSame(ComplexCartesian(0, 2)) shouldBe true
  }

  behavior of "i"
  it should "render as √-1" in {
    val render = FuzzyNumber.i.render
    render shouldBe "i"
  }
  it should "render as √-4" in {
    val render = FuzzyNumber(-4, SquareRoot, None).render
    render shouldBe "i2"
  }
  it should "convertToNumber" in {
    convertToNumber(Constants.i) shouldBe FuzzyNumber.i
  }
  it should "scale(PureNumber)" in {
    FuzzyNumber.i.scale(PureNumber) shouldBe FuzzyNumber.NaN
  }
  it should "normalize i as itself" in {
    FuzzyNumber.i.normalize shouldBe Constants.i
  }
  it should "normalize 11i" in {
    import FuzzyNumber.NumberOps
    val actual = FuzzyNumber.i.multiply(RealField(11)).normalize
    val expected = 11.i
    actual.isSame(expected) shouldBe true
  }

  behavior of "C interpolator"
  it should "parse" in {
    C"1i0" should matchPattern { case ComplexCartesian(FuzzyNumber.one, FuzzyNumber.zero) => }
    C"1i1" should matchPattern { case ComplexCartesian(FuzzyNumber.one, FuzzyNumber.one) => }
    C"0i1" should matchPattern { case ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.one) => }
    C"1ipi" should matchPattern { case ComplexPolar(FuzzyNumber.one, FuzzyNumber.pi, 1) => }
    C"1i0.5pi" should matchPattern { case ComplexPolar(FuzzyNumber.one, FuzzyNumber.piBy2, 1) => }
    C"0ipi" should matchPattern { case ComplexPolar(FuzzyNumber.zero, FuzzyNumber.pi, 1) => }

    C"1+i0" should matchPattern { case ComplexCartesian(FuzzyNumber.one, FuzzyNumber.zero) => }
    C"1+i1" should matchPattern { case ComplexCartesian(FuzzyNumber.one, FuzzyNumber.one) => }
    C"0+i1" should matchPattern { case ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.one) => }
    C"1+ipi" should matchPattern { case ComplexPolar(FuzzyNumber.one, FuzzyNumber.pi, 1) => }
    C"1i0.5pi" should matchPattern { case ComplexPolar(FuzzyNumber.one, FuzzyNumber.piBy2, 1) => }
    C"0+ipi" should matchPattern { case ComplexPolar(FuzzyNumber.zero, FuzzyNumber.pi, 1) => }

    C"1-i0" should matchPattern { case ComplexCartesian(FuzzyNumber.one, FuzzyNumber.zero) => }
    C"1-i1" should matchPattern { case ComplexCartesian(FuzzyNumber.one, FuzzyNumber.negOne) => }
    C"1-i-1" should matchPattern { case ComplexCartesian(FuzzyNumber.one, FuzzyNumber.one) => }
    C"0-i1" should matchPattern { case ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.negOne) => }
    C"1-ipi" should matchPattern { case ComplexPolar(FuzzyNumber.one, FuzzyNumber.minusPi, 1) => }
//    C"1-i0.5pi" should matchPattern { case (ComplexPolar(Number.one, negate(Number.piBy2), 1)) => }
    C"0-ipi" should matchPattern { case ComplexPolar(FuzzyNumber.zero, FuzzyNumber.minusPi, 1) => }

  }

  behavior of "worksheet"
  it should "work" in {

    import com.phasmidsoftware.number.core.numerical.Complex.ComplexHelper
    import com.phasmidsoftware.number.core.numerical.FuzzyNumber.√

    C"1".render shouldBe "1"
    C"1i0".render shouldBe "1"
    C"1+i0".render shouldBe "1"
    C"1-i1".render shouldBe "(1-i1)"
    C"1i0pi".render shouldBe "1"
    C"1i0.5pi".render shouldBe "1e∧i½𝛑"
    C"1i0.5𝛑".render shouldBe "1e∧i½𝛑"

    (C"1+i0" + C"1-i1").render shouldBe "(2-i1)"

    // The following will be represented as "±√5", that's to say +- square root(5).
    √(5).asComplex.render shouldBe "±√5"
  }

  it should "evaluate an equation" in {
    val p = Rational(100)
    val q = Rational(10000)
    val c = ComplexCartesian(FuzzyNumber(-50), FuzzyNumber(7500).sqrt)
    val pTimesC = p * c
    println(pTimesC)
    val evaluation = c * c + pTimesC + q
    evaluation.isZero shouldBe true
  }
}
