package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.Rational.r
import com.phasmidsoftware.number.core.inner.{Euler, Fuzziness, Gaussian, NatLog, PureNumber, Radian, Rational, RelativeFuzz, SquareRoot, Value}
import com.phasmidsoftware.number.core.numerical.ComplexPolar.±
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.{negate, zeroR}
import com.phasmidsoftware.number.core.numerical.RealField.RealFieldIsOrdering
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class RealFieldSpec extends AnyFlatSpec with should.Matchers with FuzzyEquality {

//  implicit object ExpressionEquality extends Equality[Expression] {
//    def areEqual(a: Expression, b: Any): Boolean = b match {
//      case n: RealField => new ExpressionOps(a).compare(Literal(n)) == 0
//      case n: Expression => a.compare(n) == 0
//      case _ => false
//    }
//  }

  private val one = Constants.one
  private val bigOne = BigInt(1)
  private val doubleOne = 1.0

  behavior of "create"
  it should "yield Right(1)" in {
    val target = RealField(1)
    target should matchPattern { case RealField(FuzzyNumber(_, _, None)) => }
    target.x.nominalValue should matchPattern { case Right(_) => }
  }
  it should "yield Right(1, Radian)" in {
    val target: RealField = Constants.pi
    target should matchPattern { case RealField(FuzzyNumber(_, _, None)) => }
    target.x.nominalValue should matchPattern { case Right(_) => }
    target.x.rep shouldBe Radian
  }

  behavior of "toString"
  it should "yield 1" in {
    val target = RealField.apply(1)
    target.toString shouldBe "1"
  }
  it should "work for Pi" in {
    Constants.pi.toString shouldBe "\uD835\uDED1"
  }
  it should "work for E" in {
    Constants.e.toString shouldBe "\uD835\uDF00"
  }
  it should "work for E∧2" in {
    val target = Constants.e `power` RealField(2)
    target.toString shouldBe "\uD835\uDF00\u00B2"
  }
  it should "work for E∧3" in {
    val target = Constants.e `power` 3
    target.toString shouldBe "\uD835\uDF00\u00B3"
  }
  it should "work for E∧4" in {
    val target = Constants.e `power` 4
    target.toString shouldBe "\uD835\uDF00\u2074"
  }
  it should "work for E∧10" in {
    val target = Constants.e `power` 10
    target.toString shouldBe "\uD835\uDF00∧10"
  }

  behavior of "render"
  it should "work for square root E" in {
    val target = Constants.e.sqrt
    target.render shouldBe "±√\uD835\uDF00"
  }

  behavior of "toDouble"
  it should "yield 1" in {
    val target = RealField(1)
    target.toDouble shouldBe doubleOne
  }

  behavior of "apply"
  it should """work for "1"""" in {
    val target = RealField("1")
    target.x.nominalValue shouldBe Right(1)
  }
  it should """work for "𝛑" """ in {
    val target = RealField("\uD835\uDED1")
    target.isExact shouldBe true
    target shouldBe Constants.pi
  }
  it should "work for 1" in {
    val target = RealField(1)
    target.isExact shouldBe true
  }

  behavior of "asReal"

  it should "work for real" in {
    val x = Constants.one
    x.asReal shouldBe Some(Constants.one)
  }
  it should "work for number" in {
    val x = FuzzyNumber.one
    x.asReal shouldBe Some(Constants.one)
  }

  behavior of "plus"
  it should "add 1 and 2" in {
    val x = Constants.one
    val y = Constants.two
    (x `add` y) shouldBe RealField(3)
  }
  it should "add 1 to pi" in {
    val x1 = Constants.one
    val x2 = Constants.pi
    // NOTE the fuzz widened when a dyadic operation began to state its own rounding (#702).
    // It was "4.141592653589793*", i.e. a fuzz too fine to render: adding 1 to pi rounds, and
    // one unit roundoff of 4.14 is 4.6E-16.
    // NOTE it widened again at #750, from [38] to [68], and the cause is the SHAPE rather than
    // the arithmetic. Both terms here are double-precision noise -- pi's own 5.0E-16 and the
    // addition's own 4.6E-16, each about one ULP of the value it belongs to -- so Rule 1 is
    // exactly the rule they should meet, and it preserves the Box. Until #750 the gate was a
    // fixed 4.44E-16 whatever the value, so at 4.14 these missed it, went to the full
    // convolution and came back a Trapezoid; a Trapezoid states less of its half-width at one
    // sigma than a Box does, which is why the rendered figure was smaller.
    (x1 `add` x2).render shouldBe "4.141592653589793≈" // #900: noise is marked ≈; #874 had "4.14159265358979*", #591 "4.141592653589793*", and before that "4.14159265358979300[68]"
  }
  it should "add 1 to e" in {
    val x1 = Constants.one
    val x2 = Constants.e
    (x1 `add` x2) should ===(RealField(3.7182818284590450))
  }

  behavior of "minus"
  it should "negate 1" in {
    val x = Constants.one
    -x shouldBe RealField(-1)
  }

  behavior of "subtract"
  it should "subtract 1 from 2" in {
    val x = RealField(2)
    val y = one
    (x `add` -y) shouldBe Constants.one
  }

  behavior of "multiply"
  it should "multiply 1 and 2" in {
    val x = Constants.one
    val y = Constants.two
    (x `multiply` y) shouldBe RealField(2)
  }

  behavior of "invert"
  it should "invert 1" in {
    val x = Constants.one
    x.invert shouldBe x
  }

  behavior of "division"
  it should "divide 1 by 2" in {
    val x = Constants.one
    val y = Constants.two
    (x `divide` y) shouldBe RealField(FuzzyNumber(Rational.half))
  }

  behavior of "power"
  it should "work for squaring PureNumber" in {
    val target = Constants.two
    target.power(2) shouldBe RealField(4)
  }
  it should "work for squaring SquareRoot" in {
    val target = RealField(FuzzyNumber.root2)
    target.power(2).`isSame`(RealField(FuzzyNumber.two))
  }

  behavior of "sqrt"
  it should "work for easy ints" in {
//    val sqrt = RealField(1).sqrt
//    sqrt shouldBe ±(1)
    RealField(4).sqrt shouldBe ±(2)
    RealField(9).sqrt shouldBe ±(3)
  }

  behavior of "sin"
  it should "be zero for pi" in {
    val target = Constants.pi
    target.sin shouldBe Constants.zero
  }
  it should "work for 0" in {
    val target = RealField(zeroR)
    target.sin shouldBe Constants.zero
  }
  it should "work for Radian/2" in {
    val target = RealField(FuzzyNumber(Rational.half, Radian))
    val sin = target.sin
    sin shouldBe Constants.one
  }
  it should "work for Radian/6" in {
    val target = RealField(FuzzyNumber(Rational(6).invert, Radian))
    target.sin shouldBe RealField(FuzzyNumber(Rational(1, 2), PureNumber))
  }
  it should "work for Radian/3" in {
    val target = FuzzyNumber(Rational(1, 3), Radian)
    val sin = target.sin
    sin shouldBe FuzzyNumber(Rational(3, 4), SquareRoot)
  }
  it should "work for Radian/4" in {
    val target = FuzzyNumber(Rational(1, 4), Radian)
    val sin = target.sin
    sin shouldBe FuzzyNumber(Rational.half, SquareRoot)
  }
  it should "work for One" in {
    val target = FuzzyNumber.one
    val sin = target.sin
    sin should ===(FuzzyNumber("0.8414709848078965(21)"))
  }

  behavior of "cos"
  it should "be zero for pi" in {
    val target = FuzzyNumber.pi
    target.cos === FuzzyNumber(-1)
  }
  it should "work for 0" in {
    val target = FuzzyNumber(0, Radian)
    target.cos shouldBe FuzzyNumber(1)
  }
  it should "work for Pi/2" in {
    val target = FuzzyNumber(Rational.half, Radian)
    target.cos.isZero shouldBe true
  }
  it should "work for Pi/3" in {
    val target = FuzzyNumber.pi `doDivide` 3
    target.cos shouldBe FuzzyNumber(Rational(1, 2), PureNumber)
  }
  it should "work for Pi/6" in {
    val target = FuzzyNumber.pi `doDivide` 6
    target.cos should ===(FuzzyNumber(3).sqrt `doDivide` 2)
  }

  behavior of "tan"
  it should "be zero for 0" in {
    val target = FuzzyNumber(0, Radian)
    target.tan.isZero shouldBe true
  }
  it should "be zero for pi" in {
    val target = FuzzyNumber.pi
    target.tan.isZero shouldBe true
  }
  it should "work for Pi/2" in {
    val target = FuzzyNumber(Rational.half, Radian)
    target.tan.isInfinite shouldBe true
  }
  it should "work for Pi/3" in {
    val target = FuzzyNumber.pi `doDivide` 3
    target.tan shouldEqual FuzzyNumber(3).sqrt
  }
  it should "work for Pi/6" in {
    val target = FuzzyNumber.pi `doDivide` 6
    target.tan should ===(FuzzyNumber(3).sqrt.getInverse)
  }

  behavior of "atan"
  it should "be 0Pi for 0/1" in {
    val target = FuzzyNumber.one
    target.atan(FuzzyNumber.zero) shouldBe FuzzyNumber(0, Radian)
  }
  it should "be pi/4 for 1/1" in {
    val target = FuzzyNumber.one
    target.atan(FuzzyNumber.one) === (FuzzyNumber.pi `doDivide` 4)
  }
  it should "be 0Pi for 0/-1" in {
    val target = FuzzyNumber.negate(FuzzyNumber.one)
    target.atan(FuzzyNumber.zero) shouldBe FuzzyNumber(1, Radian)
  }
  it should "be Pi / 3 for root(3)" in {
    FuzzyNumber.one.atan(FuzzyNumber(Rational(3)).sqrt) shouldEqual FuzzyNumber(r"1/3", Radian)
  }
  it should "be 7 Pi / 6 for 1/-root(3)" in {
    val actual = negate(FuzzyNumber(Rational(3)).sqrt).atan(FuzzyNumber.one)
    val expected = FuzzyNumber(r"5/6", Radian)
    actual.isSame(expected) shouldBe true
  }
  it should "be 11 Pi / 6 for -1/2" in {
    FuzzyNumber(Rational(3)).sqrt.atan(negate(FuzzyNumber.one)) shouldEqual FuzzyNumber(r"-1/6", Radian)
  }

  behavior of "exp"
  it should "be E for 1" in {
    val target = Constants.one
    target.exp shouldBe RealField(FuzzyNumber.e)
  }
  it should "be 1 for 0" in {
    val target = Constants.zero
    target.exp shouldBe one
  }
  // NOTE this and "be 2 for E∧2" below were commented out because they wrote e×e as
  // `Expression(Constants.e) * Constants.e`, and `Expression` lives in a module above `core`
  // (#610). It does not need one: e² is `Number(2, NatLog)` here, which is the same exact value
  // and says it in the representation `core` already has (#677).
  it should "be e∧2 for 2" in {
    val target = RealField(FuzzyNumber.two)
    target.exp shouldBe RealField(FuzzyNumber(2, NatLog))
  }

  behavior of "ln"
  it should "be 1 for E" in {
    val target = RealField(FuzzyNumber.e)
    target.ln shouldBe one
  }
  it should "be 0 for 1" in {
    val target = Constants.one
    val log = target.ln
    log shouldBe Constants.zero
  }
  it should "be 2 for E∧2" in {
    val target = RealField(FuzzyNumber(2, NatLog))
    target.ln shouldBe RealField(FuzzyNumber.two)
  }

  // NOTE: Following are tests of Ordering[RealField]
  private val no: Ordering[RealField] = RealFieldIsOrdering

  behavior of "compare"
  it should "work for 1, 1" in {
    val x = one
    val y = one
    no.compare(x, y) shouldBe 0
  }
  it should "work for 1, 2" in {
    val x = one
    val y = RealField(2)
    no.compare(x, y) shouldBe -1
  }
  it should "work for 2, 1" in {
    val x = RealField(2)
    val y = one
    no.compare(x, y) shouldBe 1
  }

  // NOTE: Following are tests of Numeric[RealField]
  private val nn: Numeric[RealField] = summon[Numeric[RealField]]

  behavior of "Numeric toInt"
  it should "work for 1" in {
    val target = one
    nn.toInt(target) shouldBe 1
  }
  it should "work for BigInt 1" in {
    val target = RealField(FuzzyNumber(bigOne))
    nn.toInt(target) shouldBe 1
  }
  it should "work for 1.0" in {
    val target = RealField(doubleOne)
    nn.toInt(target) shouldBe 1
  }

  behavior of "Numeric toLong"
  it should "work for 1" in {
    val target = one
    nn.toLong(target) shouldBe 1L
  }
  it should "work for 1.0" in {
    val target = RealField(doubleOne)
    nn.toLong(target) shouldBe 1L
  }

  behavior of "Numeric toDouble"
  it should "work for 1" in {
    val target = one
    nn.toDouble(target) shouldBe 1.0
  }

  behavior of "Numeric plus"
  it should "work for 1" in {
    val target = one
    nn.plus(target, Constants.two) shouldBe RealField(3)
  }
  it should "work for 1.0" in {
    val target = RealField(doubleOne)
    nn.plus(target, Constants.one) shouldBe Constants.two
  }

  behavior of "Numeric minus"
  it should "work for 1" in {
    val target = one
    nn.minus(target, Constants.two) shouldBe RealField(FuzzyNumber.negOne)
  }
  it should "work for 1.0" in {
    val target = RealField(doubleOne)
    nn.minus(target, Constants.one) shouldBe Constants.zero
  }

  behavior of "Numeric fromInt"
  it should "work for -1" in {
    nn.fromInt(-1) shouldBe RealField(FuzzyNumber.negOne)
  }
  it should "work for 0" in {
    nn.fromInt(0) shouldBe Constants.zero
  }
  it should "work for 1" in {
    nn.fromInt(1) shouldBe Constants.one
  }

  behavior of "Numeric parseString"
  it should "work for -1" in {
    nn.parseString("-1") shouldBe Some(RealField(FuzzyNumber.negOne))
  }
  it should "work for 0" in {
    nn.parseString("0") shouldBe Some(Constants.zero)
  }
  it should "work for 1" in {
    nn.parseString("1") shouldBe Some(Constants.one)
  }
  it should "work for 6.67430(15)E-11" in {
    nn.parseString("6.67430(15)E-11") shouldBe Some(Constants.G)
  }

  // NOTE: Following are tests of Fractional[RealField]
  private val nf: Fractional[RealField] = summon[Fractional[RealField]]

  behavior of "RealField div"
  it should "work for 1/2" in {
    val target = one
    nf.div(target, Constants.two) shouldBe RealField(FuzzyNumber.half)
  }
  it should "work for 2/2" in {
    val target = Constants.two
    nf.div(target, Constants.two) shouldBe Constants.one
  }
  it should "work for 2/3" in {
    val target = Constants.two
    import Rational.RationalOps
    nf.div(target, RealField(3)) shouldBe RealField(FuzzyNumber(2 :/ 3))
  }

  behavior of "RealFieldOps"

  import RealField.RealFieldOps

  it should "work for 2 + RealField(3)" in {
    val x: RealField = 2 + RealField(3)
    x shouldBe RealField(5)
  }
  it should "work for 2 * RealField(3)" in {
    val x: RealField = 2 * RealField(3)
    x shouldBe RealField(6)
  }
  it should "work for 1 :/ 2" in {
    val x: RealField = 1 :/ 2
    x shouldBe RealField(FuzzyNumber(Rational.half))
  }

  behavior of "multiply"
  it should "work for pure numbers" in {
    RealField(FuzzyNumber.root2) `multiply` RealField(FuzzyNumber.root2) shouldBe Constants.two
    Constants.two `multiply` Constants.two shouldBe RealField(4)
  }

  behavior of "add Euler numbers (#883)"
  private def euler(r: Rational, f: Option[Fuzziness[Double]] = None) = RealField(FuzzyNumber(Value.fromRational(r), Euler, f))
  private def checkOnePlusIRoot3(sum: Field) = sum match {
    case ComplexCartesian(x, y) =>
      x.toNominalDouble.get shouldBe 1.0 +- 1E-12
      y.toNominalDouble.get shouldBe 1.7320508075688772 +- 1E-12
    case other =>
      fail(s"expected a Cartesian complex number, got $other")
  }
  it should "give a real sum where the sum is real" in {
    // DERIVED: Euler's identity, e∧iπ = -1
    euler(Rational.one).add(euler(Rational.one)) shouldBe RealField(-2)
  }
  it should "give a complex sum where it is not" in {
    val sum = euler(r"1/3").add(euler(r"1/3"))
    // DERIVED: 2 e∧iπ/3 = 1 + i√3; Wolfram: N[Sqrt[3], 17] = 1.7320508075688772
    checkOnePlusIRoot3(sum)
  }
  it should "give a complex sum for a fuzzy Euler number" in {
    val sum = euler(r"1/3", Some(RelativeFuzz(0.001, Gaussian))).add(euler(r"1/3"))
    checkOnePlusIRoot3(sum)
  }

  behavior of "infinite arithmetic (#956)"

  // Until #956 each of these was +∞, whatever the signs.
  it should "keep the sign of an infinite addend" in {
    Constants.negInfinity.add(RealField(FuzzyNumber(5))).signum shouldBe -1
    RealField(FuzzyNumber(5)).add(Constants.negInfinity).signum shouldBe -1
    Constants.infinity.add(RealField(FuzzyNumber(-5))).signum shouldBe 1
    Constants.negInfinity.add(Constants.negInfinity).signum shouldBe -1
    Constants.negInfinity.add(Constants.infinity) shouldBe Constants.NaN
  }

  it should "give an infinite product the sign of the product of the signs" in {
    Constants.negInfinity.multiply(RealField(FuzzyNumber(2))) shouldBe Constants.negInfinity
    Constants.infinity.multiply(RealField(FuzzyNumber(-2))) shouldBe Constants.negInfinity
    Constants.negInfinity.multiply(RealField(FuzzyNumber(-2))) shouldBe Constants.infinity
    Constants.infinity.multiply(RealField(FuzzyNumber(2))) shouldBe Constants.infinity
    // a fuzzy factor, as ln 2 is
    Constants.negInfinity.multiply(RealField(FuzzyNumber(0.6931471805599453))).signum shouldBe -1
  }

  it should "keep the sign of a negative Double infinity" in {
    FuzzyNumber(Double.NegativeInfinity).normalize.signum shouldBe -1
    FuzzyNumber(Double.PositiveInfinity).normalize.signum shouldBe 1
  }

  it should "give the log of zero the sign of the base's side of one" in {
    // DERIVED: ln 0 = -∞, so log_b 0 = -∞ / ln b, which is -∞ for b > 1 and +∞ for 0 < b < 1.
    FuzzyNumber(0).log(FuzzyNumber(2)).signum shouldBe -1
    FuzzyNumber(0).log(FuzzyNumber(2)).isInfinite shouldBe true
    FuzzyNumber(0).log(FuzzyNumber(Rational.half)).signum shouldBe 1
    FuzzyNumber(0).log(FuzzyNumber(Rational.half)).isInfinite shouldBe true
  }
}
