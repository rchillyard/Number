/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.phasmidsoftware.number.core.inner.Rational.{bigTen, createExact, findRepeatingSequence, half, negZeroDouble, pi_5000, r, third, zero}
import org.scalatest.matchers.should
import org.scalatest.tagobjects.Slow
import org.scalatest.{PrivateMethodTester, flatspec}

import scala.language.postfixOps
import scala.util.{Failure, Success, Try}

/**
  * @author scalaprof
  */
class RationalSpec extends flatspec.AnyFlatSpec with should.Matchers with PrivateMethodTester {

  private val zeroSymbol = Symbol("zero")
  private val wholeSymbol = Symbol("whole")
  private val infinitySymbol = Symbol("infinite")
  private val unitySymbol = Symbol("unity")
  private val narrowSymbol = Symbol("narrow")
  private val normalizeSymbol = Symbol("normalize")
  private val compareSymbol = Symbol("compare")

  behavior of "new Rational(BigInt,Long)"
  it should "work for 0, 1" in {
    val r = new Rational(BigInt(0), 1L)
    r.isZero shouldBe true
    r shouldBe Rational(Rational.bigZero, 1)
  }
  it should "yield infinity for 1, 0" in {
    val r = new Rational(BigInt(1), 0L)
    r.isInfinite shouldBe true
  }
  it should "yield NaN for 0, 0" in {
    new Rational(BigInt(0), 0L).isNaN shouldBe true
  }
  it should "fail for 2, 2" in {
    a[IllegalArgumentException] should be thrownBy new Rational(BigInt(2), 2L)
  }
  it should "succeed for 0, -1" in {
    new Rational(BigInt(0), -1L).d shouldBe BigInt(-1)
  }
  it should "fail for 1, -1" in {
    a[IllegalArgumentException] should be thrownBy new Rational(BigInt(1), -1L)
  }

  behavior of "apply(BigInt,Long)"
  it should "work for 0, 1" in {
    Rational(BigInt(0), 1L) shouldBe Rational(Rational.bigZero, 1)
  }
  it should "succeed for 2, 2" in {
    Rational(BigInt(2), 2L) shouldBe Rational.one
  }
  it should "succeed for -1, -1" in {
    Rational(BigInt(-1), -1L) shouldBe Rational.one
  }
  it should "work for 355, 113" in {
    val a: BigInt = 355
    val b: Int = 113
    val r = Rational(a, b)
    RationalTesting.hasCorrectRatio(r, a, b) shouldBe true
  }
  it should "work for 355*2, 113*2" in {
    val a: BigInt = 355 * 2
    val b: Int = 113 * 2
    val r = Rational(a, b)
    RationalTesting.hasCorrectRatio(r, a, b) shouldBe true
  }
  it should "work for -355, -113" in {
    val a: BigInt = -355
    val b: Int = -113
    val r = Rational(a, b)
    RationalTesting.hasCorrectRatio(r, a, b) shouldBe true
  }
  it should "work for -355 (2)" in {
    val a: Rational = Rational(BigInt(355), negative = true)
    a shouldBe Rational(-355L)
  }

  behavior of "apply(Long,Long)"
  it should "work for 0, 1" in {
    Rational(0L, 1L) shouldBe Rational(Rational.bigZero, 1)
  }

  behavior of "apply(Long,Int)"
  it should "work for 0, 1" in {
    Rational(0L, 1) shouldBe Rational(Rational.bigZero, 1)
  }

  behavior of "apply(Int,Int)"
  it should "work for 0, 1" in {
    Rational(0, 1) shouldBe Rational(Rational.bigZero, 1)
  }
  it should "work for 0, 0" in {
    Rational(0, 0) shouldBe Rational.NaN
  }
  it should "work for 1, 0" in {
    val r = Rational(1, 0)
    r.isInfinite shouldBe true
    r shouldBe Rational.infinity
    r.render shouldBe "∞"
  }
  it should "work for -1, 0" in {
    val r = Rational(-1, 0)
    r.isInfinite shouldBe true
    r.render shouldBe "-∞"
  }
  it should "work for -1, -2" in {
    val r = Rational(-1, -2)
    r.isInfinite shouldBe false
    r shouldBe Rational.half
  }
  it should "work for -2624712818L, -1" in {
    val r = Rational(BigInt(-2624712818L), -1)
    r.signum shouldBe 1
  }
  it should "fail to convert to BigInt" in {
    val r = Rational(-1, 0)
    val z: Try[BigInt] = Rational.toBigInt(r)
    a[RationalException] should be thrownBy z.get
  }

  behavior of "apply(Long)"
  it should "work for Rational.bigZero" in {
    Rational(0L) shouldBe new Rational(Rational.bigZero, 1)
  }

  behavior of "apply(Int)"
  it should "work for 0" in {
    Rational(0)
  }

  behavior of "apply(Double)"
  it should "convert zero" in {
    val r = Rational(0)
    Rational.zero shouldBe r
  }
  it should "convert negative zero" in {
    val r = createExact(-0.0).get
    Rational.negZero shouldBe r
  }
  // NOTE these used to throw a NumberFormatException from outside the Try, because
  // BigDecimal.valueOf parses Double.toString(x) and so meets the string "Infinity" (#601).
  it should "fail, rather than throw, for positive infinity" in {
    createExact(Double.PositiveInfinity) should matchPattern { case Failure(_: ArithmeticException) => }
  }
  it should "fail, rather than throw, for negative infinity" in {
    createExact(Double.NegativeInfinity) should matchPattern { case Failure(_: ArithmeticException) => }
  }
  it should "fail, rather than throw, for NaN" in {
    createExact(Double.NaN) should matchPattern { case Failure(_: ArithmeticException) => }
  }
  it should "fail, rather than throw, for the reciprocal of a subnormal Double" in {
    // 2.41930892819058E-309 is the value ScalaCheck found; its reciprocal overflows.
    createExact(1.0 / 2.41930892819058E-309) should matchPattern { case Failure(_: ArithmeticException) => }
  }
  it should "convert Avagadro's number" in {
    val target = Rational("6.02214076E23")
    target shouldBe createExact(6.02214076E23).get // +- 1E9
  }
  it should "convert a very small number" in {
    val verySmall = createExact(-4.076956044934884E-134)
    createExact(-4.076956044934884E-134) shouldBe verySmall
  }
  it should "be zero for very very small number" in {
    val x = 1.111314801067662E-299
    val epsilon: Double = 1E-305
    val r = createExact(x).get
    r.toDouble shouldBe x +- epsilon
  }
  it should "be zero for very very very small number" in {
    val x = Double.MinPositiveValue
    val epsilon: Double = 1E-305
    val r = createExact(x).get
    r.toDouble shouldBe x +- epsilon
  }
  it should "convert 3.1416 correctly" in {
    val target = createExact(3.1416)
    target shouldBe Success(Rational(3927, 1250))
  }
  it should "convert 3.1416 the same as \"3.1416\"" in {
    val target = createExact(3.1416).get
    target shouldBe Rational("3.1416") // +- 1E-10
  }
  it should "pick up a float" in {
    val target = createExact(1.5f).get
    target shouldBe Rational(3, 2)
  }

  behavior of "apply(BigDecimal)"
  it should "convert 0.5 to Rational" in {
    Rational(BigDecimal.valueOf(0.5)) shouldBe Rational.half
  }
  it should "convert to Rational" in {
    // NOTE: this is rather artificial
    val pi = BigDecimal(math.Pi)
    val r = Rational(pi)
    r.toDouble shouldBe math.Pi
  }

  behavior of "isWhole"
  it should "be true for integers" in {
    Rational.zero.isWhole shouldBe true
    Rational.one.isWhole shouldBe true
    Rational.two.isWhole shouldBe true
  }
  it should "be false for reciprocals" in {
    Rational.zero.invert.isWhole shouldBe false
    Rational.one.invert.isWhole shouldBe true
    Rational.two.invert.isWhole shouldBe false
  }

  behavior of "isDecimal"
  it should "be true for 3.14" in {
    createExact(3.14).get.isDecimal shouldBe true
  }
  it should "be true for 223606797749979/200000000000000" in {
    val target = r"223606797749979/200000000000000"
    target.isDecimal shouldBe true
    target.renderLossless shouldBe "1.118033988749895"
    target.toString shouldBe "223606797749979/200000000000000"
  }
  // #742: it asked whether 2 OR 5 divides the denominator, not whether they are its only factors.
  it should "be false where the denominator has a factor other than 2 and 5 (#742)" in {
    Rational(1, 6).isDecimal shouldBe false
    Rational(1, 12).isDecimal shouldBe false
    Rational(1, 15).isDecimal shouldBe false
    Rational(7, 30).isDecimal shouldBe false
    Rational(1, 3).isDecimal shouldBe false
  }
  it should "be true where the denominator's only factors are 2 and 5 (#742)" in {
    Rational(7).isDecimal shouldBe true
    Rational(1, 8).isDecimal shouldBe true
    Rational(3, 40).isDecimal shouldBe true
    Rational(1, 3125).isDecimal shouldBe true
    Rational(-3, 40).isDecimal shouldBe true
    Rational(1, 3125).toBigDecimal shouldBe Some(BigDecimal("0.00032"))
  }
  it should "answer for a very large denominator without factorising it (#742)" in {
    val decimal = BigInt(2).pow(400) * BigInt(5).pow(300)
    Rational(Rational.bigOne, decimal).isDecimal shouldBe true
    Rational(Rational.bigOne, decimal * 3).isDecimal shouldBe false
    // A large prime denominator: 2^127 - 1 is a Mersenne prime.
    Rational(Rational.bigOne, BigInt(2).pow(127) - 1).isDecimal shouldBe false
  }
  it should "be false for infinity and NaN, and toBigDecimal is None for both (#742, #921)" in {
    Rational.infinity.isDecimal shouldBe false
    Rational.NaN.isDecimal shouldBe false
    Rational.infinity.toBigDecimal shouldBe None
    Rational.NaN.toBigDecimal shouldBe None
  }

  behavior of "toBigInt"
  it should "work for Long.MaxValue" in {
    val r = Rational(Long.MaxValue)
    r.toBigInt shouldBe BigInt(Long.MaxValue)
  }
  // NOTE the companion's toBigInt is public, as the instance method's scaladoc recommends it (#275).
  it should "return a Try from the companion's toBigInt" in {
    Rational.toBigInt(Rational(BigInt(Long.MaxValue) * 3)) shouldBe Success(BigInt(Long.MaxValue) * 3)
    Rational.toBigInt(Rational(-7)) shouldBe Success(BigInt(-7))
    Rational.toBigInt(half).isFailure shouldBe true
    Rational.toBigInt(Rational.infinity).isFailure shouldBe true
  }

  behavior of "maybeLong"
  it should "work for Long.MaxValue" in {
    val r = Rational(Long.MaxValue)
    r.maybeLong shouldBe Some(Long.MaxValue)
    Rational(BigInt(Long.MaxValue) + 1).maybeLong shouldBe None
  }

  behavior of "toBigDecimal"
  it should "work for pi" in {
    val pi = BigDecimal(Math.PI)
    val r = Rational(pi)
    r.toBigDecimal shouldBe Some(pi)
    r.toDouble shouldBe Math.PI +- 1E-15
  }

  behavior of "equals"
  it should "equate 0 and zero" in {
    Rational(0) shouldBe Rational.zero
    Rational.zero shouldBe zeroSymbol
  }
  it should "be whole" in {
    Rational.zero shouldBe wholeSymbol
  }
  it should "equal 0" in {
    Rational.zero.toInt shouldBe 0
  }
  it should "equal infinity when inverted" in {
    Rational.zero.invert shouldBe infinitySymbol
  }
  it should "equal BigDecimal.ZERO" in {
    Rational.zero.toBigDecimal shouldBe Some(BigDecimal(0))
  }
  it should "equal r when added to r" in {
    val r = Rational(22, 7) // we could choose anything here
    (Rational.zero + r) shouldBe r
  }
  it should "equal infinity when r-interpolator has 0 denominator" in {
    r"1/0" shouldBe infinitySymbol
  }
  it should "equal infinities" in {
    val r1 = zero.invert
    val r2 = Rational(0).invert
    r1 shouldBe r2
  }

  behavior of "+"
  it should "return 4 for 2+2" in {
    val r1 = Rational(2)
    val r2 = Rational(2)
    val r = r1 + r2
    r shouldBe Rational(4, 1)
  }
  it should "return result for 0+-236274181" in {
    val n1 = BigInt(0)
    val d1 = -1L
    val n2 = BigInt(-2362741811L)
    val d2 = 1L
    val r = Rational(n1, d1) + Rational(n2, d2)
    r shouldBe Rational(BigInt(-2362741811L), 1)
  }
  it should "add 0 to large number" in {
    val r1 = Rational(0)
    val r2 = Rational(BigInt("18050442446843353054"))
    val r = r1 + r2
    RationalTesting.hasCorrectRatio(r, BigInt("18050442446843353054"), 1L) shouldBe true
  }
  it should "add 0 to large number (2)" in {
    val r1 = Rational(0)
    val r2 = BigInt("18050442446843353054")
    val r = r1 + r2
    RationalTesting.hasCorrectRatio(r, BigInt("18050442446843353054"), 1L) shouldBe true
  }
  it should "add 1 to large number" in {
    val r1 = Rational(1)
    val r2 = Rational(BigInt("18050442446843353054"), 2)
    val r = r1 + r2
    RationalTesting.hasCorrectRatio(r, 2 + BigInt("18050442446843353054"), 2L) shouldBe true
  }
  it should "add large number to smaller one" in {
    val r1 = Rational(BigInt("-9223372036854775808"), 1)
    val r2 = Rational(BigInt("816512980"), -1)
    val r = r1 + r2
    RationalTesting.hasCorrectRatio(r, 816512980 - BigInt("-9223372036854775808"), -1) shouldBe true
  }

  behavior of "*"
  it should "return 4 for 2*2" in {
    val r1 = Rational(2)
    val r2 = Rational(2)
    val r = r1 * r2
    r shouldBe Rational(4, 1)
  }
  it should "return result for 0 * -236274181" in {
    val n1 = BigInt(0)
    val d1 = -1L
    val n2 = BigInt(-2362741811L)
    val d2 = 1L
    val r = Rational(n1, d1) * Rational(n2, d2)
    r shouldBe Rational.zero
  }
  it should "multiply 2 by large number" in {
    val r1 = Rational(2)
    val r2 = Rational(BigInt("18050442446843353054"), 2)
    val r = r1 * r2
    r shouldBe Rational(BigInt("18050442446843353054"))
  }
  it should "multiply large number by smaller one" in {
    val r1 = Rational(BigInt("-9223372036854775808"), 1)
    val r2 = Rational(BigInt("816512980"), -1)
    val r = r1 * r2
    r shouldBe Rational(BigInt("-9223372036854775808") * BigInt(-816512980L))
  }
  it should "multiply large number by short" in {
    val r1 = Rational(BigInt("-9223372036854775808"), 1)
    val r = r1 * 15.toShort
    r shouldBe Rational(BigInt(-9223372036854775808L) * BigInt(15))
  }

  behavior of "division"
  it should "work for 6 / 10 / 3" in {
    import Rational.RationalOps
    // NOTE the parentheses are needed because an operator's precedence is set by its first
    // character, and `:` binds more loosely than `/` (#378). Without them, `6 :/ 10 / 3` is
    // `6 :/ (10 / 3)`, where `10 / 3` is integer division: 6 :/ 3, which is 2.
    val r: Rational = (6 :/ 10) / 3
    r shouldBe Rational(5).invert
    (6 :/ 10 / 3) shouldBe Rational(2)
  }

  behavior of "-"
  it should "work for -1" in {
    val r = Rational(-1)
    -r shouldBe Rational.one
  }

  behavior of "negate"
  it should "work for -1" in {
    val r = Rational(-1)
    r.negate shouldBe Rational.one
  }

  behavior of "implicit conversion"
  it should "work for 0" in {
    val r: Rational = BigInt(0)
    r shouldBe Rational.zero
  }

  behavior of "1/2"
  it should "be OK" in {
    Rational.half * 2 shouldBe Rational.one
  }
  it should "equal half" in {
    Rational("1/2") shouldBe Rational.half
  }
  it should "be half of one" in {
    Rational.half * 2 shouldBe Rational.one
  }
  it should "be OK using r-interpolator" in {
    r"1/2" * 2 shouldBe Rational.one
  }
  it should "be OK using r-interpolator with variable" in {
    val denominator = 2
    r"1/$denominator" * denominator shouldBe Rational.one
  }

  behavior of "1"
  it should "be OK" in {
    Rational(1)
  }
  it should "be one" in {
    Rational(1) shouldBe Rational.one
  }
  it should "be positive" in {
    Rational.one.signum shouldBe 1
  }
  it should "be whole" in {
    Rational.one shouldBe wholeSymbol
  }
  it should "be unity" in {
    Rational.one shouldBe unitySymbol
  }
  it should "equal 1" in {
    Rational.one.toInt shouldBe 1
  }
  it should "not equal infinity when inverted" in {
    Rational.one.invert should not be infinitySymbol
  }
  it should "equal itself when inverted" in {
    Rational.one.invert shouldBe Rational.one
  }
  it should "equal BigDecimal.one" in {
    Rational.one.toBigDecimal shouldBe Some(BigDecimal(1))
  }
  it should "equal r when multiplied by r" in {
    val r = Rational(22, 7) // we could choose anything here
    (Rational.one * r) shouldBe r
  }
  it should "be -1 when negated" in {
    val r = Rational.one
    -r shouldBe (Rational.one * -1)
    r.signum shouldBe 1
  }

  behavior of "power"
  it should "work for Int power" in {
    val ten = Rational.ten
    ten.power(2) shouldBe Rational(100)
    ten.power(10) shouldBe Rational(10000000000L)
    ten.power(0) shouldBe Rational.one
    ten.power(-1) shouldBe ten.invert
  }
  it should "work for Rational power (1)" in {
    val ten = Rational.ten
    ten.power(Rational(2)) shouldBe Success(Rational(100))
    ten.power(Rational(10)) shouldBe Success(Rational(10000000000L))
    ten.power(Rational.zero) shouldBe Success(Rational.one)
    ten.power(Rational(-1)) shouldBe Success(ten.invert)
  }
  it should "work for Rational power (2)" in {
    val target = Rational(9, 16)
    target.power(Rational.two) shouldBe Success(Rational(81, 256))
    target.power(Rational.half).flatMap(r => r.power(Rational.two)) shouldBe Success(target)
    target.power(Rational(-1)) shouldBe Success(target.invert)
  }
  it should "work for Rational power (3)" in {
    val target = Rational(8, 27)
    target.power(Rational(2, 3)) shouldBe Success(Rational(4, 9))
  }
  it should "work for Rational ∧ (4)" in {
    val target = Rational(8, 27)
    target ∧ Rational(2, 3) shouldBe Success(Rational(4, 9))
  }
  it should "get the correct precedence for ∧" in {
    val q = Rational(-1)
    val p = Rational(-1)
    (2 * q) - p ∧ 2 shouldBe Rational(-3)
    q ∧ 2 - 1 shouldBe zero
  }
  it should "work for Rational power (5)" in {
    val target = Rational.one
    target.power(Rational(2, 3)) shouldBe Success(Rational.one)
  }
  it should "fail for non-exact powers" in {
    val target = Rational(7, 28)
    target.power(Rational(2, 3)) match {
      case Failure(x) => x.getLocalizedMessage shouldBe "power(2/3): cannot calculate result exactly"
      case _ => fail("this power should fail")
    }
  }
  it should "apply" in {
    val half = Rational(2, 4)
    half.n shouldBe 1
    half.d shouldBe 2
  }

  behavior of "power"
  it should "power 1" in {
    Rational.one `power` 0 shouldBe Rational.one
    Rational.two `power` 0 shouldBe Rational.one
    val r: Rational = 1L
    r `power` 0 shouldBe Rational.one
  }
  it should "power 2" in {
    Rational.one `power` 1 shouldBe Rational.one
    Rational.two `power` 1 shouldBe Rational.two
    val r: Rational = BigInt(1)
    r `power` 1 shouldBe Rational.one
  }
  it should "power 3" in {
    val r = Rational(4)
    val p = r"3/2"
    val xy = r `power` p
    xy.isSuccess shouldBe true
    val x = xy.get
    x shouldBe Rational(8, 1)
    x `power` p.invert shouldBe Success(r)
  }
  it should "power 4" in {
    val r = Rational.one
    val p = r"3/2"
    val xo = r `power` p
    xo.isSuccess shouldBe true
    val x = xo.get
    x shouldBe Rational.one
  }
  it should "fail with bad power" in {
    val r = Rational(3)
    val p = r"3/2"
    val x = r `power` p
    x.isSuccess shouldBe false
  }

  behavior of "root"
  it should "root 0" in {
    Rational.one.root(0) shouldBe Some(Rational.one)
    Rational.two.root(0) shouldBe None
  }
  it should "root 1" in {
    Rational.one.root(1) shouldBe Some(Rational.one)
    Rational.two.root(1) shouldBe Some(Rational.two)
  }
  it should "root 2" in {
    Rational.one.root(2) shouldBe Some(Rational.one)
    Rational(4).root(2) shouldBe Some(Rational.two)
    Rational.two.root(2) shouldBe None
  }
  it should "root -2" in {
    Rational.one.root(-2) shouldBe Some(Rational.one)
    Rational(4).root(-2) shouldBe None
    Rational.two.root(-2) shouldBe None
  }

  behavior of "exponent"
  it should "work for 2" in {
    val hundred = Rational.exponent(2)
    hundred shouldBe Rational(100)
  }
  it should "work for Avagadro" in {
    val r = createExact(6.02214076).get
    val avagadro = r.applyExponent(23)
    avagadro shouldBe Rational("6.02214076E23")
  }

  behavior of "10"
  it should "be OK" in {
    Rational(10)
  }
  it should "be ten" in {
    Rational(10) shouldBe Rational.ten
  }
  it should "be whole" in {
    Rational.ten shouldBe wholeSymbol
  }
  it should "not be zero" in {
    Rational.ten should not be zeroSymbol
  }
  it should "equal 10" in {
    Rational.ten.toInt shouldBe 10
  }
  it should "equal 5*2" in {
    (Rational.ten / 2) shouldBe Rational(5)
  }
  it should "equal 10*1" in {
    (Rational.ten / 10) shouldBe Rational.one
  }
  it should "equal BigDecimal(10)" in {
    Rational.ten.toBigDecimal shouldBe Some(BigDecimal(10))
  }
  it should "equal a million (ten raised to 6th power)" in {
    (Rational.ten ∧ 6) shouldBe Rational(1000000)
  }

  behavior of "2/3"
  it should "be OK" in {
    Rational(2, 3)
  }
  it should "equal -1/3 when added to -1" in {
    Rational(2, 3) - Rational.one shouldBe Rational(-1, 3)
  }
  it should "be less than 1" in {
    Rational(2, 3).compare(Rational.one) shouldBe -1
  }
  it should "not be whole" in {
    Rational(2, 3) should not be wholeSymbol
  }
  it should "equal 2 when multiplied by 3" in {
    (Rational(2, 3) * 3).toInt shouldBe 2
  }
  it should "equal 3/2 when inverted" in {
    Rational(2, 3).invert shouldBe Rational(3, 2)
  }
  it should "equal 5/3 when added to 1" in {
    (Rational.one + Rational(2, 3)) shouldBe Rational(5, 3)
  }
  it should "equal 4/9 when multiplied by itself" in {
    val r = Rational(2, 3)
    (r * r) shouldBe Rational(4, 9)
  }
  it should "equal 4/9 when squared using ∧" in {
    (Rational(2, 3) ∧ 2) shouldBe Rational(4, 9)
  }
  it should "barf when toInt invoked" in {
    an[RationalException] should be thrownBy Rational(2, 3).toInt
  }
  it should "barf when Rational.toInt invoked" in {
    an[RationalException] should be thrownBy Rational.toInt(Rational(2, 3)).get
    val thrown = the[Exception] thrownBy Rational(2, 3).toInt
    thrown.getMessage should equal("2/3 is not whole")
  }

  behavior of "2/4"
  it should "not be OK" in {
    val thrown = the[IllegalArgumentException] thrownBy new Rational(2, 4)
    thrown.getMessage should equal("requirement failed: Rational(2,4): arguments have common factor: 2")
  }
  it should "not OK via apply" in {
    Rational(2, 4) shouldBe Rational.half
  }

  behavior of "Floating Point Problem"
  it should "be OK" in {
    val x = Rational(1, 10) + Rational(2, 10)
    val y = x * 10 / 3
    y shouldBe unitySymbol
  }

  behavior of "toString"
  it should "be decimal when exact" in {
    val r = Rational(1, 2)
    r.toString shouldBe "½"
  }
  it should "be recurring when exact: 2/3" in {
    val r = Rational(2, 3)
    r.toString shouldBe "2/3"
  }
  it should "be decimal when not exact: pi" in {
    val pi = Rational(BigDecimal(math.Pi))
    pi.toString shouldBe "3141592653589793/1000000000000000"
  }
  it should "work for NaN" in {
    // NOTE this was "0/0", and negative infinity was "-1/0", while positive infinity was "∞" (#765).
    Rational.NaN.toString shouldBe "NaN"
  }
  it should "work for Infinity" in {
    Rational.infinity.toString shouldBe "∞"
  }
  it should "work for negative Infinity" in {
    Rational.infinity.negate.toString shouldBe "-∞"
  }
  // NOTE this is the diagnostic for Issue #70
  it should "work for gamma" in {
    val n = BigInt("57721566490153286060651209008240243104215933593992")
    val d = bigTen.pow(50)
    val r = Rational(n, d)
    r.toString shouldBe "7215195811269160757581401126030030388026991699249/12500000000000000000000000000000000000000000000000"
  }
  it should "work for various prime denominators" in {
    import Rational.*

    (3 :/ 4 toString) shouldBe "3/4"
    (4 :/ 5 toString) shouldBe "4/5"
    (6 :/ 7 toString) shouldBe "6/7"
    (10 :/ 11 toString) shouldBe "10/11"
    (12 :/ 13 toString) shouldBe "12/13"
    (16 :/ 17 toString) shouldBe "16/17"
    (7918 :/ 7919 toString) shouldBe "7918/7919"
  }

  behavior of "render"
  it should "be decimal when exact" in {
    val r = Rational(1, 2)
    r.render shouldBe "\u00BD"
  }
  it should "be a fraction when it repeats and n/d is short: 5/3 (#1024)" in {
    val r = Rational(5, 3)
    r.render shouldBe "5/3"
    // NOTE the Decimal style, the default until #1024, writes the repeating decimal.
    r.renderLossless(RationalStyle.Decimal, vulgar = true, 10) shouldBe "1.<6>"
  }
  it should "be decimal when not exact: pi" in { //fixed
    val pi = Rational(BigDecimal(math.Pi))

    //pi.isExactDouble shouldBe true
    pi.render shouldBe "3.141592653589793"
  }
  it should "work for NaN" in {
    Rational.NaN.render shouldBe "NaN"
  }
  it should "work for Infinity" in {
    Rational.infinity.render shouldBe "∞"
  }
  it should "work for negative Infinity" in {
    Rational.infinity.negate.render shouldBe "-∞"
  }
// NOTE this is the diagnostic for Issue #70
  // NOTE the ASIDE that stood here asked "why doesn't this end in a 2?" and then asserted the
  // value that had lost it. It does end in a 2, and #689 is the answer to the question: the
  // numerator has 49 digits, Scala's BigDecimal division inherits its MathContext from the left
  // operand, and the 50th place was rounded away.
  it should "work for gamma" in {
    val n = BigInt("57721566490153286060651209008240243104215933593992")
    val d = bigTen.pow(50)
    val r = Rational(n, d)
    // Wolfram: RealDigits[57721566490153286060651209008240243104215933593992/10^50]
    // gives 50 digits, the last of them 2.
    r.render shouldBe "0.57721566490153286060651209008240243104215933593992"
  }

  // NOTE the digit that was lost above happened to be a 2, so losing it looked like truncation.
  // It is not: the division ROUNDS, so a dropped 8 carries into the last place shown and puts a
  // digit there that appears nowhere in the value -- from a method whose contract is exactness.
  it should "not round the last place of a long exact expansion (#689)" in {
    val r = Rational(BigInt("12500000000000000000000000000000000000000000000008"), bigTen.pow(50))
    // Wolfram: the reduced numerator is 1562500000000000000000000000000000000000000000001,
    // 49 digits, so the exact 50-place expansion needs one more digit than the old code allowed.
    r.render shouldBe "0.12500000000000000000000000000000000000000000000008"
    r.render should not be "0.1250000000000000000000000000000000000000000000001"
  }

  it should "give None from toBigDecimal where the expansion does not terminate (#689)" in {
    // NOTE isDecimal said true for a sixth, because 2 divides 6, and the exact division refused it
    // instead. Since #742 isDecimal refuses it first. The old code returned a rounded 34-digit value.
    Rational(1, 6).isDecimal shouldBe false
    Rational(1, 6).toBigDecimal shouldBe None
    Rational(1, 3).toBigDecimal shouldBe None
    Rational(1, 8).toBigDecimal shouldBe Some(BigDecimal("0.125"))
  }

  behavior of "renderToPlaces"
  it should "state as many places as asked for, beyond what a Double holds" in {
    val gamma = Rational(BigInt("57721566490153286060651209008240243104215933593992"), bigTen.pow(50))
    gamma.renderToPlaces(50) shouldBe Some("0.57721566490153286060651209008240243104215933593992")
    // Wolfram: Round[N[EulerGamma, 50], 10^-20] = 0.57721566490153286061. Digit 21 is a 6, so the
    // 20th place rounds up from 0 to 1, which is why this is not just the first 20 digits.
    gamma.renderToPlaces(20) shouldBe Some("0.57721566490153286061")
    gamma.renderToPlaces(0) shouldBe Some("1")
    gamma.renderToPlaces(-1) shouldBe None
  }
  it should "round rather than fail where the expansion does not terminate" in {
    Rational(1, 3).renderToPlaces(10) shouldBe Some("0.3333333333")
    Rational(2, 3).renderToPlaces(10) shouldBe Some("0.6666666667")
  }
  it should "decline a non-finite Rational" in {
    Rational.infinity.renderToPlaces(5) shouldBe None
    Rational.NaN.renderToPlaces(5) shouldBe None
  }
  it should "work for various prime denominators" in {
    import Rational.*

    (3 :/ 4 render) shouldBe "¾"
    (4 :/ 5 render) shouldBe "⅘"
    // NOTE a repeating value whose n/d is at most number.render.fraction-width (10) is n/d (#1024).
    (6 :/ 7 render) shouldBe "6/7"
    (10 :/ 11 render) shouldBe "10/11"
    (12 :/ 13 render) shouldBe "12/13"
    (16 :/ 17 render) shouldBe "16/17"
    (7918 :/ 7919 render) shouldBe "7918/7919"
    // NOTE in the Decimal style a period of 16 is longer than number.render.longest-period (10), so n/d (#927).
    def decimal(r: Rational) = r.renderLossless(RationalStyle.Decimal, vulgar = true, 10)
    decimal(6 :/ 7) shouldBe "0.<857142>"
    decimal(10 :/ 11) shouldBe "0.<90>"
    decimal(12 :/ 13) shouldBe "0.<923076>"
    decimal(16 :/ 17) shouldBe "16/17"
  }
  it should "work for various composite denominators" in {
    import Rational.*

    (2 :/ 7 render) shouldBe "2/7"
    (1 :/ 14 render) shouldBe "1/14"
    (2 :/ 7).renderLossless(RationalStyle.Decimal, vulgar = true, 10) shouldBe "0.<285714>"
    (1 :/ 14).renderLossless(RationalStyle.Decimal, vulgar = true, 10) shouldBe "0.0<714285>"
  }

  behavior of "findRepeatingSequence"
  it should "fail for 4/5" in {
    findRepeatingSequence(4, 5) shouldBe Failure(RationalException("Rational.findRepeatingSequence: 4/5 terminates, so it has no repeating sequence"))
  }
  it should "fail for every terminating expansion" in {
    findRepeatingSequence(1, 80) should matchPattern { case Failure(RationalException(_)) => }
    findRepeatingSequence(6, 3) should matchPattern { case Failure(RationalException(_)) => }
    findRepeatingSequence(0, 7) should matchPattern { case Failure(RationalException(_)) => }
  }
  it should "work when denominator is prime" in {
    val r = Rational(17).invert
    val sequence = findRepeatingSequence(r.n, r.d)
    sequence shouldBe Success("0.<0588235294117647>")
  }
  it should "work when numerator and denominator are prime 1" in {
    val r = Rational(2, 17)
    val sequence = findRepeatingSequence(r.n, r.d)
    sequence shouldBe Success("0.<1176470588235294>")
  }
  it should "work when numerator and denominator are prime 2" in {
    val r = Rational(23, 17)
    val sequence = findRepeatingSequence(r.n, r.d)
    sequence shouldBe Success("1.<3529411764705882>")
  }
  it should "work when denominator is composite 1" in {
    val r = Rational(1, 85) // 5 * 17
    val sequence = findRepeatingSequence(r.n, r.d)
    sequence shouldBe Success("0.0<1176470588235294>")
  }
  it should "work when denominator is composite 2" in {
    val sequence = findRepeatingSequence(1, 119) // 7 * 17
    sequence shouldBe Success("0.<008403361344537815126050420168067226890756302521>")
  }
  it should "put the pre-period before the brackets" in {
    findRepeatingSequence(1, 6) shouldBe Success("0.1<6>")
    findRepeatingSequence(1, 12) shouldBe Success("0.08<3>")
    findRepeatingSequence(1, 14) shouldBe Success("0.0<714285>")
    findRepeatingSequence(7, 1500) shouldBe Success("0.004<6>") // 1500 = 2² · 3 · 5³: pre-period 3; Wolfram: RealDigits[7/1500]
  }
  it should "reduce a fraction that is not in lowest terms" in {
    findRepeatingSequence(2, 12) shouldBe Success("0.1<6>")
  }
  it should "carry the sign" in {
    findRepeatingSequence(-1, 3) shouldBe Success("-0.<3>")
    findRepeatingSequence(22, -7) shouldBe Success("-3.<142857>")
    findRepeatingSequence(-1, -3) shouldBe Success("0.<3>")
  }
  // NOTE until #765 this was "fail for a zero denominator", which held for all three cases below.
  it should "render an infinity as such (#765)" in {
    findRepeatingSequence(1, 0) shouldBe Success("∞")
    findRepeatingSequence(-1, 0) shouldBe Success("-∞")
    findRepeatingSequence(7, 0) shouldBe Success("∞")
    Rational.infinity.findRepeatingSequence shouldBe Success("∞")
    Rational.infinity.negate.findRepeatingSequence shouldBe Success("-∞")
  }
  it should "not look for a repeating sequence in NaN (#765)" in {
    val nan = Failure(RationalException("Rational.findRepeatingSequence: 0/0 is NaN, so it has no decimal expansion"))
    findRepeatingSequence(0, 0) shouldBe nan
    Rational.NaN.findRepeatingSequence shouldBe nan
  }

  // Periods are the multiplicative order of 10 modulo the denominator. Wolfram:
  // MultiplicativeOrder[10, d]; each of these failed until #733.
  private def period(w: String): Int = w.substring(w.indexOf('<') + 1, w.indexOf('>')).length
  private val derivedPeriods: Seq[(Int, Int)] = Seq(9999 -> 4, 121 -> 22, 49 -> 42, 257 -> 256)
  for ((d, p) <- derivedPeriods)
    it should s"find the period of 1/$d, which is $p digits" in {
      val w = findRepeatingSequence(1, d).get
      w should startWith("0.<")
      period(w) shouldBe p
      Rational.parse(w) shouldBe Success(Rational(1, d))
    }
  it should "give 1/9999 as 0.<0001>" in {
    findRepeatingSequence(1, 9999) shouldBe Success("0.<0001>")
  }
  it should "find a period as long as the cap" in {
    // Wolfram: MultiplicativeOrder[10, 24001] is 1000, exactly the cap; 1/1999 has 999 and 1/2003 has 1001.
    period(findRepeatingSequence(1, 24001).get) shouldBe 1000
    period(findRepeatingSequence(1, 1999).get) shouldBe 999
  }
  it should "report a period longer than the cap as such" in {
    // Wolfram: MultiplicativeOrder[10, 2003] is 1001 and MultiplicativeOrder[10, 999983] is 999982.
    findRepeatingSequence(1, 2003) shouldBe Failure(RationalException("Rational.findRepeatingSequence: the period of 1/2003 is longer than 1000 digits"))
    findRepeatingSequence(1, 999983) shouldBe Failure(RationalException("Rational.findRepeatingSequence: the period of 1/999983 is longer than 1000 digits"))
  }
  it should "work for a denominator outside Int" in {
    // 10⁻²⁰ · 1/3 has a pre-period of 20 digits.
    findRepeatingSequence(1, BigInt(3) * BigInt(10).pow(20)) shouldBe Success("0.00000000000000000000<3>")
  }

  behavior of "renderApproximate"
  it should "work with one parameter (1)" in {
    Rational.one.renderApproximate(5) shouldBe "1    "
    Rational.one.negate.renderApproximate(5) shouldBe "-1   "
    Rational("0.11").renderApproximate(5) shouldBe "0.11 "
  }
  it should "fail with one parameter" in {
    a[RationalException] should be thrownBy pi_5000.renderApproximate(1)
  }
  it should "work with two parameters (1)" in {
    Rational.one.renderApproximate(5, Some(0)) shouldBe "    1"
    Rational.one.negate.renderApproximate(5, Some(0)) shouldBe "   -1"
    Rational("0.1").renderApproximate(5, Some(2)) shouldBe " 0.10"
  }
  it should "fail with two parameters" in {
    a[RationalException] should be thrownBy pi_5000.renderApproximate(1, Some(5))
  }
  // NOTE: the next two are salvaged from core/src/it/.../inner/RationalFuncSpec, which was never
  // compiled or run (#639). They are the only place where `renderApproximate` is exercised on a
  // rational that is genuinely long: everything above renders `one` or `0.11`, and uses pi_5000
  // only to assert that it throws.
  //
  // NOTE the deleted file carried "the following works but is very slow" over each of them and
  // tagged both Slow. Measured on the current code, each runs in **under a millisecond**. They
  // are not tagged here, because the tag would be describing 2025.
  it should "work with one parameter (pi)" in {
    pi_5000.renderApproximate(2) shouldBe " 3"
    pi_5000.renderApproximate(3) shouldBe "3.1"
    pi_5000.renderApproximate(4) shouldBe "3.14"
    pi_5000.renderApproximate(5) shouldBe "3.142"
    pi_5000.renderApproximate(6) shouldBe "3.1416"
    pi_5000.renderApproximate(7) shouldBe "3.14159"
    pi_5000.renderApproximate(8) shouldBe "3.141593"
    pi_5000.renderApproximate(9) shouldBe "3.1415927"
    pi_5000.renderApproximate(10) shouldBe "3.14159265"
  }
  it should "work with two parameters (pi)" in {
    pi_5000.renderApproximate(2, Some(0)) shouldBe " 3"
    pi_5000.renderApproximate(3, Some(1)) shouldBe "3.1"
    pi_5000.renderApproximate(4, Some(2)) shouldBe "3.14"
    pi_5000.renderApproximate(5, Some(2)) shouldBe " 3.14"
    pi_5000.renderApproximate(6, Some(2)) shouldBe "  3.14"
    pi_5000.renderApproximate(7, Some(2)) shouldBe "   3.14"
    pi_5000.renderApproximate(8, Some(2)) shouldBe "    3.14"
    pi_5000.renderApproximate(9, Some(2)) shouldBe "     3.14"
    pi_5000.renderApproximate(10, Some(2)) shouldBe "      3.14"
  }

  behavior of "renderAsPercent"
  it should "work" in {
    Rational.one.renderAsPercent(2) shouldBe "100.00%"
    Rational("1/10").renderAsPercent(2) shouldBe " 10.00%"
    Rational("1/3").renderAsPercent(2) shouldBe " 33.33%"
  }

  behavior of "Rational(String)"
  it should "work for 0.1" in {
    val r = Rational("0.1")
    r shouldBe Rational(1, 10)
  }
  it should "work for 1.0e6" in {
    val r = Rational("1.0e6")
    r shouldBe Rational(10).power(6)
  }
  it should "convert Avagadro's number" in {
    val r = Rational("6.02214076E23")
    r.toBigInt shouldBe BigInt("602214076000000000000000")
  }

  behavior of "parse(String)"
  it should "work for 0.1" in {
    val r = Rational.parse("0.1")
    r shouldBe Success(Rational(1, 10))
  }
  it should "work for 1." in {
    val r = Rational.parse("1.")
    r shouldBe Success(Rational(1))
  }
  it should "work for 1.0e6" in {
    val r = Rational.parse("1.0e6")
    r shouldBe Success(Rational(10).power(6))
  }
  it should "work for 15699511928844194920/4294967295" in {
    val r = Rational.parse("15699511928844194920/4294967295")
    r should matchPattern { case Success(Rational(_, _)) => }
  }
  it should "work for 15699511928844194920" in {
    val r = Rational.parse("15699511928844194920")
    r should matchPattern { case Success(Rational(b, Rational.bigOne)) if b == BigInt("15699511928844194920") => }
  }
  it should "work for -15699511928844194920/4294967295" in {
    val r = Rational.parse("-15699511928844194920/4294967295")
    r should matchPattern { case Success(Rational(_, _)) => }
  }
  it should "work for -15699511928844194920/-4294967295" in {
    val r = Rational.parse("-15699511928844194920/-4294967295")
    r should matchPattern { case Success(Rational(_, _)) => }
  }
  it should "fail for x" in {
    val r = Rational.parse("x")
    r should matchPattern { case Failure(_) => }
  }

  behavior of "edu/neu/coe/csye7200/sorting"
  it should "work" in {
    val r = List(Rational(1, 2), Rational(2, 3), Rational(1, 3))
    val x = r.sorted
    x.head shouldBe Rational(1, 3)
    x.tail.head shouldBe Rational(1, 2)
    x.tail.tail.head shouldBe Rational(2, 3)
  }

  behavior of "r-interpolator"
  it should "work for -1/0" in {
    val r = r"-1/0"
    r.isInfinite shouldBe true
    r shouldBe Rational(-1, 0)
  }
  it should "work for 1/-2147483648" in {
    val r = r"1/-2147483648"
    r.signum shouldBe -1
  }
  it should "work for -1/-2147483648" in {
    val r = r"-1/-2147483648"
    r.signum shouldBe 1
  }

  behavior of "toInt"
  it should "work for Int.MaxValue" in {
    val target = Rational(Int.MaxValue)
    target.toInt shouldBe Int.MaxValue
  }
  it should "work for Int.MinValue" in {
    val target = Rational(Int.MinValue)
    target.toInt shouldBe Int.MinValue
  }
  it should "fail for Int.MaxValue+1" in {
    val target = Rational(Int.MaxValue) + 1
    a[RationalException] shouldBe thrownBy(target.toInt)
  }
  it should "fail for Int.MinValue-1" in {
    val target = Rational(Int.MinValue) - 1
    a[RationalException] shouldBe thrownBy(target.toInt)
  }

  // Test Private Methods...
  behavior of "narrow(BigInt)"
  it should "work for Int.MaxValue" in {
    val b = BigInt(Int.MaxValue)
    val decorateNarrow = PrivateMethod[Try[BigInt]](narrowSymbol)
    val z: Try[BigInt] = Rational invokePrivate decorateNarrow(b, BigInt(Int.MinValue), BigInt(Int.MaxValue))
    z should matchPattern { case Success(x: BigInt) if x == BigInt(Int.MaxValue) => }
  }
  it should "not work for Int.MaxValue+1" in {
    val b = BigInt(Int.MaxValue) + 1
    val decorateNarrow = PrivateMethod[Try[BigInt]](narrowSymbol)
    val z: Try[BigInt] = Rational invokePrivate decorateNarrow(b, BigInt(Int.MinValue), BigInt(Int.MaxValue))
    z should matchPattern { case Failure(_) => }
  }

  behavior of "narrow(Rational)"
  it should "work for Int.MaxValue" in {
    val r = Rational(Int.MaxValue)
    val decorateNarrow = PrivateMethod[Try[BigInt]](narrowSymbol)
    val z: Try[BigInt] = Rational invokePrivate decorateNarrow(r, BigInt(Int.MinValue), BigInt(Int.MaxValue))
    z should matchPattern { case Success(x: BigInt) if x == BigInt(Int.MaxValue) => }
  }
  it should "work for Int.MaxValue+1" in {
    val r = Rational(Int.MaxValue) + 1
    val decorateNarrow = PrivateMethod[Try[BigInt]](narrowSymbol)
    val z: Try[BigInt] = Rational invokePrivate decorateNarrow(r, BigInt(Int.MinValue), BigInt(Int.MaxValue))
    z should matchPattern { case Failure(_) => }
  }

  behavior of "normalize"
  it should "work for 0,0" in {
    val decorateNormalize = PrivateMethod[Rational](normalizeSymbol)
    val z = Rational invokePrivate decorateNormalize(Rational.bigZero, Rational.bigZero)
    z should matchPattern { case Rational(x, y) if x == Rational.bigZero && y == 0L => }
  }
  it should "work for 1,0" in {
    val decorateNormalize = PrivateMethod[Rational](normalizeSymbol)
    val z = Rational invokePrivate decorateNormalize(Rational.bigOne, Rational.bigZero)
    z should matchPattern { case Rational(x, y) if x == Rational.bigOne && y == 0L => }
  }
  it should "work for 1,1" in {
    val decorateNormalize = PrivateMethod[Rational](normalizeSymbol)
    val z = Rational invokePrivate decorateNormalize(Rational.bigOne, Rational.bigOne)
    z should matchPattern { case Rational(x, y) if x == Rational.bigOne && y == 1L => }
  }
  it should "work for 2,2" in {
    val decorateNormalize = PrivateMethod[Rational](normalizeSymbol)
    val z = Rational invokePrivate decorateNormalize(Rational.bigOne * 2, BigInt(2))
    z should matchPattern { case Rational(x, y) if x == Rational.bigOne && y == 1L => }
  }
  it should "work for 3,5" in {
    val decorateNormalize = PrivateMethod[Rational](normalizeSymbol)
    val z = Rational invokePrivate decorateNormalize(Rational.bigOne * 3, BigInt(5))
    z should matchPattern { case Rational(x, y) if x == BigInt(3) && y == 5L => }
  }

  behavior of "compare"
  it should "work for 0,0" in {
    val decorateCompare = PrivateMethod[Int](compareSymbol)
    val z = Rational invokePrivate decorateCompare(Rational.zero, Rational.zero)
    z should matchPattern { case 0 => }
  }
  it should "work for 0,1" in {
    val decorateCompare = PrivateMethod[Int](compareSymbol)
    val z = Rational invokePrivate decorateCompare(Rational.zero, Rational.one)
    z should matchPattern { case -1 => }
  }
  it should "work for 1,0" in {
    val decorateCompare = PrivateMethod[Int](compareSymbol)
    val z = Rational invokePrivate decorateCompare(Rational.one, Rational.zero)
    z should matchPattern { case 1 => }
  }
  it should "work for 1,1" in {
    val decorateCompare = PrivateMethod[Int](compareSymbol)
    val z = Rational invokePrivate decorateCompare(Rational.one, Rational.one)
    z should matchPattern { case 0 => }
  }
  it should "work for inf,inf" in {
    val decorateCompare = PrivateMethod[Int](compareSymbol)
    val z = Rational invokePrivate decorateCompare(Rational.infinity, Rational.infinity)
    z should matchPattern { case 0 => }
  }
  it should "work for -inf,inf" in {
    val decorateCompare = PrivateMethod[Int](compareSymbol)
    val z = Rational invokePrivate decorateCompare(-Rational.infinity, Rational.infinity)
    z should matchPattern { case 0 => }
  }

  behavior of "mediant"
  it should "work" in {
    Rational.zero `mediant` Rational.one shouldBe Rational.half
    Rational.one `mediant` Rational.zero shouldBe Rational.half
    Rational.zero `mediant` Rational.half shouldBe Rational(1, 3)
    Rational.half `mediant` Rational.zero shouldBe Rational(1, 3)
    Rational(1, 3) `mediant` Rational(3, 2) shouldBe Rational(4, 5)
    Rational(0, 1) `mediant` Rational.infinity shouldBe Rational.NaN
    Rational.infinity `mediant` Rational.zero shouldBe Rational.NaN
  }

  behavior of "approximate"
  it should "work" in {
    Rational.approximate(1.0 / 2) shouldBe Rational.half
    Rational.approximate(1.0 / 3) shouldBe Rational(1, 3)
    Rational.approximate(3.0 / 4) shouldBe Rational(3, 4)
  }

  it should "fail" in {
    a[IllegalArgumentException] should be thrownBy Rational.approximate(Math.PI)
    a[IllegalArgumentException] should be thrownBy Rational.approximate(-0.5)
  }

  behavior of "approximateAny"
  it should "work for specific epsilon" in {
    implicit val epsilon: Tolerance = Tolerance(1E-7, BigInt(1000000000))
    Rational.approximateAny(Math.PI) shouldBe Rational(75948, 24175)
  }
  // NOTE: salvaged from core/src/it/.../inner/RationalFuncSpec (#639). This one uses the default
  // Tolerance rather than supplying one, which is the case the test above does not reach, and it
  // is the slow one of the three: the default is tight enough to need a large denominator, and
  // it takes about half a second. The other two, which that file also called "very slow", now
  // take under a millisecond each.
  it should "work for 3.1416 at the default tolerance" taggedAs Slow in {
    Rational.approximateAny(3.1416) shouldBe Rational(3141600355L, 1000000113)
  }

  behavior of "convertDouble"
  it should "work" in {
    Rational.convertDouble(1.0 / 2) shouldBe Rational.half
    Rational.convertDouble(-5.0 / 4) shouldBe Rational(-5, 4)
    Rational.convertDouble(Math.PI).toDouble shouldBe Math.PI +- 1E-15
    Rational.convertDouble(6.02214076E23).toDouble shouldBe 6.02214076E23 +- 1E9
  }

  behavior of "sqrt"
  it should "work correctly" in {
    Rational.one.sqrt shouldBe Success(Rational.one)
    Rational(4).sqrt shouldBe Success(Rational.two)
    Rational(9, 4).sqrt shouldBe Success(Rational(3, 2))
  }

  behavior of "rootOfBigInt"
  it should "work for sqrt(4)" in {
    val b = BigInt(4)
    Rational.rootOfBigInt(b, 2) shouldBe Some(2)
  }

  behavior of "RationalOps"

  import Rational.RationalOps

  it should "work correctly for 2 + 3" in {
    // NOTE: here we perform integer + on 2 and 3 and then implicitly convert 5 to a Rational
    val r: Rational = 2 + 3
    r shouldBe Rational(5)
  }

  it should "work correctly for 2 + Rational(3)" in {
    // NOTE: here we convert 2 to RationalOps and then invoke the RationalOps.+ operator.
    // NOTE: because we have imported RationalOps, we do not need to provide a type annotation of Rational for r.
    val r = 2 + Rational(3)
    r shouldBe Rational(5)
  }

  it should "work correctly for 2 * 3" in {
    val r: Rational = 2 * 3
    r shouldBe Rational(6)
  }

  it should "work correctly for 2 * Rational(3)" in {
    val r = 2 * Rational(3)
    r shouldBe Rational(6)
  }

  it should "work correctly for 2:/3" in {
    // NOTE: here we convert 2 to RationalOps and then invoke the RationalOps.:/ operator.
    // NOTE: because we have imported RationalOps, we do not need to provide a type annotation of Rational for r.
    val r = 2 :/ 3
    r shouldBe Rational(2, 3)
  }

  it should "work correctly (but somewhat counter-intuitively) for 2/3" in {
    // NOTE: here we perform integer / on 2 and 3 and then implicitly convert 0 to a Rational
    val r: Rational = 2 / 3
    r shouldBe Rational.zero
  }

  behavior of "negZero"
  it should "add to zero correctly" in {
    Rational.negZero + Rational.zero shouldBe Rational.zero
  }
  it should "add to one correctly" in {
    Rational.negZero + Rational.one shouldBe Rational.one
  }
  it should "multiply correctly" in {
    Rational.negZero * 2 shouldBe Rational.zero
  }
  it should "convert to double correctly" in {
    val x: Double = Rational.negZero.toDouble
    java.lang.Double.compare(x, negZeroDouble) shouldBe 0
    java.lang.Double.compare(x, 0) shouldBe -1
  }

  behavior of "Rat..."
  it should "parse a String" in {
    summon[Numeric[Rational]].parseString("3.1415927") shouldBe Some(Rational(31415927, 10000000))
  }
  it should "convert from an Int" in {
    summon[Numeric[Rational]].fromInt(299792458) shouldBe Rational(299792458, 1)
  }
  it should "convert to an Int" in {
    summon[Numeric[Rational]].toInt(Rational(299792458)) shouldBe 299792458
  }
  it should "convert to a Long" in {
    summon[Numeric[Rational]].toLong(Rational(299792458000L)) shouldBe 299792458000L
  }
  it should "convert to a Float" in {
    summon[Numeric[Rational]].toFloat(createExact(3.1415927).get) shouldBe 3.1415927f
  }
  it should "convert infinity to a Double" in {
    summon[Numeric[Rational]].toDouble(Rational.infinity) shouldBe Double.PositiveInfinity
  }

  behavior of "renderLossless"
  // #764: when no repeating form can be given (a period over MAX_REPEATING_DIGITS) the last resort
  // is n/d, whatever the size of the denominator. Until #764 a denominator over 100,000 gave 41
  // digits and an ellipsis, which does not parse. Periods, Wolfram: MultiplicativeOrder[10, d]
  // is 49995 for 99991, 50001 for 100003, 510 for 102001 and 999982 for 999983.
  it should "render n/d when the period is too long, whatever the denominator (#764)" in {
    Rational(1, 99991).renderLossless shouldBe "1/99991"
    Rational(1, 100003).renderLossless shouldBe "1/100003"
    Rational(1, 999983).renderLossless shouldBe "1/999983"
    Rational(-3, 999983).renderLossless shouldBe "-3/999983"
  }
  it should "recover the value from what it renders (#764)" in {
    for (d <- Seq(99991, 100003, 102001, 999983)) {
      val r = Rational(1, d)
      Rational.parse(r.renderLossless) shouldBe Success(r)
    }
  }
  it should "render -1/6" in {
    val mSixth = -1 :/ 6
    // NOTE this was -0.1<6> until #835: a negative fraction with a glyph renders as a minus and the glyph.
    mSixth.renderLossless shouldBe "-⅙"
    Rational("-⅙") shouldBe mSixth
  }
  it should "render 1/2" in {
    half.renderLossless shouldBe "½"
  }
  it should "render thirds" in {
    third.renderLossless shouldBe "⅓"
    (2 * third).renderLossless shouldBe "⅔"
  }
  it should "render quarters" in {
    val quarter = 4.invert
    quarter.renderLossless shouldBe "¼"
    (3 * quarter).renderLossless shouldBe "¾"
  }
  it should "render fifths" in {
    val fifth = 5.invert
    fifth.renderLossless shouldBe "⅕"
    (2 * fifth).renderLossless shouldBe "⅖"
    (3 * fifth).renderLossless shouldBe "⅗"
    (4 * fifth).renderLossless shouldBe "⅘"
  }
  it should "render sixths" in {
    val sixth = 6.invert
    val r: Rational = -sixth
    r.renderLossless shouldBe "-⅙" // NOTE -0.1<6> until #835
    sixth.renderLossless shouldBe "⅙"
    (5 * sixth).renderLossless shouldBe "⅚"
  }
  it should "render eighths" in {
    val eighth = 8.invert
    eighth.renderLossless shouldBe "⅛"
    (3 * eighth).renderLossless shouldBe "⅜"
    (5 * eighth).renderLossless shouldBe "⅝"
    (7 * eighth).renderLossless shouldBe "⅞"
  }
  it should "render tenths" in {
    val tenth = 10.invert
    tenth.renderLossless shouldBe "⅒"
    (3 * tenth).renderLossless shouldBe "0.3"
    (7 * tenth).renderLossless shouldBe "0.7"
  }
  it should "render other" in {
    7.invert.renderLossless shouldBe "⅐"
    9.invert.renderLossless shouldBe "⅑"
  }

  behavior of "apply(String)"
  it should "handle the vulgar fractions" in {
    Rational("½") shouldBe half
    Rational("⅔") shouldBe Rational(2, 3)
    Rational("¼") shouldBe half * half
    Rational("⅗") shouldBe Rational(3, 5)
    Rational("⅚") shouldBe Rational(5, 6)
    Rational("⅜") shouldBe Rational(3, 8)
    Rational("⅐").invert shouldBe Rational(7)
  }

  behavior of "Reciprocals of Primes"
  it should "invert 37 and render as ..." in {
    // NOTE the default style writes 1/37, which fits in number.render.fraction-width (#1024).
    Rational(37).invert.renderLossless shouldBe "1/37"
    Rational(37).invert.renderLossless(RationalStyle.Decimal, vulgar = true, 10) shouldBe "0.<027>"
  }
  // NOTE FIXED Issue #184
  it should "invert 137 and render as 0.<00729927>" in {
    Rational(137).invert.render shouldBe "1/137"
    Rational(137).invert.renderLossless(RationalStyle.Decimal, vulgar = true, 10) shouldBe "0.<00729927>"
    Rational(137).invert.findRepeatingSequence shouldBe Success("0.<00729927>")
  }

  // OEIS: A002371, by way of Prime.reciprocalPeriods, which is independent of the long division
  // under test; all 100 of its entries agree with Wolfram: MultiplicativeOrder[10, p].
  // Chosen to vary: 31 has period (p-1)/2, 41 and 101 short ones (5 and 4), 239 has 7, 313 the
  // full p-1 = 312, 317 a prime period (79), 331 was the table's last entry before #387 (110),
  // 449 has a short period for its size (32), and 541 is the last entry now (540).
  for (p <- Seq(31, 41, 101, 239, 313, 317, 331, 449, 541))
    it should s"agree with the table of reciprocal periods for 1/$p" in {
      val expected = Prime(p).reciprocalPeriod
      expected should not be empty
      val w = Rational(p).invert.findRepeatingSequence.get
      Some(period(w)) shouldBe expected
      Rational.parse(w) shouldBe Success(Rational(1, p))
    }

  behavior of "edge cases"
  it should "handle -2.46863775799797E-309" in {
    Rational("-2.46863775799797E-309") shouldBe a[Rational]
  }

  // NOTE moved here from FPSpec when toTryWithRationalException left FP (issue #632).
  behavior of "toTryWithRationalException"
  it should "convert Some and None" in {
    val hello = "hello"
    Rational.toTryWithRationalException(Some(1), hello) should matchPattern { case Success(1) => }
    Rational.toTryWithRationalException(None, hello) should matchPattern { case Failure(RationalException(`hello`)) => }
  }

  behavior of "squareRoots and cubeRoots (#927)"

  it should "hold every square and cube up to 100" in {
    // DERIVED: 13² = 169 and 13³ = 2197, both of which the old tables skipped.
    Rational.squareRoots.get(169) shouldBe Some(13)
    Rational.cubeRoots.get(2197) shouldBe Some(13)
    Rational.squareRoots.size shouldBe 101
    Rational.cubeRoots.size shouldBe 101
    all((0 to 100).map(i => Rational.squareRoots.get(i * i))) shouldBe defined
  }
}
