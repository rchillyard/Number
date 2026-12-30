/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import algebra.ring.AdditiveCommutativeGroup
import com.phasmidsoftware.number.algebra.eager.{Angle, RationalNumber, Real, WholeNumber}
import com.phasmidsoftware.number.core.inner.Value
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Rational, RelativeFuzz}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AngleSpec extends AnyFlatSpec with Matchers with AssertionHelpers {

  private val zero: Angle = Angle.zero
  private val pi: Angle = Angle.pi
  private val piBy2: Angle = Angle.piBy2

  behavior of "Angle"

  it should "test creation" in {
    Angle(RationalNumber(1)) shouldBe pi
    Angle(RationalNumber(1)) shouldBe Angle.𝛑
  }

  it should "test render" in {
    zero.render shouldBe "0\uD835\uDED1"
    pi.render shouldBe "\uD835\uDED1"
  }

  it should "test conversion to other Structures" in {
    pi.convert(Real.zero) shouldBe Some(Real(3.141592653589793, Some(RelativeFuzz(1.6E-16, Box))))
    pi.convert(RationalNumber.zero) shouldBe None
  }

  it should "isExact" in {
    pi.isExact shouldBe true
    piBy2.isExact shouldBe true
    Angle(Real(1)).isExact shouldBe true
    Angle(Real(0.5, 0.05)).isExact shouldBe false
  }

  it should "maybeDouble" in {
    pi.maybeDouble shouldBe Some(3.141592653589793)
    piBy2.maybeDouble shouldBe Some(1.5707963267948966)
    Angle(Real(1)).maybeDouble shouldBe Some(3.141592653589793)
    Angle(Real(0.5, 0.05)).maybeDouble shouldBe None
  }

  it should "isZero" in {
    pi.isZero shouldBe false
    zero.isZero shouldBe true
  }

  it should "test comparison" in {
    // NOTE like `==`, compare goes by the REPRESENTATIVE and not by the point on the circle
    // (#670). Angle.compare multiplies by the sign of the derivative function, which for an
    // Angle is the constant scaleFactor, so the sign never flips -- see #531.
    piBy2.compare(pi) shouldBe -1
    pi.compare(piBy2) shouldBe 1
    pi.compare(Angle.pi) shouldBe 0
    // A whole turn is the same point as zero, but it is a greater representative.
    (pi + pi).compare(zero) shouldBe 1
    (pi + pi).normalize.compare(zero) shouldBe 0
  }

  // DERIVED: both sides are normalized into (-𝛑, 𝛑] before comparing (#532).
  it should "compareExact by direction, not by representative" in {
    Angle.twoPi.compareExact(zero) shouldBe Some(0)
    Angle.negPi.compareExact(pi) shouldBe Some(0)
    Angle.piBy2Times3.compareExact(Angle.negPiBy2) shouldBe Some(0)
    Angle.piBy2Times3.compareExact(pi) shouldBe Some(-1)
    Angle.piBy2Times3.signum shouldBe -1
    piBy2.compareExact(pi) shouldBe Some(-1)
  }

  it should "test compareExact" in {
    pi.compareExact(piBy2 + piBy2) shouldBe Some(0)
  }
  it should "test arithmetic operations" in {
    // NOTE since 1.12.0 addition keeps whole turns (#670). Two half-turns make a whole turn,
    // not zero, and the circle appears only when the normal form is asked for. Both halves are
    // asserted deliberately: the second alone would pass just as well if the first still
    // modulated, and then this test would not be checking the change at all.
    pi + pi should not be zero
    (pi + pi).normalize shouldBe zero
    pi + -pi shouldBe zero
    piBy2 + piBy2 shouldBe pi
    piBy2 + -piBy2 shouldBe zero
  }

  behavior of "Angle (in degrees)"

  private val degrees0 = Angle.degrees(Value.fromInt(0))
  private val degrees90 = Angle.degrees(Value.fromInt(90))
  private val degrees180 = Angle.degrees(Value.fromInt(180))

  it should "test equivalence" in {
    assertEq(degrees180, pi)
    assertEq(degrees180, Angle.𝛑)
  }
  it should "test creation" in {
    Angle.degrees(Value.fromInt(0)) shouldBe Angle(Number.zero, true)()
    Angle.degrees(Value.fromInt(180)) shouldBe Angle(Number.one, true)()
  }
  it should "test render" in {
    degrees0.render shouldBe "0°"
    degrees180.render shouldBe "180°"
  }
  it should "stay in degrees when normalized (#529)" in {
    // DERIVED: 450° - 360° = 90°; -270° + 360° = 90°; 540° - 360° = 180°, which is 𝛑 but stays in degrees.
    Angle.degrees(450).normalize.render shouldBe "90°"
    Angle.degrees(-270).normalize.render shouldBe "90°"
    Angle.degrees(540).normalize.render shouldBe "180°"
    Angle.degrees(540).normalize.degrees shouldBe true
    assertEq(Angle.degrees(540).normalize, pi)
    // A radian angle is still re-attached to its named instance.
    (pi + pi + pi).normalize shouldBe pi
  }
  it should "maybeDouble" in {
    degrees180.maybeDouble shouldBe Some(3.141592653589793)
  }
  it should "isZero" in {
    pi.isZero shouldBe false
    zero.isZero shouldBe true
  }
  it should "test compareExact" in {
    pi.compareExact(degrees90 + degrees90) shouldBe Some(0)
  }
  it should "test arithmetic operations" in {
    // NOTE as above: a whole turn, not zero, until the normal form is asked for (#670).
    degrees180 + pi should not be zero
    (degrees180 + pi).normalize shouldBe zero
    degrees180 + -pi shouldBe zero
    degrees90 + degrees90 shouldBe pi
    degrees90 + -degrees90 shouldBe zero
  }

  behavior of "AdditiveCommutativeGroup[Angle]"
  private val ac: AdditiveCommutativeGroup[Angle] = summon[AdditiveCommutativeGroup[Angle]]

  it should "combine" in {
    ac.plus(-pi, pi) shouldBe zero
  }
  // NOTE #512. Until 1.12.0 these failed -- the first of them by throwing
  // `UnsupportedOperationException: Angle.combine` -- because the underlying `Can.plus` converted
  // its argument to the receiver's type, which can only narrow, and `Angle.pi` holds a
  // `WholeNumber` where `Angle.piBy2` holds a `RationalNumber`. A half cannot become whole, so
  // one order threw and the other gave the right answer, in a group that claims commutativity.
  it should "be commutative across the WholeNumber/RationalNumber boundary" in {
    // NOTE the sums now come out as 3/2 of a half-turn and modulate to -1/2 (#670). The point
    // of the test is unchanged: the two orders agree, and neither throws.
    (pi + piBy2).normalize shouldBe -piBy2
    (piBy2 + pi).normalize shouldBe -piBy2
    pi + piBy2 shouldBe piBy2 + pi
    ac.plus(pi, piBy2) shouldBe ac.plus(piBy2, pi)
  }
  it should "inverse" in {
    ac.negate(pi) shouldBe -pi
  }

  // NOTE Angle.* delegates to the inner Number's *, so it inherited #710 and is fixed by the
  // same line. Measured on the previous commit: scaling by 1000 took the relative fuzz from
  // 1% to 0.001%, because the absolute fuzz underneath did not move with the value.
  it should "keep its relative uncertainty when scaled (#710)" in {
    val a = Angle(Real(100.0, Some(AbsoluteFuzz(1.0, Box))))
    val scaled = a * Rational(1000)
    a.fuzz shouldBe Some(RelativeFuzz(0.0031830988618379067, Box))
    scaled.fuzz shouldBe Some(RelativeFuzz(0.01, Box))
  }

  behavior of "Angle.degrees (#537, #538)"

  it should "give the same Angle from a Value as from the Number it holds" in {
    Angle.degrees(Value.fromInt(90)) shouldBe Angle.degrees(WholeNumber(90))
    Angle.degrees(Value.fromRational(Rational(45, 2))) shouldBe Angle.degrees(RationalNumber(Rational(45, 2)))
    Angle.degrees(WholeNumber(90)).render shouldBe "90°"
  }

  it should "convert a Real number of degrees" in {
    Angle.degrees(Real(Rational(90), None)()).render shouldBe "90°"
  }

  behavior of "an undefined Angle (#539)"

  it should "answer signum rather than throw" in {
    noException should be thrownBy Angle(Value.fromDouble(None)).signum
  }

  behavior of "Angle.normalize, done in algebra (#521)"

  it should "reduce a multiple of pi to (-1, 1] by whole turns" in {
    // DERIVED: 3𝛑 is 𝛑; -𝛑 is 𝛑, the boundary taking the maximum; 7𝛑/2 is -½𝛑; 5𝛑/2 is ½𝛑; 2𝛑 is 0.
    Angle(3).normalize shouldBe Angle(1).normalize
    Angle(-1).normalize.number shouldBe WholeNumber(1)
    Angle(Rational(7, 2)).normalize.number shouldBe RationalNumber(Rational(-1, 2))
    Angle(Rational(5, 2)).normalize.number shouldBe RationalNumber(Rational(1, 2))
    Angle(2).normalize.number shouldBe WholeNumber(0)
  }
  it should "keep the fuzz of a Real it reduces" in {
    // DERIVED: 2.5 ± 0.1 less one turn is 0.5 ± 0.1; the absolute uncertainty is unchanged.
    val normalized = new Angle(new Real(Rational(5, 2), Some(AbsoluteFuzz(0.1, Box)))())().normalize
    normalized.number shouldBe new Real(Rational(1, 2), Some(AbsoluteFuzz(0.1, Box)))()
  }
}
