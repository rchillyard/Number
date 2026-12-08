package com.phasmidsoftware.number.cats

import com.phasmidsoftware.number.core.numerical.{Constants, RealField}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RealAlgebraicInstancesSpec extends AnyFlatSpec with Matchers with RealAlgebraicInstances {

  behavior of "realField (algebra.ring.Field[RealField])"

  // NOTE this whole block sat inside a `/** ... */` and so ran nothing. It could not be
  // re-enabled as it stood, because `realField` did not exist: see the NOTE in
  // `RealAlgebraicInstances` for the three issues that stood between it and nine lines of
  // instance. It exists now, and this is the commented test as written, with `AlgebraField`
  // spelled out as the `algebra.ring.Field` it was an alias for (#677).
  it should "provide zero/one/fromInt/plus/times/negate/div/reciprocal" in {
    val F: algebra.ring.Field[RealField] = realField

    // zero/one
    F.zero shouldBe Constants.zero
    F.one shouldBe Constants.one

    // fromInt
    F.fromInt(2) shouldBe RealField(2)

    // plus/times/negate
    F.plus(RealField(1), RealField(2)) shouldBe RealField(3)
    F.times(RealField(3), RealField(2)) shouldBe RealField(6)
    F.negate(RealField(3)) shouldBe RealField(-3)

    // div/reciprocal (compare via toDouble for simplicity)
    F.div(RealField(6), RealField(4)).toDouble shouldBe 1.5 +- 1e-12
    F.reciprocal(RealField(2)).toDouble shouldBe 0.5 +- 1e-12
  }

  behavior of "realTruncatedDivisionCRing (tquot/tmod/tquotMod + order)"

  it should "truncate quotient toward zero and compute remainder" in {
    val TD = realTruncatedDivisionCRing

    // 7 / 3 => q = 2, r = 1
    TD.tquot(RealField(7), RealField(3)) shouldBe RealField(2)
    TD.tmod(RealField(7), RealField(3)) shouldBe RealField(1)
    TD.tquotmod(RealField(7), RealField(3)) shouldBe (RealField(2), RealField(1))

    // -7 / 3 => q = -2 (ceil toward zero), r = -1
    TD.tquot(RealField(-7), RealField(3)) shouldBe RealField(-2)
    TD.tmod(RealField(-7), RealField(3)) shouldBe RealField(-1)

    // 7 / -3 => q = -2, r = 1 (since r = x - y*q = 7 - (-3 * -2) = 1)
    TD.tquot(RealField(7), RealField(-3)) shouldBe RealField(-2)
    TD.tmod(RealField(7), RealField(-3)) shouldBe RealField(1)
  }

  it should "expose an order consistent with RealField.RealFieldIsOrdering" in {
    val TD = realTruncatedDivisionCRing
    TD.order.compare(RealField(1), RealField(2)) should be < 0
    TD.order.compare(RealField(2), RealField(1)) should be > 0
    TD.order.compare(RealField(2), RealField(2)) shouldBe 0
  }
}


