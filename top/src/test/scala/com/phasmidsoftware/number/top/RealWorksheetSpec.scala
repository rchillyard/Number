package com.phasmidsoftware.number.top


import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.inner.Rational.r
import com.phasmidsoftware.number.core.numerical.Constants.one
import com.phasmidsoftware.number.core.numerical.Number.zeroR
import com.phasmidsoftware.number.core.numerical.RealField.RealFieldOps
import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, ComplexPolar, Constants, Field, Fuzzy, Number, RealField}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class RealWorksheetSpec extends AnyFlatSpec with should.Matchers {

  behavior of "RealField worksheet"
  it should "perform all operations" in {
    val three: Field = 2 + one
    three shouldBe RealField(Number.three)

    val half: Field = RealField(r"1/2")
    half shouldBe RealField(Rational.half)

    val root3: Field = three power half
    root3 shouldBe ComplexPolar(Number.root3, zeroR, 2)

    val twoFuzzy: Field = (root3 add one) multiply (root3 add -one)
    twoFuzzy.isSame(ComplexCartesian(Number.two, Number.zero)) shouldBe true

    val ok = summon[Fuzzy[Field]].same()(twoFuzzy, Constants.two)
    ok shouldBe true

    val two: RealField = 1 + one
    two shouldBe RealField(2)

    val halfToo = 1 :/ 2
    halfToo shouldBe RealField(Rational.half)

    val infinity = 1 :/ 0 // should be infinity
    infinity shouldBe RealField(Rational.infinity)

    // NOTE Demonstrate that sin(π/4) is an exact number, viz. 1 over root 2.
    val piBy4 = Number.pi doDivide 4
    val sinePiBy4 = piBy4.sin
    val expected = Number.root2.invert
    RealField(sinePiBy4) shouldBe expected

    val oneHalf = (sinePiBy4 doMultiply sinePiBy4).normalize
    oneHalf shouldBe RealField(Number.half)

    // TODO turn the following into test assertions (#593)

    // Parsing from Strings: Exact
    RealField("1.0") // fewer than 15 decimal places
    RealField("0.57721566490153") // ditto

    // Parsing from Strings: Fuzzy
    RealField("1.100*").render // ends in Asterisk
    RealField("1.100...").render // ends in Ellipsis
    RealField("1.1000[1]").render // has explicit (box) error bounds
    RealField("1.1000[5]").render // has explicit (box) error bounds
    RealField("1.1000(5)").render // has explicit (Gaussian) error bounds
    RealField("0.577215664901533").render // 15 or more decimal places
    RealField("1.<3>").render // 4/3

  }
}
