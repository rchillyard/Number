package com.phasmidsoftware.number.top


import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.inner.Rational.r
import com.phasmidsoftware.number.core.numerical.Constants.one
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.zeroR
import com.phasmidsoftware.number.core.numerical.RealField.RealFieldOps
import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, ComplexPolar, Constants, Field, Fuzzy, FuzzyNumber, RealField}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class RealWorksheetSpec extends AnyFlatSpec with should.Matchers {

  behavior of "RealField worksheet"
  it should "perform all operations" in {
    val three: Field = 2 + one
    three shouldBe RealField(FuzzyNumber.three)

    val half: Field = RealField(r"1/2")
    half shouldBe RealField(Rational.half)

    val root3: Field = three power half
    root3 shouldBe ComplexPolar(FuzzyNumber.root3, zeroR, 2)

    val twoFuzzy: Field = (root3 add one) multiply (root3 add -one)
    twoFuzzy.isSame(ComplexCartesian(FuzzyNumber.two, FuzzyNumber.zero)) shouldBe true

    val ok = summon[Fuzzy[Field]].same()(twoFuzzy, Constants.two)
    ok shouldBe true

    val two: RealField = 1 + one
    two shouldBe RealField(2)

    val halfToo = 1 :/ 2
    halfToo shouldBe RealField(Rational.half)

    val infinity = 1 :/ 0 // should be infinity
    infinity shouldBe RealField(Rational.infinity)

    // NOTE Demonstrate that sin(π/4) is an exact number, viz. 1 over root 2.
    val piBy4 = FuzzyNumber.pi doDivide 4
    val sinePiBy4 = piBy4.sin
    val expected = FuzzyNumber.root2.invert
    RealField(sinePiBy4) shouldBe expected

    val oneHalf = (sinePiBy4 doMultiply sinePiBy4).normalize
    oneHalf shouldBe RealField(FuzzyNumber.half)

    // NOTE these lines used to execute and assert nothing (#593).

    // Parsing from Strings: Exact
    val exactOne = RealField("1.0") // fewer than 15 decimal places
    exactOne.isExact shouldBe true
    exactOne shouldBe RealField(1)
    val exactGamma = RealField("0.57721566490153") // ditto
    exactGamma.isExact shouldBe true
    exactGamma shouldBe RealField(Rational(57721566490153L, 100000000000000L))

    // Parsing from Strings: Fuzzy
    // NOTE "1.100*", "1.100..." and "1.1000[5]" are all 1.1 ± 0.0005 (Box), so all three render alike.
    RealField("1.100*").render shouldBe "1.100*" // ends in Asterisk
    RealField("1.100...").render shouldBe "1.100*" // ends in Ellipsis
    RealField("1.1000[1]").render shouldBe "1.1000[1]" // #1109: a written Box a star cannot state is stated as written; #874 made it "1.100*"
    RealField("1.1000[5]").render shouldBe "1.100*" // has explicit (box) error bounds
    // NOTE the fewest digits of uncertainty that state it exactly, else two, with the value rounded to match (#1082).
    RealField("1.1000(5)").render shouldBe "1.1000(5)" // has explicit (Gaussian) error bounds, rendered as written
    val fuzzyGamma = RealField("0.577215664901533") // 15 or more decimal places
    fuzzyGamma.isExact shouldBe false
    fuzzyGamma.render shouldBe "0.577215664901533*"
    val fourThirds = RealField("1.<3>") // 4/3
    fourThirds.isExact shouldBe true
    fourThirds shouldBe RealField(Rational(4, 3))
    fourThirds.render shouldBe "4/3" // #1024
  }
}
