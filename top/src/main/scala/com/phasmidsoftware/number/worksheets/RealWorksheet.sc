/**
  * This is an example worksheet for RealField.
  * NOTE that Number is deprecated for application use -- it's designed for internal use.
  */

import com.phasmidsoftware.number.core.inner.Rational.r
import com.phasmidsoftware.number.core.numerical.Constants.one
import com.phasmidsoftware.number.core.numerical.RealField.RealFieldOps
import com.phasmidsoftware.number.core.numerical.{Constants, Field, Fuzzy, FuzzyNumber, RealField}

val three: Field = 2 + one


// NOTE see the corresponding expression in Expression.sc
val half: Field = RealField(r"1/2")
val root3: Field = three power half
val twoFuzzy: Field = (root3 add one) multiply (root3 add -one)

// NOTE the library's comparison confidence (0.317) rather than 0.8, which passed only while sqrt claimed
// eight ULPs of error for itself (#906). twoFuzzy is 1.9999999999999996 ± 4.4E-16 relative, and 2 lies
// inside that interval, but not within the narrow central band that a confidence of 0.8 asks for.
val ok = implicitly[Fuzzy[Field]].same()(twoFuzzy, Constants.two)

val two: RealField = 1 + one

val halfToo = 1 :/ 2

val infinity = 1 :/ 0 // should be infinity

// NOTE Demonstrate that sin(π/4) is an exact number, viz. 1 over root 2.
val piBy4 = FuzzyNumber.pi doDivide 4
val sinePiBy4 = piBy4.sin
val oneHalf = (sinePiBy4 doMultiply sinePiBy4).normalize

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
RealField("1.<3>").render // 4/3, written as the fraction since #1024

