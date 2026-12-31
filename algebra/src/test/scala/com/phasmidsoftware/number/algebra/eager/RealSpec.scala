/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import algebra.ring.Ring
import com.phasmidsoftware.number.algebra.eager.Real.realIsRing
import com.phasmidsoftware.number.algebra.core.Convertible
import com.phasmidsoftware.number.algebra.eager.{Angle, RationalNumber, Real, WholeNumber}
import cats.kernel.Eq
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Fuzziness, Gaussian, PureNumber, Rational, RelativeFuzz, Trapezoid}
import scala.util.Success
import com.phasmidsoftware.number.core.numerical.Constants.gammaDigits
import com.phasmidsoftware.number.core.numerical.FuzzyNumber as CoreNumber
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RealSpec extends AnyFlatSpec with Matchers {

  private val rr: Ring[Real] = summon[Ring[Real]]

  behavior of "Real"

  // NOTE the policy lives in Fuzziness.fuzzForDouble and is shared with core's GeneralNumber
  // (#618): a value whose exact Rational has a BigDecimal scale of 0, 1 or 2 is exact, and beyond
  // that it gets half of its last place. The E-notation cases are here because counting the
  // characters after the '.' used to count the exponent's digits as decimal places (#617).
  private def fuzzOf(x: Double): Option[Double] =
    Real(x).fuzz collect { case AbsoluteFuzz(m, _) => m }

  it should "treat a value of scale 0, 1 or 2 as exact" in {
    Real(4.0).isExact shouldBe true
    Real(1.5).isExact shouldBe true
    Real(1.25).isExact shouldBe true
  }

  it should "give half the last place beyond scale 2" in {
    fuzzOf(1.125) shouldBe Some(5.0E-4)
    fuzzOf(1.0 / 3) shouldBe Some(5.0E-17)
  }

  it should "derive fuzz correctly for a value in E-notation" in {
    // Before #617 this was 5.0E-6, which is larger than the value itself.
    fuzzOf(1.23E-7).get should be < 1.23E-7
    fuzzOf(1.23E-7) shouldBe Some(5.0E-10)
  }

  it should "keep the previous relative fuzz for a non-finite value" in {
    Real(Double.PositiveInfinity).fuzz should matchPattern { case Some(RelativeFuzz(_, _)) => }
    Real(Double.NaN).fuzz should matchPattern { case Some(RelativeFuzz(_, _)) => }
  }

  // NOTE this is the regression guard for #618: the two paths from a Double must not drift apart
  // again. Before the fix they disagreed on every value here.
  it should "agree with core about which Doubles are exact" in {
    for (x <- Seq(4.0, 1.5, 1.25, 1.125, 1.0 / 3, 1.0E20, 1.23E-7, 1.23456789E8))
      withClue(s"for $x: ")(Real(x).isExact shouldBe CoreNumber(x).isExact)
  }

  it should "apply(String)" in {
    val (x, y, z) = (Real("1.5"), Real("2"), Real("3.1415927(31)"))
    x shouldBe Real(1.5, None)
    y shouldBe Real(2, None)
    z.toDouble === 3.1415927 shouldBe true
  }

  // Basic arithmetic operations
  it should "perform addition correctly" in {
    val x = Real(1)
    val y = Real(2)
    rr.plus(x, y) compareTo RationalNumber(3) shouldBe 0
  }

  it should "perform subtraction correctly" in {
    val x = Real(5)
    val y = Real(3)
    rr.plus(x, realIsRing.negate(y)) should matchPattern { case Real(r, _) if r == Rational(2) => }
  }

  it should "perform multiplication correctly" in {
    val x = Real(2)
    val y = Real(3)
    rr.times(x, y) should matchPattern { case Real(r, _) if r == Rational(6) => }
  }

  it should "perform division correctly" in {
    val x = Real(6)
    val y = Real(2)
    realIsRing.div(x, y) should matchPattern { case Real(r, _) if r == Rational(3) => }
  }

  // Comparison operations
  it should "compare numbers correctly A" in {
    val x = Real(1)
    val y = Real(2)
    x.compare(y) shouldBe -1
    y.compare(x) shouldBe 1
    x.compare(x) shouldBe 0
  }
  it should "compare numbers correctly B" in {
    val x = Real(1.5)
    val y = Real(2)
    x.compare(y) shouldBe -1
    y.compare(x) shouldBe 1
    x.compare(x) shouldBe 0
  }

  // Conversion operations
  it should "convert to different number types" in {
    val x = Real(5)
    x.convert(Real.zero) shouldBe Some(x)
    x.convert(Angle.zero) shouldBe None
  }

  behavior of "Real.*(Rational) (#710)"

  // NOTE 1% of the value before and 1% after, whichever direction it is scaled in. This used to
  // be `copy(value = value * factor)`, which kept the fuzz while the value moved, so the second
  // of these gave `Real(1/10 +- AbsoluteFuzz(1.0))` -- an uncertainty ten times the value.
  it should "scale an absolute fuzz with the value" in {
    val x = Real(100.0, Some(AbsoluteFuzz(1.0, Box)))
    (x * Rational(1000)).fuzz shouldBe Some(RelativeFuzz(0.01, Box))
    (x * Rational(1, 1000)).fuzz shouldBe Some(RelativeFuzz(0.01, Box))
  }

  // NOTE Scalable defines the Int overload as *(Rational(factor)), so it is the same line.
  it should "scale by an Int through the same route" in {
    val x = Real(100.0, Some(AbsoluteFuzz(1.0, Box)))
    (x * 2).fuzz shouldBe Some(RelativeFuzz(0.01, Box))
  }

  // NOTE a relative fuzz is scale-invariant, so carrying it across unchanged was always right
  // for this case -- which is how the defect survived.
  it should "leave a relative fuzz alone" in {
    val y = Real(100.0, Some(RelativeFuzz(0.01, Box)))
    (y * Rational(1000)).fuzz shouldBe Some(RelativeFuzz(0.01, Box))
  }

  it should "leave an exact Real exact" in {
    (Real(Rational(100)) * Rational(1000)).fuzz shouldBe None
  }

  // NOTE this is why it mattered: MultiplicativeGroup[Number].div takes this route whenever the
  // divisor is exact, so div and times(_, reciprocal) disagreed by the divisor.
  it should "agree with the ring route" in {
    val x = Real(100.0, Some(AbsoluteFuzz(1.0, Box)))
    x * Rational(1000) shouldBe x * Real(Rational(1000))
  }

  behavior of "Real.eqv (#704)"

  // NOTE this is the comparison NumberLawSpec's multiplicative identities failed on. #680 states
  // a product in relative space, so `x * one` is relative while the `x` beside it is absolute;
  // the two say the same thing about the same value, and case-class equality said they differed.
  it should "equate a product with its operand when only the fuzz style differs" in {
    val x = Real(887.6071178026477)
    val product = x * Real.one
    x.fuzz shouldBe Some(AbsoluteFuzz(5.0E-14, Box))
    product.fuzz shouldBe Some(RelativeFuzz(5.633122920845831E-17, Box))
    x.eqv(product) shouldBe Success(true)
    product.eqv(x) shouldBe Success(true)
    Eq[Real].eqv(x, product) shouldBe true
  }

  // NOTE `equals` is deliberately unchanged: `==` compares the representation and `eqv` the
  // quantity, which is the division #670 drew for `Angle`.
  it should "leave == comparing the representation" in {
    val x = Real(887.6071178026477)
    (x == x * Real.one) shouldBe false
  }

  it should "not equate an exact Real with a fuzzy one" in {
    val exact = Real(Rational(2))
    val fuzzy = Real(2.0, Some(AbsoluteFuzz(1.0E-30, Box)))
    exact.value shouldBe fuzzy.value
    exact.eqv(fuzzy) shouldBe Success(false)
  }

  it should "not equate two different uncertainties about one value" in {
    val a = Real(2.0, Some(AbsoluteFuzz(1.0E-9, Box)))
    val b = Real(2.0, Some(AbsoluteFuzz(2.0E-9, Box)))
    a.eqv(b) shouldBe Success(false)
  }

  // NOTE the test above has a MIXED-type twin, and until #479 the two disagreed. #704 fixed the
  // (Real, Real) case in `Real.eqv`; every other pair falls through to `Number.eqv`, whose
  // inexact branch compared the two approximations' values and discarded both fuzzes. So the
  // same question got opposite answers depending on how the exact 2 was written.
  it should "not equate an exact WholeNumber with a fuzzy Real (#479)" in {
    val fuzzy = Real(2.0, Some(AbsoluteFuzz(0.1, Box)))
    fuzzy.eqv(WholeNumber.two) shouldBe Success(false)
    WholeNumber.two.eqv(fuzzy) shouldBe Success(false)
  }

  it should "not equate an exact RationalNumber with a fuzzy Real (#479)" in {
    val fuzzy = Real(2.0, Some(AbsoluteFuzz(1.0E-30, Box)))
    fuzzy.eqv(RationalNumber(Rational(2))) shouldBe Success(false)
  }

  it should "still equate an exact WholeNumber with an exact Real (#479)" in {
    Real(Rational(2)).eqv(WholeNumber.two) shouldBe Success(true)
  }

  // NOTE these are the `Convertible` givens, which are a separate route from `Structure.convert`
  // above and had the same defect: both source types can state an exact `Rational` and both went
  // via a `Double` (#707). `Convertible[Real, Angle]` is deliberately not of this family -- an
  // `Angle` has no exact rational form, so a `Double` is the honest thing there.
  it should "convert a RationalNumber to a Real exactly (#707)" in {
    val c = summon[Convertible[Real, RationalNumber]]
    c.convert(Real.zero, RationalNumber(Rational(1, 3))) shouldBe Real(Rational(1, 3))
  }

  it should "convert a WholeNumber to a Real exactly (#707)" in {
    val big = BigInt("12345678901234567890")
    val c = summon[Convertible[Real, WholeNumber]]
    c.convert(Real.zero, WholeNumber(big)) shouldBe Real(Rational(big))
  }

  // Edge cases and special values
  it should "handle zero correctly" in {
    val x = Real(0)
    x.isZero shouldBe true
  }

  // NOTE #666's floor applies to the Double, not to the Rational. A Real holds a Rational and has
  // no ULP to be floored at: gamma really is known to fifty places, and its AbsoluteFuzz(5.0E-51)
  // is an honest statement about a value that can carry it. The moment that value is handed across
  // to a core FuzzyNumber it becomes a Double whose own half-ULP is 5.55E-17, and the fuzz must
  // rise to meet it or it claims thirty-five orders of magnitude it no longer has. This contrast
  // is the whole of what the floor does and does not do.
  it should "keep a Rational's own fuzz, and floor only the Double it converts to (#666)" in {
    val target = Real.`𝛾`
    target.value shouldBe a[Rational]
    target.fuzz shouldBe Some(AbsoluteFuzz(5.0E-51, Box))
    val converted = target.toFuzzyNumber(PureNumber)
    converted.toNominalDouble.get shouldBe 0.5772156649015329
    converted.fuzz shouldBe Some(AbsoluteFuzz(math.ulp(0.5772156649015329) / 2, Box))
    converted.fuzz shouldBe Some(AbsoluteFuzz(5.551115123125783E-17, Box))
  }

  behavior of "Ring[Real]"

  it should "plus" in {
    rr.plus(Real(3), Angle.pi.approximate) shouldBe Real(6.141592653589793, Some(AbsoluteFuzz(5.02654824574367E-16, Box)))
  }
  it should "negate" in {
    rr.negate(Real(3)) shouldBe Real(-3)
  }

  behavior of "render of an exact Real (#738)"

  // NOTE the `*` means approximate. These all used to carry it although they are exact, and
  // `Real(2.5)` rendered IDENTICALLY to the fuzzy `Real("2.5*")` below, so it marked nothing.
  it should "not mark a whole number as approximate" in {
    Real(2).isExact shouldBe true
    Real(2).render shouldBe "2"
    Real(0).render shouldBe "0"
    Real(-3).render shouldBe "-3"
  }

  it should "not go through a Double, so an exact Rational keeps its value" in {
    // NOTE this is the same `renderLossless` that toString uses, so the two finally agree (#689).
    Real(Rational(1, 2)).render shouldBe "½"
    Real(Rational(1, 3)).render shouldBe "⅓"
    Real(Rational(22, 7)).render shouldBe "22/7" // #1024
  }

  it should "tell an exact value apart from a fuzzy one with the same digits" in {
    val exact = Real(2.5)
    val fuzzy = Real("2.5*")
    exact.isExact shouldBe true
    fuzzy.isExact shouldBe false
    exact.render shouldBe "2.5"
    fuzzy.render shouldBe "2.5*"
    exact.render should not be fuzzy.render
  }

  it should "still mark a fuzzy value as approximate" in {
    Real("2.5*").render shouldBe "2.5*"
    Real.`𝛾`.isExact shouldBe false
    // NOTE the mark is still here, and still means what it says; what changed is that the digits
    // behind it are now the ones gamma actually carries rather than a Double's sixteen (#689).
    Real.`𝛾`.render shouldBe "0.57721566490153286060651209008240243104215933593992*"
  }

  behavior of "render of a fuzzy Real finer than a Double (#689)"

  it should "state every place the fuzz claims, so the constant round-trips" in {
    // NOTE this is the property worth having: gamma is WRITTEN as a 50-place string with a mark,
    // and now renders back as the same string. Before this it rendered as 16 places, so the
    // stated fuzz of 5E-51 and the digits shown disagreed by 34 orders of magnitude -- which is
    // the complaint #689 was filed about, surviving in the rendering after the value was fixed.
    Real(gammaDigits).render shouldBe gammaDigits
    Real(gammaDigits).show shouldBe gammaDigits
  }

  it should "take its number of places from the fuzz" in {
    // DERIVED: Fuzziness.halfLastPlace(50) is AbsoluteFuzz(5E-51), and decimalPlaces inverts it.
    Real.`𝛾`.fuzz shouldBe Some(AbsoluteFuzz(5.0E-51, Box))
    Real.`𝛾`.render.dropWhile(_ != '.').length - 2 shouldBe 50
    // a coarser fuzz on the same value shows fewer places
    // Wolfram: Round[N[EulerGamma, 50], 10^-20] = 0.57721566490153286061
    val coarser = Real(Real.`𝛾`.value, Some(Fuzziness.halfLastPlace(20)))()
    coarser.render shouldBe "0.57721566490153286061*"
  }

  it should "leave a coarse fuzz to FuzzyNumber, which states it properly" in {
    // NOTE this is the complement of the branch above, and the reason it is gated: where the fuzz
    // is coarse enough for a Double to express, FuzzyNumber renders the uncertainty itself, which
    // says more than a bare asterisk. Taking those over would have been a regression.
    val coarse = Real("1.00(5)")
    coarse.isExact shouldBe false
    coarse.render should not endWith "*"
    coarse.render shouldBe "1.00(5)" // #1082: as written, one digit states it exactly; #203 made it "1.000(50)"
  }

  // DERIVED: a fuzzy Real with more digits than a Double is written to the places its fuzz states,
  // and in scientific notation outside [0.001, 10000) (#857). These were
  // "0.000000000000000011126500560535700531136*" and "12345678901234567890123.4567*".
  it should "write a very small or very large value in scientific notation" in {
    val tiny = Rational(BigInt("11126500560535700531136"), BigInt(10).pow(39))
    Real(tiny, Some(AbsoluteFuzz(5.0E-40, Box)))().render shouldBe "1.1126500560535700531136*E-17"
    val big = Rational(BigInt("123456789012345678901234567"), BigInt(10).pow(4))
    Real(big, Some(AbsoluteFuzz(5.0E-5, Box)))().render shouldBe "1.23456789012345678901234567*E+22"
  }

  it should "leave a value a Double holds perfectly well alone" in {
    // NOTE a fine fuzz, but 5/2 has a two-digit expansion, so there is nothing a Double loses and
    // the new branch declines: this goes to FuzzyNumber as before. What FuzzyNumber then prints is
    // not the bare "2.5" -- toFuzzyNumber floors the fuzz at half an ULP of 2.5 (#666), which is 2.22E-16,
    // and that is coarse enough for FuzzyNumber to state rather than mark, as 23 in the last two
    // places of seventeen: a Box's half-width is rounded up (#203). Wolfram: ULP(2.5) is 2^-51 = 4.4408920985006262E-16, half of it 2^-52 = 2.2204460492503131E-16.
    val fine = Real(Rational(5, 2), Some(AbsoluteFuzz(5.0E-30, Box)))()
    fine.render shouldBe "2.5≈" // #900: its fuzz (half an ULP) is noise, so the shortest decimal within 4u, marked ≈; #591 had "2.500000000000000*"; noise is marked to the places its fuzz states; was "2.50000000000000000[23]"
    fine.render.length should be < 25 // i.e. nowhere near the thirty places the fuzz claimed
  }

  behavior of "render of a fuzzy Real under the strict-gum setting (#856)"

  // DERIVED: strict, the value goes one place beyond the last the fuzz allows, and that place
  // holds the fuzz's own digits: AbsoluteFuzz(5E-51) on gamma's fifty places is [5] in the
  // fifty-first, which is ±5E-51 again. Not strict, these are the renders the specs above expect.
  it should "state a fine fuzz on a Real finer than a Double, rather than mark it" in {
    Real.`𝛾`.renderWith(false) shouldBe "0.57721566490153286060651209008240243104215933593992*"
    Real.`𝛾`.renderWith(true) shouldBe "0.577215664901532860606512090082402431042159335939920[5]"
    // Wolfram: Round[N[EulerGamma, 60], 10^-21] = 0.577215664901532860607
    Real(Real.`𝛾`.value, Some(Fuzziness.halfLastPlace(20)))().renderWith(true) shouldBe "0.577215664901532860607[5]"
  }

  it should "state a Gaussian fuzz in parentheses, to two digits" in {
    // DERIVED: decimalPlaces(1.3E-30) is 30, so 13 goes in the 31st place.
    // Wolfram: Round[N[EulerGamma, 60], 10^-31] = 0.5772156649015328606065120900824
    Real(Real.`𝛾`.value, Some(AbsoluteFuzz(1.3E-30, Gaussian)))().renderWith(true) shouldBe "0.5772156649015328606065120900824(13)"
  }

  it should "state the fuzz before the exponent in scientific notation" in {
    val tiny = Rational(BigInt("11126500560535700531136"), BigInt(10).pow(39))
    Real(tiny, Some(AbsoluteFuzz(5.0E-40, Box)))().renderWith(true) shouldBe "1.11265005605357005311360[5]E-17"
  }

  it should "state what an asterisk on input meant" in {
    Real("2.5*").renderWith(true) shouldBe "2.50[5]"
    // DERIVED: half an ULP of 2.5 is 2.22E-16, which a Box rounds up to 23 (#203); see above.
    Real(Rational(5, 2), Some(AbsoluteFuzz(5.0E-30, Box)))().renderWith(true) shouldBe "2.50000000000000000[23]"
  }

  it should "leave an exact Real and a coarse fuzz as they are" in {
    Real(2.5).renderWith(true) shouldBe "2.5"
    Real("1.00(5)").renderWith(true) shouldBe "1.00(5)" // #1082
  }

  it should "agree with show, and with a named constant" in {
    // NOTE show differs from render for a FUZZY value, but for an exact one there is nothing
    // to differ about; Real.one carries a name, which takes precedence over both.
    Real(2).show shouldBe Real(2).render
    Real(Rational(1, 3)).show shouldBe Real(Rational(1, 3)).render
    Real.one.render shouldBe "1"
    Real(1).render shouldBe "1"
  }


  behavior of "realIsRing.parseString (#876)"
  it should "keep the fuzz of a fuzzy string" in {
    val expected = CoreNumber.parse("2.5(1)").get.fuzz
    expected shouldBe defined
    val result = realIsRing.parseString("2.5(1)")
    result.map(_.value) shouldBe Some(Rational(5, 2))
    result.flatMap(_.fuzz) shouldBe expected
  }
  it should "keep the fuzz of a starred string" in {
    val result = realIsRing.parseString("9.81*")
    result.flatMap(_.fuzz) shouldBe CoreNumber.parse("9.81*").get.fuzz
    result.flatMap(_.fuzz) shouldBe defined
  }
  it should "leave an exact string exact" in {
    realIsRing.parseString("2.5").flatMap(_.fuzz) shouldBe None
  }

  behavior of "toDecimal and approximate(digits) (#925)"

  it should "round a rational with no short decimal to the digits given, with half the last place as Box fuzz" in {
    // DERIVED: 1/3 = 0.333333|333..., so six significant digits are 0.333333, and half a unit in
    // the sixth place is 5E-7 (Fuzziness.halfLastPlace(6)).
    val x = Real(Rational(1, 3)).toDecimal(6)
    x.value shouldBe Rational(333333, 1000000)
    x.fuzz shouldBe Some(AbsoluteFuzz(5.0E-7, Box))
  }
  it should "round half-even, and upward where the next digit says so" in {
    // DERIVED: 2/3 = 0.666666|666... rounds up to 0.666667; 1/8 = 0.125 is a tie at two digits,
    // and half-even keeps the 2, so 0.12 with half a unit in the second place, 5E-3.
    Real(Rational(2, 3)).toDecimal(6).value shouldBe Rational(666667, 1000000)
    val eighth = Real(Rational(1, 8)).toDecimal(2)
    eighth.value shouldBe Rational(12, 100)
    eighth.fuzz shouldBe Some(AbsoluteFuzz(5.0E-3, Box))
  }
  it should "round to the left of the point where the value is large" in {
    // DERIVED: 123456789 to three digits is 123000000, whose last place is the millions, so the
    // fuzz is half a million.
    val x = Real(Rational(123456789)).toDecimal(3)
    x.value shouldBe Rational(123000000)
    x.fuzz shouldBe Some(AbsoluteFuzz(5.0E5, Box))
  }
  it should "leave a value whose decimal terminates within the digits exact" in {
    Real(Rational(1, 2)).toDecimal(17) shouldBe Real(Rational(1, 2))
    Real(Rational(1, 8)).toDecimal(3).isExact shouldBe true
  }
  it should "keep a coarser fuzz the value already carries" in {
    // DERIVED: a rounding of 5E-7 beside a fuzz of 0.01 is beyond a factor of ten, so the
    // combination keeps the 0.01.
    val x = Real(Rational(1, 3), Some(AbsoluteFuzz(0.01, Box)))().toDecimal(6)
    x.value shouldBe Rational(333333, 1000000)
    x.fuzz shouldBe Some(AbsoluteFuzz(0.01, Box))
  }
  it should "leave a value that is not finite as it is" in {
    Real.infinity.toDecimal(5) shouldBe Real.infinity
  }
  it should "refuse a width of no digits" in {
    an[IllegalArgumentException] should be thrownBy Real(Rational(1, 3)).toDecimal(0)
  }
  it should "approximate an exact rational to a decimal that fits" in {
    // DERIVED: as toDecimal(6) of 1/3, above, reached through RationalNumber.approximation(true).
    val x = RationalNumber(Rational(1, 3)).approximate(6)
    x.value shouldBe Rational(333333, 1000000)
    x.fuzz shouldBe Some(AbsoluteFuzz(5.0E-7, Box))
    WholeNumber(7).approximate(3) shouldBe Real(Rational(7))
  }
  it should "approximate an exact rational, unasked for a width, to the digits a Double carries" in {
    // DERIVED: IEEE754.SignificantDecimalDigits is 17, so 1/3 is seventeen 3s after the point, and
    // half a unit in the seventeenth place is 5E-18.
    val x = RationalNumber(Rational(1, 3)).approximate
    x.value shouldBe Rational(BigInt("33333333333333333"), BigInt(10).pow(17))
    x.fuzz shouldBe Some(AbsoluteFuzz(5.0E-18, Box))
    x.toDouble shouldBe 1.0 / 3
    RationalNumber(Rational(1, 2)).approximate shouldBe Real(Rational(1, 2))
  }
  it should "leave an approximation that is inexact already as it was" in {
    val angle = Angle(RationalNumber(Rational(1, 3)))
    angle.approximate shouldBe angle.approximation(true).get
  }
  it should "approximate a value with no rational form to the digits given" in {
    // Wolfram: N[Pi/3, 20] = 1.0471975511965976313; four digits are 1.047, and half a unit in
    // the third place, 5E-4, swamps the Double's own 1.6E-16.
    val x = Angle(RationalNumber(Rational(1, 3))).approximate(4)
    x.value shouldBe Rational(1047, 1000)
    x.fuzz shouldBe Some(AbsoluteFuzz(5.0E-4, Box))
  }

  behavior of "renderPlaces (#202)"

  // The Foucault pendulum's length, as FoucaultSpec computes it: 9.81* × (16.5* / 2𝛑)², whose fuzz is a Trapezoid.
  private val foucault = Real(Rational(676514577348514L, 10000000000000L), Some(RelativeFuzz(0.0065702900565285886, Trapezoid(0.08409785932721711))))()

  it should "render the Foucault length to the places and exponent asked for, as #202 wants" in {
    // DERIVED: the Trapezoid's standard uncertainty is 0.24 (its stated form in render's terms), so two places
    // state it as (24), one as (2), and none as (1), never (0); with exponent 1 the value is 6.765 tens.
    foucault.render shouldBe "67.6514577348514±0.66%"
    foucault.renderPlaces(2) shouldBe "67.65(24)"
    foucault.renderPlaces(1) shouldBe "67.7(2)"
    foucault.renderPlaces(0) shouldBe "68(1)"
    foucault.renderPlaces(3, 1) shouldBe "6.765(24)E+01"
  }

  it should "state a Box rounded up in brackets, and any other shape rounded to nearest in parentheses" in {
    // DERIVED: 9.810[12] is ±0.012, which is 1.2 hundredths, rounded up to [2]; 9.810(5) is σ = 0.005, half a
    // hundredth, rounded half-up to (1); in units of 10⁻¹ the value is 98.1 tenths.
    Eager("9.810[12]").asInstanceOf[Real].renderPlaces(2) shouldBe "9.81[2]"
    Eager("9.810[12]").asInstanceOf[Real].renderPlaces(4) shouldBe "9.8100[120]"
    Eager("9.810(5)").asInstanceOf[Real].renderPlaces(2) shouldBe "9.81(1)"
    Eager("9.81*").asInstanceOf[Real].renderPlaces(1, -1) shouldBe "98.1[1]E-01"
  }

  it should "write a value with no fuzz as it is, or rounded with an asterisk" in {
    // DERIVED: 5/2 is 2.500 exactly; 1/3 is not, so 0.333 is marked, reading back as ±0.0005.
    Real(Rational(5, 2), None)().renderPlaces(3) shouldBe "2.500"
    Real(Rational(1, 3), None)().renderPlaces(3) shouldBe "0.333*"
  }

  it should "read back what it renders" in {
    for (w <- Seq(foucault.renderPlaces(2), foucault.renderPlaces(3, 1), "9.81[2]", "98.1[1]E-01", "0.333*"))
      withClue(s"$w: ") {
        Eager.parse(w).isSuccess shouldBe true
      }
    Eager.parse(foucault.renderPlaces(3, 1)).map(_.asInstanceOf[Real].value) shouldBe Success(Rational(6765, 100))
  }

  it should "refuse a negative number of places" in {
    an[IllegalArgumentException] should be thrownBy foucault.renderPlaces(-1)
  }
}
