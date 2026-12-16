/*
 * Tests for Cats Kernel instances: Rational/ExactNumber/Number
 */

package com.phasmidsoftware.number.cats

import cats.Show
import cats.instances.option.*
import cats.kernel.{Eq, Order, PartialOrder}
import cats.syntax.show.*
import com.phasmidsoftware.number.cats.CatsKernel.*
import com.phasmidsoftware.number.core.inner.{PureNumber, Radian, Rational, Value}
import com.phasmidsoftware.number.core.numerical.{Complex, ComplexCartesian, ComplexPolar, ExactNumber, Field, FuzzyNumber, Number, NumberLike, RealField}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Gaussian}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CatsKernelSpec extends AnyFlatSpec with Matchers {

  behavior of "Cats instances for Rational"

  it should "provide Eq/Order/Show for Rational" in {
    val r1: Option[Rational] = summon[Numeric[Rational]].parseString("3.1415927")
    val r2: Option[Rational] = Some(Rational(31415927, 10000000))
    val r3: Option[Rational] = Some(Rational(4))

    // Eq
    
    Eq[Option[Rational]].eqv(r1, r2) shouldBe true

    Eq[Option[Rational]].neqv(r1, r3) shouldBe true

    // Order
    Order[Option[Rational]].compare(r1, r2) shouldBe 0
    Order[Option[Rational]].lt(r1, r3) shouldBe true

    // Show
    r1.show should not be empty
    Rational(1, 2).show shouldBe "½"
  }

  it should "sort Rational via Cats Order (bridged to scala Ordering)" in {
    // Using Cats Order instance, bridge to scala.math.Ordering
    implicit val ordR: Ordering[Rational] = Order[Rational].toOrdering
    val r = List(Rational(1, 2), Rational(2, 3), Rational(1, 3))
    val x = r.sorted
    x.head shouldBe Rational(1, 3)
    x.tail.head shouldBe Rational(1, 2)
    x.last shouldBe Rational(2, 3)
  }

  behavior of "Cats instances for an exact Number"

  // NOTE until #330 these were Eq[ExactNumber] and Order[ExactNumber]. There is no such type now: an exact
  // number is a FuzzyNumber with no fuzz, and Number's own instances serve it.
  it should "provide Eq/PartialOrder/Show for an exact Number" in {
    val e1 = ExactNumber(Value.fromRational(Rational(1)), PureNumber)
    val e2 = ExactNumber(Value.fromRational(Rational(1)), PureNumber)
    val e3 = ExactNumber(Value.fromRational(Rational(2)), PureNumber)

    // Eq

    Eq[Number].eqv(e1, e2) shouldBe true
    Eq[Number].eqv(e1, e3) shouldBe false

    // PartialOrder
    PartialOrder[Number].partialCompare(e1, e2) shouldBe 0.0
    PartialOrder[Number].lt(e1, e3) shouldBe true

    // Show
    e1.show should not be empty
  }

  behavior of "Cats instances for Number"

  it should "provide PartialOrder/Eq/Show for Number" in {
    val n1: Number = Number(1)
    val n2: Number = Number(2)
    val n1b: Number = Number(1)

    // PartialOrder
    val po = PartialOrder[Number]
    po.partialCompare(n1, n1b).isNaN shouldBe false
    po.partialCompare(n1, n1b) shouldBe 0.0
    po.lteqv(n1, n2) shouldBe true

    // Eq (strict zero-difference, excluding NaN)
    Eq[Number].eqv(n1, n1b) shouldBe true
    Eq[Number].eqv(n1, n2) shouldBe false

    // Show
    n1.show should not be empty
  }

  it should "Eq[Number] structural: Fuzzy same triple are equal" in {
    val f1: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.1, Box)))
    val f2: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.1, Box)))
    Eq[Number].eqv(f1, f2) shouldBe true
  }

  it should "Eq[Number] essentially isSame" in {
    val a: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.1, Box)))
    val b: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.2, Box)))
    val c: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, None)
    Eq[Number].eqv(a, b) shouldBe true
    Eq[Number].eqv(a, c) shouldBe true
  }

  it should "Eq[Number] structural: different representation not equal" in {
    val x: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, None)
    val y: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), Radian, None)
    Eq[Number].eqv(x, y) shouldBe false
  }

  it should "Eq[Number]/PartialOrder[Number] respect Gaussian fuzz" in {
    val g1: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.1, Gaussian)))
    val g2: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.1, Gaussian)))
    val b1: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.1, Box)))
    val g3: Number = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(AbsoluteFuzz(0.2, Gaussian)))

    Eq[Number].eqv(g1, g2) shouldBe true
    Eq[Number].eqv(g1, b1) shouldBe true
    Eq[Number].eqv(g1, g3) shouldBe true

    val po = PartialOrder[Number]
    po.partialCompare(g1, b1) shouldBe 0.0
    po.partialCompare(g1, g2) shouldBe 0.0
  }

  it should "Eq[Number] structural: reflexive for Fuzzy" in {
    val z: Number = FuzzyNumber(Value.fromDouble(Some(2.0)), PureNumber, Some(AbsoluteFuzz(0.05, Box)))
    Eq[Number].eqv(z, z) shouldBe true
  }

  it should "Eq[Number] structural: NaN equals NaN" in {
    val n1: Number = Number.NaN
    val n2: Number = Number.NaN
    Eq[Number].eqv(n1, n2) shouldBe true
  }

  // ===== Field =====
  behavior of "Cats instances for Field"

  it should "provide PartialOrder/Eq/Show for Field" in {
    val f1: Field = RealField(Number.one)
    val f1b: Field = RealField(Number(1))
    val f2: Field = ComplexCartesian(Number.one, Number.zero)
    val f3: Field = ComplexPolar(Number.one, Number.zeroR, 1)

    // Eq
    Eq[Field].eqv(f1, f1b) shouldBe true
    Eq[Field].eqv(f2, f3) shouldBe true
    // RealField vs Complex are not structurally equal
    Eq[Field].eqv(f1, f2) shouldBe false

    // PartialOrder
//    val po = PartialOrder[Field]
//    po.partialCompare(f1, f1b) shouldBe 0.0
//    // For unequal Complex values, PartialOrder returns NaN (unordered)
//    po.partialCompare(f2, f4).isNaN shouldBe true

    // Show
    f1.show should not be empty
  }

  behavior of "the Show contract (#732)"

  // NOTE `0.785(16)` is the value that exposes this. Of the seventeen measured for #732 it was
  // the only one whose `show` differed from its `render` at all, so a test that happened to pick
  // any of the other sixteen would have reported that the two instances agreed.
  private val divergent: Number = Number("0.785(16)")

  // NOTE this is the premise of the three tests below, asserted rather than assumed: if a later
  // change to `FuzzyNumber.show` made the percentage form stop appearing here, the rest of this
  // block would pass while testing nothing at all.
  it should "still have a value whose show and render differ" in {
    divergent.render shouldBe "0.785(16)"
    divergent.show shouldBe "0.785±2%"
    divergent.show should not be divergent.render
  }

  // Until #732, Show[NumberLike] went through `show` and the other fifteen instances through
  // `render`, so which string you got was decided by the static type at the call site.
  it should "give the same string whether the value is typed as Number or as NumberLike" in {
    val asNumberLike: NumberLike = divergent
    Show[Number].show(divergent) shouldBe Show[NumberLike].show(asNumberLike)
  }

  it should "route through render and not through show" in {
    val asNumberLike: NumberLike = divergent
    Show[NumberLike].show(asNumberLike) shouldBe divergent.render
    Show[NumberLike].show(asNumberLike) should not be divergent.show
    Show[Number].show(divergent) shouldBe divergent.render
  }

  // The reason for the rule rather than a restatement of it: `render` is meant to be read back
  // and `show` is not. Measured over fourteen values for #732; this pins the one that diverges,
  // whose `show` form does not parse at all.
  it should "produce a string this library can parse back" in {
    val asNumberLike: NumberLike = divergent
    Number(Show[Number].show(divergent)) shouldBe divergent
    Number(Show[NumberLike].show(asNumberLike)) shouldBe divergent
    // The reason the rule is render: this is what Show used to emit for a NumberLike.
    a[Exception] should be thrownBy Number(divergent.show)
  }

  // NOTE `n.show` on a NumberLike is the METHOD, not `cats.syntax.show`: a member always wins
  // over an extension. So the `x.show should not be empty` assertions above exercise
  // `NumberLike.show` and would pass unchanged if these Show instances were deleted. Only
  // `Rational` reaches the syntax, not being a `NumberLike` since #653. Hence `Show[X].show(x)`
  // spelled out above, and this test to stop the distinction being quietly lost.
  it should "shadow cats show syntax with NumberLike's own method" in {
    divergent.show shouldBe "0.785±2%"
    Show[Number].show(divergent) shouldBe "0.785(16)"
  }

  behavior of "the one Show instance for NumberLike (#757)"

  // Until #757 this trait declared five Show instances of its own, each of them the same line as
  // `showNumberLike`. All five types are NumberLike, so one parameterized instance serves them.
  // NOTE what this test would have been before: five instances resolving to five declarations.
  // It is unchanged as source, which is the point -- a caller cannot tell, and could not then.
  it should "serve every type whose own instance is gone" in {
    val e = ExactNumber(Value.fromRational(Rational(1)), PureNumber)
    val n: Number = Number(1)
    val r: RealField = RealField(Number.one)
    val f: Field = RealField(Number.one)
    val c: Complex = ComplexCartesian(Number.one, Number.zero)

    Show[FuzzyNumber].show(e) shouldBe e.render
    Show[Number].show(n) shouldBe n.render
    Show[RealField].show(r) shouldBe r.render
    Show[Field].show(f) shouldBe f.render
    Show[Complex].show(c) shouldBe c.render
  }

  // NOTE this is the one that could have moved. `realShow` and `fieldShow` were instances of
  // DIFFERENT specificity for the same value, so which of the two a call site got was decided by
  // the static type -- the very shape of #732, sitting one import away from it, and harmless only
  // because both said `_.render`. There is one instance now and no decision to get wrong.
  it should "give one string for a RealField however it is typed" in {
    val r: RealField = RealField(divergent)
    val asField: Field = r

    Show[RealField].show(r) shouldBe Show[Field].show(asField)
    Show[Field].show(asField) shouldBe r.render
  }

  // NOTE `rationalShow` is the one instance in CatsKernel that survives #757, and it has to:
  // `Rational` stopped extending `NumberLike` at #653, so `showNumberLike` cannot serve it. If
  // this stops compiling, that instance has been deleted as though it were one of the five.
  it should "still need a separate instance for Rational" in {
    Show[Rational].show(Rational.half) shouldBe Rational.half.render
  }
}


