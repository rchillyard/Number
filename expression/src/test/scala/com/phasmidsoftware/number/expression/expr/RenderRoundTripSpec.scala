/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra
import com.phasmidsoftware.number.algebra.eager.Eager
import com.phasmidsoftware.number.algebra.grammar.PlainGrammar
import com.phasmidsoftware.number.core.inner.{PureNumber, Rational}
import com.phasmidsoftware.number.expression.expr.Expression.given
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.Try

/**
  * `Expression.render` read back by `PlainGrammar` (#828).
  *
  * #826 renders a product with its coefficient, surd, i and 𝛑 juxtaposed and its other factors
  * joined by a middle dot, and renders a cube root as ∛. PlainGrammar reads all of that, so a
  * rendered expression parses back to the same value. Values are compared numerically, because an
  * expression and its re-parse may materialize to different but equal forms: ∛40𝛑 and 10.744...
  */
class RenderRoundTripSpec extends AnyFlatSpec with should.Matchers {

  private val plain = new PlainGrammar[Expression]

  private def parse(w: String): Option[Expression] =
    Try(plain.parse(w)).toOption.filter(_.successful).map(_.get)

  private def value(e: Expression): (Double, Double) = {
    val c = Eager.eagerToField(e.materialize).asComplex.asCartesian
    (c.real.scale(PureNumber).toNominalDouble.get, c.imag.scale(PureNumber).toNominalDouble.get)
  }

  private def roundTrips(e: Expression): Assertion = {
    val rendered = e.render
    withClue(s"rendered as $rendered: ") {
      val parsed = parse(rendered)
      parsed shouldBe defined
      val (x1, y1) = value(e)
      val (x2, y2) = value(parsed.get)
      x2 shouldBe x1 +- 1E-9
      y2 shouldBe y1 +- 1E-9
    }
  }

  private val sqrt2 = BiFunction(Two, Half, Power)
  private val sqrt3 = BiFunction(Literal(algebra.eager.WholeNumber(3)), Half, Power)
  private val cbrt5 = BiFunction(Literal(algebra.eager.WholeNumber(5)), Literal(algebra.eager.RationalNumber(Rational(1, 3))), Power)

  behavior of "a rendered product, parsed back"

  it should "round-trip a juxtaposed coefficient, i and 𝛑" in {
    Seq(Pi / Two, I * Pi, I * Two, I.ln) foreach roundTrips
  }

  it should "round-trip a juxtaposed surd" in {
    Seq(sqrt2, BiFunction(Pi, sqrt2, Product), cbrt5, Aggregate(Product, Seq(Pi, cbrt5, Two)), Literal(algebra.eager.InversePower(4, 3))) foreach roundTrips
  }

  it should "round-trip factors joined by a middle dot" in {
    Seq(BiFunction(BiFunction(Pi, One, Sum), Two, Product), BiFunction(sqrt2, sqrt3, Product), BiFunction(E, cbrt5, Product), BiFunction(E, Pi, Product)) foreach roundTrips
  }

  it should "round-trip a power" in {
    roundTrips(BiFunction(BiFunction(Pi, One, Sum), Two, Power))
  }

  // NOTE 2 ∧ (i𝛑) does not materialize, so its round trip is checked by rendering.
  it should "round-trip a product inside a power" in {
    val x = BiFunction(Two, BiFunction(I, Pi, Product), Power)
    parse(x.render).map(_.render) shouldBe Some(x.render)
  }

  // NOTE ½√3i𝛑 reads back in that order, and √3 · i used to simplify to √-3, which times 𝛑
  // materialized to NaN (#830).
  it should "round-trip a coefficient, a surd, i and 𝛑 (#830)" in {
    val x = Aggregate(Product, Seq(Pi, sqrt3, I, Half))
    roundTrips(x)
    // DERIVED: ½·√3·π = 2.7206990463513265, imaginary.
    value(x) match {
      case (re, im) =>
        re shouldBe 0.0 +- 1E-12
        im shouldBe 2.7206990463513265 +- 1E-12
    }
  }

  it should "round-trip a coefficient kept outside a root (#828)" in {
    val root3 = Literal(algebra.eager.InversePower(2, 3))
    Seq(BiFunction(Two, root3, Product), BiFunction(Half, root3, Product), BiFunction(Half, I, Product)) foreach roundTrips
  }

  it should "round-trip a vulgar fraction, positive or negative (#835)" in {
    Seq(Rational(3, 4), Rational(-3, 4), Rational(-1, 3), Rational(-1, 2), Rational(-5, 8)) map
        (r => Literal(algebra.eager.RationalNumber(r))) foreach roundTrips
  }

  behavior of "PlainGrammar reading roots, dots and juxtaposition (#828)"

  it should "read a cube root in both forms, and a fourth root" in {
    // DERIVED: math.cbrt(5) and math.pow(3, 0.25).
    value(parse("∛5").get)._1 shouldBe math.cbrt(5) +- 1E-12
    value(parse("³√5").get)._1 shouldBe math.cbrt(5) +- 1E-12
    value(parse("∜3").get)._1 shouldBe math.pow(3, 0.25) +- 1E-12
  }

  it should "read the old and new forms of a cube root after a coefficient alike" in {
    // DERIVED: 2·∛5·π = ∛40·π.
    value(parse("2³√5𝛑").get)._1 shouldBe 2 * math.cbrt(5) * math.Pi +- 1E-9
    value(parse("2∛5𝛑").get)._1 shouldBe 2 * math.cbrt(5) * math.Pi +- 1E-9
  }

  it should "read a root sign with or without parentheses" in {
    value(parse("√2").get)._1 shouldBe math.sqrt(2) +- 1E-12
    value(parse("√(2)").get)._1 shouldBe math.sqrt(2) +- 1E-12
  }

  it should "read a middle dot, spaced or not, as times" in {
    value(parse("2·𝛑").get)._1 shouldBe 2 * math.Pi +- 1E-12
    value(parse("2 · 𝛑").get)._1 shouldBe 2 * math.Pi +- 1E-12
  }

  it should "read a power on a juxtaposed factor as binding to that factor" in {
    // DERIVED: 2·π².
    value(parse("2𝛑∧2").get)._1 shouldBe 2 * math.Pi * math.Pi +- 1E-9
  }

  it should "not read two juxtaposed numbers as a product" in {
    parse("2 3") shouldBe None
  }
}
