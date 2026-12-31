/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.core.CellReference.Resolver
import com.phasmidsoftware.number.algebra.core.{CellReference, Valuable}
import com.phasmidsoftware.number.algebra.eager.Real
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Rational}
import com.phasmidsoftware.number.expression.expr.*
import org.scalatest.concurrent.TimeLimits.failAfter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import org.scalatest.time.SpanSugar.convertIntToGrainOfTime

import scala.util.{Success, Try}

/**
  * Series in the plain grammar: the Taylor series of sin, cos and exp, the series of a sequence, and limit (#1113).
  */
class SeriesSpec extends AnyFlatSpec with should.Matchers {

  private val p = PlainParser

  private def value(w: String): Try[String] = p.apply(w).map(_.materialize.render)

  private def terms(w: String): Option[String] = p.apply(w).toOption.flatMap(Summation.of).map(_.render)

  private def resolver(cells: (String, Valuable)*): Resolver = {
    val map = cells.toMap
    r => map.get(r.render)
  }

  // The value and the absolute fuzz of a limit.
  private def limit(w: String): Option[(Double, Double)] = p.apply(w).toOption.map(_.materialize).collect {
    case r: Real => (r.value.toDouble, r.fuzz.flatMap(_.normalize(r.value.toDouble, relative = false)).collect { case AbsoluteFuzz(m: Double, _) => m }.getOrElse(0.0))
  }

  behavior of "a Taylor series"

  it should "give its terms exactly where a and x are exact, leaving out the zero terms" in {
    // DERIVED: sin x = x - x³/6 + x⁵/120 - x⁷/5040; at ½ these are ½, -1/48, 1/3840, -1/645120.
    terms("take(taylor(sin, 0, 1/2), 4)") shouldBe Some("1/2, -1/48, 1/3840, -1/645120")
    // DERIVED: cos x = 1 - x²/2 + x⁴/24 - x⁶/720; at ½ these are 1, -1/8, 1/384, -1/46080.
    terms("take(taylor(cos, 0, 1/2), 4)") shouldBe Some("1, -1/8, 1/384, -1/46080")
    // DERIVED: eˣ at 1 is the sum of 1/k!.
    terms("take(taylor(exp, 0, 1), 5)") shouldBe Some("1, 1, 1/2, 1/6, 1/24")
  }

  it should "count its terms from 1, as a sequence does (Robin, #1113)" in {
    value("term(taylor(sin, 0, 1/2), 1)") shouldBe Success("½")
    value("term(taylor(sin, 0, 1/2), 2)") shouldBe Success("-1/48")
    // DERIVED: ½ - 1/48 = 23/48; 1 + 1 + ½ + ⅙ + 1/24 = 65/24.
    value("sum(taylor(sin, 0, 1/2), 2)") shouldBe Success("23/48")
    value("sum(taylor(exp, 0, 1), 5)") shouldBe Success("65/24")
  }

  it should "sum to a tolerance, with the remainder as its fuzz, as the issue's example asks" in {
    // DERIVED: sin(𝛑/6) = ½; the fuzz is the Lagrange remainder, at most half the tolerance, plus the terms' own.
    val Some((x, fuzz)) = limit("limit(taylor(sin, 0, pi/6), 10^-10)"): @unchecked
    math.abs(x - 0.5) should be < 1E-10
    fuzz should be < 1E-10
    // Wolfram: N[E, 17] = 2.7182818284590452
    val Some((y, fuzzE)) = limit("limit(taylor(exp, 0, 1), 10^-12)"): @unchecked
    math.abs(y - 2.7182818284590452) should be < 1E-12
    fuzzE should be < 1E-12
    // Wolfram: Cos[1] = 0.54030230586813972
    val Some((z, _)) = limit("limit(taylor(cos, 0, 1), 10^-12)"): @unchecked
    math.abs(z - 0.54030230586813972) should be < 1E-12
  }

  it should "sum about a point other than zero" in {
    // Wolfram: Sin[1] = 0.84147098480789651; the series about 1/2 has no zero terms.
    val Some((x, _)) = limit("limit(taylor(sin, 1/2, 1), 10^-10)"): @unchecked
    math.abs(x - 0.84147098480789651) should be < 1E-10
  }

  it should "render as its formula, which reads back, and not materialize" in {
    val w = p.apply("taylor(sin, 0, 1/2)").map(_.render)
    w shouldBe Success("taylor(sin, 0, ½)")
    w.flatMap(p.apply).map(_.render) shouldBe w
    value("taylor(sin, 0, 1/2)").failed.map(_.getMessage.contains("is a series")) shouldBe Success(true)
  }

  it should "show as many terms as fit in a width, and not hang" in {
    failAfter(10.seconds) {
      p.apply("taylor(exp, 0, 1)").toOption.flatMap(Summation.of).map(_.render(12)) shouldBe Some("1, 1, 1/2, …")
    }
  }

  it should "refuse a function it has no series for, and a tolerance that is not positive" in {
    p.apply("taylor(tan, 0, 1)").isFailure shouldBe true
    value("limit(taylor(sin, 0, 1), 0)").isFailure shouldBe true
    value("limit(primes, 10^-3)").isFailure shouldBe true
  }

  behavior of "the series of a sequence"

  it should "sum a finite sequence exactly" in {
    // OEIS: A000040, 2 + 3 + 5 + 7 + 11 = 28.
    value("limit(series(take(primes, 5)), 10^-3)") shouldBe Success("28")
    value("sum(series(take(primes, 5)), 3)") shouldBe Success("10")
    terms("series(take(fibonacci, 5))") shouldBe Some("1, 1, 2, 3, 5")
  }

  it should "have no limit where the sequence is infinite, since its remainder is not known" in {
    value("limit(series(primes), 10^-3)").failed.map(_.getMessage.contains("is not a series whose remainder is known")) shouldBe Success(true)
    value("series(2)").isFailure shouldBe true
  }

  behavior of "a series in a cell"

  it should "keep a reference, and find the series from the cell's value when it is asked for" in {
    // DERIVED: sin(𝛑/6) = ½.
    val q = new PlainParser(resolver("A1" -> PlainParser("pi/6").get, "B1" -> PlainParser("taylor(exp, 0, 1)").get))
    q.apply("limit(taylor(sin, 0, A1), 10^-10)").map(_.references) shouldBe Success(Set(CellReference("A1")))
    q.apply("limit(taylor(sin, 0, A1), 10^-10)").map(_.materialize).collect { case r: Real => math.abs(r.value.toDouble - 0.5) < 1E-10 } shouldBe Success(true)
    q.apply("sum(B1, 5)").map(_.materialize.render) shouldBe Success("65/24")
  }

  it should "give exact rationals as Rational" in {
    Summation.of(p.apply("taylor(sin, 0, 1/2)").get).flatMap(_.term(2)).map(_.value) shouldBe Some(Rational(-1, 48))
  }
}
