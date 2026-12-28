/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.core.CellReference.Resolver
import com.phasmidsoftware.number.algebra.core.{CellReference, Valuable}
import com.phasmidsoftware.number.algebra.eager.{RationalNumber, WholeNumber}
import com.phasmidsoftware.number.algebra.grammar.{LaTeXRendering, PlainRendering}
import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.expression.expr.*
import org.scalatest.concurrent.TimeLimits.failAfter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import org.scalatest.time.SpanSugar.convertIntToGrainOfTime

import scala.util.{Success, Try}

/**
  * Cell references: values defined outside an expression, looked up by a resolver that whoever
  * parses the formula supplies (#1037).
  */
class ExternalSpec extends AnyFlatSpec with should.Matchers {

  private val a1 = CellReference("A1")
  private val b2 = CellReference("B2")

  /**
    * A resolver over a fixed map of cells to values.
    */
  private def resolver(cells: (String, Valuable)*): Resolver = {
    val map = cells.toMap
    r => map.get(r.render)
  }

  behavior of "CellReference"

  it should "parse and render a reference" in {
    CellReference.parse("A2") shouldBe Some(CellReference(None, "A2"))
    CellReference.parse("ZZ100") shouldBe Some(CellReference(None, "ZZ100"))
    CellReference.parse("Sheet2!A2") shouldBe Some(CellReference(Some("Sheet2"), "A2"))
    CellReference.parse("Sheet2!A2").map(_.render) shouldBe Some("Sheet2!A2")
  }
  it should "not parse what is not a reference" in {
    CellReference.parse("A0") shouldBe None
    CellReference.parse("a2") shouldBe None
    CellReference.parse("ABC1") shouldBe None
    CellReference.parse("A") shouldBe None
    CellReference.parse("2") shouldBe None
    CellReference.parse("My Sheet!A2") shouldBe None
  }
  it should "order references with no sheet first, then by cell" in {
    Seq(CellReference(Some("S"), "A1"), b2, a1).sorted shouldBe Seq(a1, b2, CellReference(Some("S"), "A1"))
  }

  behavior of "PlainParser with references"

  it should "parse a reference as an External" in {
    PlainParser("A1") shouldBe Success(External.unresolved(a1))
    PlainParser("A1 + 1") shouldBe Success(BiFunction(External.unresolved(a1), One, Sum))
    PlainParser("A1+1") shouldBe Success(BiFunction(External.unresolved(a1), One, Sum))
    PlainParser("2*(A1)") shouldBe Success(BiFunction(Two, External.unresolved(a1), Product))
    PlainParser("Sheet2!B2").map(_.render) shouldBe Success("Sheet2!B2")
  }
  it should "read PI1 as a cell, not as pi times one" in {
    PlainParser("PI1") shouldBe Success(External.unresolved(CellReference("PI1")))
    PlainParser("pi") shouldBe Success(Pi)
  }
  it should "list the references in a formula" in {
    PlainParser("A1 * (B2 + A1) - Sheet2!A1").map(_.references) shouldBe
      Success(Set(a1, b2, CellReference(Some("Sheet2"), "A1")))
    PlainParser("1 + 2").map(_.references) shouldBe Success(Set.empty)
  }

  behavior of "External"

  it should "be equal whatever resolver it was given" in {
    val x = External(a1)(resolver("A1" -> WholeNumber(1)))
    val y = External(a1)(resolver("A1" -> WholeNumber(2)))
    x shouldBe y
    x.hashCode shouldBe y.hashCode
    x should not be External(b2)(CellReference.unresolved)
  }
  it should "simplify a reference minus itself to zero" in {
    new PlainParser(resolver("A1" -> WholeNumber(5)))("A1 - A1").map(_.simplify) shouldBe Success(Zero)
  }
  it should "keep a root over a product with a reference exact (#1040)" in {
    val parser = new PlainParser(resolver("A1" -> RationalNumber(Rational(3, 2))))
    parser("sqrt(A1 * 2)").map(_.materialize.render) shouldBe Success("√3")
    parser("(A1 * 2)^(1/2)").map(_.materialize.render) shouldBe Success("√3")
    parser("sqrt(A1 * 2)").map(_.simplify.references) shouldBe Success(Set(a1))
  }
  it should "not distribute a root over a product whose factors may both be negative (#1040)" in {
    new PlainParser(resolver("A1" -> WholeNumber(-1)))("sqrt(A1 * -4)").map(_.materialize) shouldBe Success(WholeNumber(2))
  }
  it should "not collapse a power of a power with a reference (#1041)" in {
    val parser = new PlainParser(resolver("A1" -> RationalNumber(Rational(-3, 2))))
    parser("(A1^2)^(1/2)").map(_.materialize) shouldBe Success(RationalNumber(Rational(3, 2)))
    parser("(A1^2)^(1/2)").map(_.simplify.references) shouldBe Success(Set(a1))
  }
  it should "keep a repeated reference when simplifying, not its value (#1042)" in {
    val parser = new PlainParser(resolver("A1" -> RationalNumber(Rational(-3, 2)), "B2" -> WholeNumber(5)))
    parser("A1 * A1").map(_.simplify) shouldBe Success(BiFunction(External.unresolved(a1), Two, Power))
    parser("A1 * A1").map(_.materialize) shouldBe Success(RationalNumber(Rational(9, 4)))
    parser("sqrt(A1 * A1)").map(_.simplify.references) shouldBe Success(Set(a1))
    parser("sqrt(A1 * A1)").map(_.materialize) shouldBe Success(RationalNumber(Rational(3, 2)))
  }
  it should "keep two references when simplifying their product (#1042)" in {
    val parser = new PlainParser(resolver("A1" -> RationalNumber(Rational(-3, 2)), "B2" -> WholeNumber(5)))
    parser("A1 * B2").map(_.simplify.references) shouldBe Success(Set(a1, b2))
    parser("A1 * B2").map(_.materialize) shouldBe Success(RationalNumber(Rational(-15, 2)))
  }
  it should "simplify (x + 1)·(x - 1) to x ∧ 2 - 1 where x is a reference, whatever its value (#1047)" in {
    val a4 = CellReference("A4")
    val expected = BiFunction(MinusOne, BiFunction(External.unresolved(a4), Two, Power), Sum)
    val sqrt3 = PlainParser("sqrt(3)").get.materialize
    for (parser <- Seq(PlainParser, new PlainParser(resolver("A4" -> sqrt3)), new PlainParser(resolver("A4" -> WholeNumber(5))))) {
      parser("(A4+1)*(A4-1)").map(_.simplify) shouldBe Success(expected)
      parser("(1+A4)*(A4-1)").map(_.simplify) shouldBe Success(expected)
    }
  }
  it should "materialize (1 + A4)·(A4 - 1) exactly where A4 is a square root (#1047)" in {
    val parser = new PlainParser(resolver("A4" -> PlainParser("sqrt(3)").get.materialize))
    parser("(1+A4)*(A4-1)").map(_.materialize) shouldBe Success(WholeNumber(2))
    parser("(A4+1)*(A4-1)").map(_.materialize) shouldBe Success(WholeNumber(2))
  }
  it should "evaluate a power of a reference to a square root where the sum asks a pure number (#1047)" in {
    val parser = new PlainParser(resolver("A4" -> PlainParser("sqrt(3)").get.materialize))
    parser("-1 + A4^2").map(_.materialize) shouldBe Success(WholeNumber(2))
    parser("A4^2 - 1").map(_.materialize) shouldBe Success(WholeNumber(2))
  }
  it should "not cancel two references by the values they have now (#1047)" in {
    val sqrt3 = PlainParser("sqrt(3)").get.materialize
    val parser = new PlainParser(resolver("A4" -> sqrt3, "B2" -> PlainParser("-sqrt(3)").get.materialize))
    parser("A4 + B2").map(_.simplify.references) shouldBe Success(Set(CellReference("A4"), b2))
  }
  it should "not fold a reference into the literals of a sum or product (#1049)" in {
    val parser = new PlainParser(resolver("A1" -> WholeNumber(2)))
    for (w <- Seq("A1 + 1 + 2", "1 + A1 + 2", "2 * A1 * 3")) {
      parser(w).map(_.simplify.references) shouldBe Success(Set(a1))
    }
    parser("A1 + 1 + 2").map(_.materialize) shouldBe Success(WholeNumber(5))
    parser("2 * A1 * 3").map(_.materialize) shouldBe Success(WholeNumber(12))
  }
  it should "keep the reference when simplifying, not its value" in {
    val parsed = new PlainParser(resolver("A1" -> WholeNumber(2)))("A1 + 1")
    parsed.map(_.simplify.references) shouldBe Success(Set(a1))
  }
  it should "materialize through the resolver" in {
    new PlainParser(resolver("A1" -> WholeNumber(2)))("A1 + 1").map(_.materialize) shouldBe Success(WholeNumber(3))
    new PlainParser(resolver("A1" -> WholeNumber(2), "B2" -> WholeNumber(5)))("A1 * B2").map(_.materialize) shouldBe Success(WholeNumber(10))
  }
  it should "materialize a reference whose value is another formula" in {
    lazy val parser: PlainParser = new PlainParser(cells)
    lazy val cells: Resolver = {
      case CellReference(None, "A1") => parser("B2 * 2").toOption
      case CellReference(None, "B2") => Some(WholeNumber(3))
      case _ => None
    }
    parser("A1 + 1").map(_.materialize) shouldBe Success(WholeNumber(7))
  }
  it should "name the unresolved references when it cannot materialize" in {
    val result = PlainParser("A1 + B2 * A1").flatMap(x => Try(x.materialize))
    result.isFailure shouldBe true
    result.failed.get.getMessage shouldBe "materialize: unresolved references: A1, B2"
  }
  it should "terminate on a circular reference when the resolver keeps track of what it resolves" in {
    // NOTE the library does not detect a cycle. This is the pattern a sheet uses: resolve to an
    // eager value, materialized while the cell is marked as being resolved.
    val formulas = Map("A1" -> "B2 + 1", "B2" -> "A1 + 1")
    var resolving = Set.empty[CellReference]
    lazy val parser: PlainParser = new PlainParser(cells)
    lazy val cells: Resolver = r =>
      if resolving.contains(r) then None
      else formulas.get(r.render).flatMap { w =>
        resolving += r
        try parser(w).flatMap(x => Try(x.materialize)).toOption
        finally resolving -= r
      }
    failAfter(5.seconds) {
      val result = parser("A1").flatMap(x => Try(x.materialize))
      result.isFailure shouldBe true
      result.failed.get.getMessage shouldBe "materialize: unresolved references: A1"
    }
  }

  behavior of "References in LaTeX"

  it should "parse \\mathrm{A1} as a reference" in {
    LaTeXParser.parse("""\mathrm{A1}""").get shouldBe External.unresolved(a1)
    LaTeXParser.parse("""\mathrm{Sheet2!B2}""").get shouldBe External.unresolved(CellReference(Some("Sheet2"), "B2"))
    LaTeXParser.parse("""\mathrm{e}""").get shouldBe E
  }
  it should "materialize a LaTeX formula through the resolver" in {
    val parser = new LaTeXParser(resolver("A1" -> WholeNumber(4)))
    parser.parse("""\sqrt{\mathrm{A1}}""").get.materialize shouldBe WholeNumber(2)
  }
  it should "write a reference as LaTeX, and a formula with one as a formula" in {
    (External.unresolved(a1): Expression).toLatex shouldBe """\mathrm{A1}"""
    new PlainParser(resolver("A1" -> WholeNumber(2)))("A1 + 1").get.toLatex should include("""\mathrm{A1}""")
  }

  behavior of "The renderings"

  it should "write a reference that the grammars read back" in {
    val r = CellReference(Some("Sheet2"), "A2")
    PlainRendering.reference(r).text shouldBe "Sheet2!A2"
    LaTeXRendering.reference(r).text shouldBe """\mathrm{Sheet2!A2}"""
    PlainParser(PlainRendering.reference(r).text) shouldBe Success(External.unresolved(r))
    LaTeXParser.parse(LaTeXRendering.reference(r).text).get shouldBe External.unresolved(r)
  }
}
