/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.core.CellReference.Resolver
import com.phasmidsoftware.number.algebra.core.{CellReference, Valuable}
import com.phasmidsoftware.number.algebra.eager.{Eager, RationalNumber, Real, WholeNumber}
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

  behavior of "External's properties (#1051)"

  private val sqrt3: Valuable = PlainParser("sqrt(3)").get.materialize

  /**
    * The reference A1, resolving to `value`, or to nothing.
    */
  private def a1Is(value: Option[Valuable]): External = External(a1)(r => if r == a1 then value else None)

  it should "describe the value it has now" in {
    val exact = a1Is(Some(sqrt3))
    (exact.isExact, exact.isZero, exact.isUnity, exact.signum) shouldBe(true, false, false, 1)
    a1Is(Some(WholeNumber(0))).isZero shouldBe true
    a1Is(Some(WholeNumber(1))).isUnity shouldBe true
    a1Is(Some(WholeNumber(-2))).signum shouldBe -1
    a1Is(Some(Real(1.5, 0.1))).isExact shouldBe false
  }
  it should "describe a value with no value as unknown" in {
    val none = a1Is(None)
    (none.isExact, none.isZero, none.isUnity, none.signum) shouldBe(false, false, false, 0)
    none.maybeDouble shouldBe None
    none.maybeRep(com.phasmidsoftware.number.algebra.core.AnyContext) shouldBe None
  }
  it should "give a Double for an exact pure number only" in {
    a1Is(Some(WholeNumber(2))).maybeDouble shouldBe Some(2.0)
    a1Is(Some(sqrt3)).maybeDouble shouldBe None
    a1Is(Some(Real(1.5, 0.1))).maybeDouble shouldBe None
  }
  it should "not apply an identity rule by the value a reference has now" in {
    for (v <- Seq(WholeNumber(0), WholeNumber(1))) {
      val parser = new PlainParser(resolver("A1" -> v))
      parser("A1 * B2").map(_.simplify.references) shouldBe Success(Set(a1, b2))
      parser("A1 + B2").map(_.simplify.references) shouldBe Success(Set(a1, b2))
      parser("A1 ^ B2").map(_.simplify.references) shouldBe Success(Set(a1, b2))
      parser("B2 ^ A1").map(_.simplify.references) shouldBe Success(Set(a1, b2))
      // NOTE B2 has no value, so neither has the formula: it is not 0 (or B2) because A1 is 0 (or 1).
      parser("A1 * B2").map(_.materialize).isFailure shouldBe true
    }
  }
  it should "not apply an identity rule by the value of a formula with references" in {
    val parser = new PlainParser(resolver("A1" -> WholeNumber(2), "B2" -> WholeNumber(2)))
    parser("(A1 - B2) * C3").map(_.simplify.references) shouldBe Success(Set(a1, b2, CellReference("C3")))
    parser("(A1 - B2) * C3").map(_.materialize).isFailure shouldBe true
  }
  it should "still cancel a reference less itself where its value is exact" in {
    new PlainParser(resolver("A1" -> sqrt3))("A1 - A1").map(_.simplify) shouldBe Success(Zero)
    new PlainParser(resolver("A1" -> WholeNumber(5)))("A1 - A1").map(_.simplify) shouldBe Success(Zero)
  }
  it should "materialize a product with an exact repeated reference" in {
    val parser = new PlainParser(resolver("A1" -> WholeNumber(3)))
    parser("2 * A1 * A1").map(_.materialize) shouldBe Success(WholeNumber(18))
    parser("2 * A1 * A1").map(_.simplify.references) shouldBe Success(Set(a1))
    new PlainParser(resolver("A1" -> sqrt3))("A1 * A1").map(_.materialize) shouldBe Success(WholeNumber(3))
  }

  behavior of "A sum of a rational and a reference to a square root (#1053)"

  it should "materialize to the exact value the written-out formula has" in {
    val parser = new PlainParser(resolver("A4" -> sqrt3))
    for (w <- Seq("1 + A4", "A4 + 1", "A4 - 1", "1 - A4", "1/2 + A4", "(1 + A4) + 1", "(1 + A4) * 2")) {
      // NOTE the same value, though not always the same case class: the written-out base is RationalNumber(1), this one WholeNumber(1).
      def describe(x: Valuable) = (x.getClass, x.render, x.isExact)
      val expected = PlainParser(w.replace("A4", "sqrt(3)")).map(e => describe(e.materialize))
      expected.map(_._3) shouldBe Success(true)
      parser(w).map(e => describe(e.materialize)) shouldBe expected
    }
  }
  it should "multiply such sums exactly" in {
    val parser = new PlainParser(resolver("A4" -> sqrt3))
    parser("(1 + A4) * (1 - A4)").map(_.materialize) shouldBe Success(WholeNumber(-2))
    parser("(1 + A4) * (A4 - 1)").map(_.materialize) shouldBe Success(WholeNumber(2))
  }
  it should "still keep the reference in the simplified formula" in {
    new PlainParser(resolver("A4" -> sqrt3))("1 + A4").map(_.simplify.references) shouldBe Success(Set(CellReference("A4")))
  }
  it should "not make a sum of a rational and an approximate value exact" in {
    new PlainParser(resolver("A4" -> Real(1.5, 0.1)))("1 + A4").map(_.materialize.isExact) shouldBe Success(false)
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

  behavior of "A reference to a square root times a whole number (#1060, #1063)"

  it should "multiply exactly, in either order" in {
    // NOTE an unnormalized √9, as a resolver may give it: it used to come out as 2³ = 8 (#1063).
    val parser = new PlainParser(resolver("A1" -> WholeNumber(9).squareRoot, "A2" -> WholeNumber(3).squareRoot, "A3" -> WholeNumber(2)))
    def describe(w: String) = parser(w).map(_.materialize).map(x => (x.getClass.getSimpleName, x.render, x.isExact))
    for (w <- Seq("A1*2", "2*A1", "A1*A3", "A3*A1"))
      describe(w) shouldBe Success(("WholeNumber", "6", true))
    // DERIVED: 2√3 = √12.
    for (w <- Seq("A2*2", "2*A2", "A2*A3", "A3*A2"))
      describe(w) shouldBe Success(("InversePower", "√12", true))
  }

  behavior of "Two references with the same value (#1059)"

  /**
    * The class, rendering and exactness of what a formula materializes to, with each of `cells` given its value
    * as the written-out formula `w` materializes.
    */
  private def withValues(formula: String, cells: (String, String)*): scala.util.Try[(String, String, Boolean)] = {
    val values = cells.map { case (k, w) => k -> (PlainParser(w).get.materialize: Valuable) }
    new PlainParser(resolver(values *))(formula).map(_.materialize).map(x => (x.getClass.getSimpleName, x.render, x.isExact))
  }

  it should "combine e and e exactly, as the written-out formula does" in {
    withValues("A5 - A6", "A5" -> "e", "A6" -> "e^1") shouldBe Success(("WholeNumber", "0", true))
    withValues("A5 - A6", "A5" -> "e", "A6" -> "e") shouldBe Success(("WholeNumber", "0", true))
    withValues("A5 / A6", "A5" -> "e", "A6" -> "e") shouldBe Success(("WholeNumber", "1", true))
    withValues("A5 - A6 + 1", "A5" -> "e", "A6" -> "e") shouldBe Success(("WholeNumber", "1", true))
  }
  it should "divide a root by the same root exactly" in {
    withValues("A5 / A6", "A5" -> "sqrt(2)", "A6" -> "sqrt(2)") shouldBe Success(("WholeNumber", "1", true))
  }
  it should "still add rationals exactly" in {
    withValues("A5 + A6", "A5" -> "1/3", "A6" -> "1/3").map(_._2) shouldBe Success("⅔")
  }
  it should "still give #1053's exact sums and products" in {
    withValues("1 + A4", "A4" -> "sqrt(3)").map(_._3) shouldBe Success(true)
    // DERIVED: (1 + √3)(√3 - 1) = 3 - 1 = 2.
    withValues("(1 + A4) * (A4 - 1)", "A4" -> "sqrt(3)").map(_._2) shouldBe Success("2")
  }
  it should "still fail on a reference that does not resolve, though another is zero" in {
    new PlainParser(resolver("A1" -> WholeNumber(0)))("A1 * B2").map(_.materialize).isFailure shouldBe true
  }
  it should "keep the formula symbolic" in {
    val x = new PlainParser(resolver("A5" -> Eager.e, "A6" -> Eager.e))("A5 - A6").get
    x.materialize shouldBe WholeNumber(0)
    x.simplify.references.map(_.render) shouldBe Set("A5", "A6")
    x.references.map(_.render) shouldBe Set("A5", "A6")
  }

  behavior of "The reciprocal of a reference to a quadratic value (#1091)"

  it should "be exact, as the written-out formula is" in {
    // DERIVED: 1/𝛗 = 𝛗 - 1 = (-1 + √5)/2; 2/𝛗 = 2𝛗 - 2 = -1 + √5; 1/(1 + 𝛗) = 1/𝛗² = 2 - 𝛗 = (3 - √5)/2.
    // Rendered over a common denominator since #1085, where they were (-½ + √1.25) and (1.5 - √1.25).
    for ((formula, expected) <- Seq("1/B22" -> "(-1 + √5)/2", "B22^-1" -> "(-1 + √5)/2", "2/B22" -> "(-1 + √5)", "1/(1+B22)" -> "(3 - √5)/2"))
      withClue(s"$formula: ") {
        withValues(formula, "B22" -> "𝛗") shouldBe Success(("QuadraticSolution", expected, true))
        withValues(formula.replace("B22", "𝛗")).map(_._2) shouldBe Success(expected)
      }
  }
  it should "be exact for any real quadratic value" in {
    // DERIVED: the conjugate over the norm: 1/(1 + √2) = √2 - 1; 1/(2 + √3) = 2 - √3, the norm being 1 for each.
    withValues("1/A1", "A1" -> "1+sqrt(2)") shouldBe Success(("QuadraticSolution", "(-1 + √2)", true))
    withValues("1/A1", "A1" -> "sqrt(2)-1") shouldBe Success(("QuadraticSolution", "(1 + √2)", true))
    withValues("1/A1", "A1" -> "2+sqrt(3)") shouldBe Success(("QuadraticSolution", "(2 - √3)", true))
  }

  behavior of "A reference stands as a variable (#1083)"

  /**
    * Parsers in which A1 has no value, a fuzzy value, and the values 0, 1 and √3.
    */
  private def parsersForA1: Seq[PlainParser] =
    Seq(PlainParser, new PlainParser(resolver("A1" -> Real(1.5, 0.1))), new PlainParser(resolver("A1" -> WholeNumber(0))),
      new PlainParser(resolver("A1" -> WholeNumber(1))), new PlainParser(resolver("A1" -> sqrt3)))

  it should "simplify the same whatever value the reference has now" in {
    // NOTE Robin on #1083: a reference is mutable, so it is never simplified by its value.
    for ((w, x) <- Seq("A1 * B2" -> "A1·B2", "A1 + B2" -> "A1 + B2", "A1 ^ B2" -> "(A1 ∧ B2)", "B2 ^ A1" -> "(B2 ∧ A1)",
      "sqrt(A1 * A1)" -> "((A1 ∧ 2) ∧ ½)", "(A1 ^ 2) ^ (1/2)" -> "((A1 ∧ 2) ∧ ½)"); parser <- parsersForA1)
      withClue(s"$w: ") {
        parser(w).map(_.simplify.render) shouldBe Success(x)
      }
  }
  it should "apply an identity that holds for any value" in {
    // DERIVED: each holds for every finite value of A1 and B2.
    for ((w, x) <- Seq("A1 - A1" -> "0", "A1 + 0" -> "A1", "A1 * 1" -> "A1", "A1 ^ 1" -> "A1", "-(-A1)" -> "A1", "A1 + A1" -> "2·A1",
      "A1 * A1" -> "(A1 ∧ 2)", "2 * A1 * 3" -> "6·A1", "(A1 + B2) - (A1 + B2)" -> "0", "A1 * B2 - B2 * A1" -> "0"); parser <- parsersForA1)
      withClue(s"$w: ") {
        parser(w).map(_.simplify.render) shouldBe Success(x)
      }
  }
  it should "cancel a reference by division, by convention, though not where it is 0" in {
    // NOTE Robin on #1083: x/x is 1, as it is in other algebra systems; with A1 = 0 the written-out 0/0 fails.
    for (parser <- parsersForA1)
      parser("A1 / A1").map(_.simplify) shouldBe Success(One)
    new PlainParser(resolver("A1" -> WholeNumber(0)))("A1 / A1").map(_.materialize) shouldBe Success(WholeNumber(1))
    PlainParser("0 / 0").map(_.materialize).isFailure shouldBe true
  }
}
