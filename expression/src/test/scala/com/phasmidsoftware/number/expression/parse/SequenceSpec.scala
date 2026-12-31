/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.core.CellReference.Resolver
import com.phasmidsoftware.number.algebra.core.{CellReference, Valuable}
import com.phasmidsoftware.number.algebra.eager.WholeNumber
import com.phasmidsoftware.number.algebra.grammar.{PlainGrammar, PlainRendering}
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.expression.expr.*
import org.scalatest.concurrent.TimeLimits.failAfter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import org.scalatest.time.SpanSugar.convertIntToGrainOfTime

import scala.util.{Success, Try}

/**
  * Sequences in the plain grammar: the primes, the Fibonacci numbers and the convergents of a continued fraction,
  * and the functions that take terms from them (#1101).
  */
class SequenceSpec extends AnyFlatSpec with should.Matchers {

  private val p = PlainParser

  private def value(w: String): Try[String] = p.apply(w).map(_.materialize.render)

  private def terms(w: String): Option[String] = p.apply(w).toOption.flatMap(Sequence.of).map(_.render)

  private def resolver(cells: (String, Valuable)*): Resolver = {
    val map = cells.toMap
    r => map.get(r.render)
  }

  behavior of "a named sequence"

  it should "show the primes and the Fibonacci numbers" in {
    // OEIS: A000040 and A000045, from F(1).
    terms("primes") shouldBe Some("2, 3, 5, 7, 11, 13, 17, 19, 23, 29, …")
    terms("fibonacci") shouldBe Some("1, 1, 2, 3, 5, 8, 13, 21, 34, 55, …")
  }
  it should "render as its formula, which reads back" in {
    for (w <- Seq("primes", "fibonacci", "take(primes, 5)", "term(fibonacci, 10)", "sum(primes, 4)", "convergents(𝛑)",
      "term(convergents(e), 3)", "bound(convergents(√2), 2)"))
      withClue(s"$w: ") {
        p.apply(w).map(_.render) shouldBe Success(w)
        p.apply(w).flatMap(x => p.apply(x.render)) shouldBe p.apply(w)
      }
  }
  it should "not materialize, since a sequence has no single value" in {
    value("primes").failed.map(_.getMessage) shouldBe
      Success("materialize: primes is a sequence, which has no single value: Sequence.of gives its terms")
    value("take(primes, 3)").isFailure shouldBe true
  }
  it should "show as many terms as fit in a width" in {
    // DERIVED: "2, 3, 5, 7, …" is 13 characters; "2, 3, 5, 7, 11, …" is 17.
    Sequence.primes.render(16) shouldBe "2, 3, 5, 7, …"
    Sequence.primes.render(17) shouldBe "2, 3, 5, 7, 11, …"
    Sequence.primes.render(2) shouldBe "##"
    p.apply("take(primes, 3)").toOption.flatMap(Sequence.of).map(_.render(40)) shouldBe Some("2, 3, 5")
  }

  behavior of "a function of a sequence"

  it should "take the nth term, from 1" in {
    // OEIS: A000040(10) = 29, A000040(100) = 541; A000045(50) = 12586269025.
    value("term(primes, 1)") shouldBe Success("2")
    value("term(primes, 10)") shouldBe Success("29")
    value("term(primes, 100)") shouldBe Success("541")
    value("term(fibonacci, 50)") shouldBe Success("12586269025")
  }
  it should "sum the first n terms" in {
    // OEIS: A007504(10) = 129, the sum of the first ten primes. DERIVED: F(1) + ... + F(n) = F(n + 2) - 1, so 143 for n = 10.
    value("sum(primes, 10)") shouldBe Success("129")
    value("sum(fibonacci, 10)") shouldBe Success("143")
    value("sum(primes, 0)") shouldBe Success("0")
  }
  it should "take the first n terms, as a sequence" in {
    terms("take(primes, 5)") shouldBe Some("2, 3, 5, 7, 11")
    value("term(take(primes, 5), 5)") shouldBe Success("11")
    value("term(take(primes, 5), 6)").isFailure shouldBe true
  }
  it should "be part of a formula" in {
    value("term(primes, 10) + 1") shouldBe Success("30")
    value("2 * term(fibonacci, 10)") shouldBe Success("110")
  }
  it should "fail at once, saying why, where an argument cannot be right" in {
    value("term(primes, 0)").failed.map(_.getMessage) shouldBe
      Success("materialize: term: 0 is not a whole number that can index a sequence")
    value("term(primes, 1.5)").failed.map(_.getMessage) shouldBe
      Success("materialize: term: 1.5 is not a whole number that can index a sequence")
    value("term(2, 3)").failed.map(_.getMessage) shouldBe Success("materialize: term: 2 is not a sequence")
  }
  it should "not hang on an infinite sequence" in {
    failAfter(10.seconds) {
      value("term(primes, 1000)") shouldBe Success("7919") // OEIS: A000040(1000) = 7919.
      terms("primes").isDefined shouldBe true
    }
  }

  behavior of "convergents"

  it should "give the convergents of the values whose continued fraction Number knows" in {
    // OEIS: A002485/A002486 (𝛑), A007676/A007677 (e), A001333/A000129 (√2), Fibonacci ratios (𝛗).
    terms("convergents(pi)") shouldBe Some("3, 22/7, 333/106, 355/113, 103993/33102, 104348/33215, 208341/66317, 312689/99532, 833719/265381, 1146408/364913, …")
    terms("convergents(e)") shouldBe Some("2, 3, 8/3, 11/4, 19/7, 87/32, 106/39, 193/71, 1264/465, 1457/536, …")
    terms("convergents(sqrt(2))") shouldBe Some("1, 3/2, 7/5, 17/12, 41/29, 99/70, 239/169, 577/408, 1393/985, 3363/2378, …")
    terms("convergents(√2)") shouldBe terms("convergents(sqrt(2))")
    terms("convergents(𝛗)") shouldBe Some("1, 2, 3/2, 5/3, 8/5, 13/8, 21/13, 34/21, 55/34, 89/55, …")
    // DERIVED: √3 = [1; 1, 2, 1, 2, ...] and √19 = [4; 2, 1, 3, 1, 2, 8, ...].
    terms("take(convergents(√3), 4)") shouldBe Some("1, 2, 5/3, 7/4")
    terms("take(convergents(√19), 4)") shouldBe Some("4, 9/2, 13/3, 48/11")
  }
  it should "give the finite convergents of an exact rational" in {
    // DERIVED: 3/4 = [0; 1, 3]; -3/4 = [-1; 4], whose first coefficient is the floor; 355/113 = [3; 7, 16].
    terms("convergents(0.75)") shouldBe Some("0, 1, 3/4")
    terms("convergents(-0.75)") shouldBe Some("-1, -3/4")
    terms("convergents(355/113)") shouldBe Some("3, 22/7, 355/113")
    terms("convergents(5)") shouldBe Some("5")
  }
  it should "give the nth convergent, as convergent(x, n) or term(convergents(x), n)" in {
    value("convergent(pi, 4)") shouldBe Success("355/113")
    p.apply("convergent(pi, 4)").map(_.render) shouldBe Success("term(convergents(𝛑), 4)")
  }
  it should "give the error bound of a convergent, separately" in {
    // DERIVED: the bound is the gap to the next convergent: |103993/33102 - 355/113| = 1/(113 × 33102) = 1/3740526.
    value("bound(convergents(pi), 4)") shouldBe Success("1/3740526")
    // DERIVED: the last convergent of a rational is the rational itself, so its bound is zero.
    value("bound(convergents(0.75), 3)") shouldBe Success("0")
    value("bound(primes, 1)").isFailure shouldBe true
  }
  it should "give the periodic convergents of any quadratic irrational (#1108)" in {
    // OEIS: A041008/A041009, √7 = [2; 1, 1, 1, 4, ...].
    terms("convergents(√7)") shouldBe Some("2, 3, 5/2, 8/3, 37/14, 45/17, 82/31, 127/48, 590/223, 717/271, …")
    // DERIVED: (1 + √13)/2 = [2; 3, 3, 3, ...], since it is 2 + 1/x where x = (3 + √13)/2 = [3; 3, 3, ...].
    terms("take(convergents((1+√13)/2), 4)") shouldBe Some("2, 7/3, 23/10, 76/33")
    // DERIVED: -√2 = [-2; 1, 1, 2, 2, ...], whose first coefficient is the floor, as for -3/4.
    terms("take(convergents(-√2), 5)") shouldBe Some("-2, -1, -3/2, -7/5, -17/12")
    // DERIVED: the bound is the gap to the next convergent: |3 - 2| = 1, and |8/3 - 5/2| = 1/6.
    value("bound(convergents(√7), 1)") shouldBe Success("1")
    value("bound(convergents(√7), 3)") shouldBe Success("⅙")
    value("convergent(sqrt(7), 9)") shouldBe Success("590/223")
  }
  it should "say so where it does not know a continued fraction" in {
    value("convergents(∛2)").failed.map(_.getMessage) shouldBe Success("materialize: no continued fraction is known for ∛2")
    value("convergents(1.5*)").isFailure shouldBe true
  }

  behavior of "a sequence in a cell"

  it should "be found through a reference, which the formula keeps" in {
    val cells = resolver("A1" -> PlainParser("primes").get, "B1" -> WholeNumber(10), "C1" -> PlainParser("take(fibonacci, 5)").get)
    val q = new PlainParser(cells)
    q.apply("term(A1, B1)").map(_.materialize.render) shouldBe Success("29")
    q.apply("term(A1, B1)").map(_.references) shouldBe Success(Set(CellReference("A1"), CellReference("B1")))
    q.apply("sum(C1, 5)").map(_.materialize.render) shouldBe Success("12")
    q.apply("term(A1, B1) + term(C1, 5)").map(_.materialize.render) shouldBe Success("34")
  }
  it should "fail, naming the reference, where it does not resolve" in {
    PlainParser("term(A1, 3)").map(_.materialize).failed.map(_.getMessage) shouldBe
      Success("materialize: unresolved references: A1")
  }
  it should "take the convergents of a cell's value, found when they are asked for (#1108)" in {
    // DERIVED: as above, for √7, 3/4 and 𝛗.
    val cells = resolver("A1" -> PlainParser("√7").get, "B1" -> PlainParser("0.75").get, "C1" -> PlainParser("(1+√5)/2").get)
    val q = new PlainParser(cells)
    q.apply("convergents(A1)").map(_.render) shouldBe Success("convergents(A1)")
    q.apply("convergents(A1)").map(_.references) shouldBe Success(Set(CellReference("A1")))
    q.apply("convergents(A1)").toOption.flatMap(Sequence.of).map(_.render) shouldBe
      Some("2, 3, 5/2, 8/3, 37/14, 45/17, 82/31, 127/48, 590/223, 717/271, …")
    q.apply("convergents(B1)").toOption.flatMap(Sequence.of).map(_.render) shouldBe Some("0, 1, 3/4")
    q.apply("take(convergents(C1), 5)").toOption.flatMap(Sequence.of).map(_.render) shouldBe Some("1, 2, 3/2, 5/3, 8/5")
    q.apply("term(convergents(A1), 9)").map(_.materialize.render) shouldBe Success("590/223")
    q.apply("convergents(A1)").map(_.materialize).isFailure shouldBe true
  }
  it should "give no convergents for a cell with no value, or none Number can find" in {
    PlainParser("convergents(A1)").toOption.flatMap(Sequence.of) shouldBe None
    PlainParser("term(convergents(A1), 2)").map(_.materialize).isFailure shouldBe true
  }

  behavior of "the plain rendering algebra"

  it should "write a sequence formula as the grammar reads it" in {
    val r = new PlainGrammar(using PlainRendering)
    r.parse("term(convergents(pi), 4) + sum(primes, 3)").map(_.text).get shouldBe "term(convergents(pi), 4) + sum(primes, 3)"
  }

  behavior of "Sequence"

  it should "give its terms exactly" in {
    Sequence.primes.term(4) shouldBe Some(Rational(7))
    Sequence.primes.term(0) shouldBe None
    Sequence.convergents("x", Rational(3, 4)).term(4) shouldBe None
    Sequence.convergents("x", Rational(3, 4)).bound(2) shouldBe Some(Rational(1, 4))
  }
  it should "be equal by its formula, without looking at its terms" in {
    failAfter(10.seconds) {
      Sequence.named("primes") shouldBe Some(Sequence.primes)
      (Sequence.primes == Sequence.fibonacci) shouldBe false
    }
  }
}
