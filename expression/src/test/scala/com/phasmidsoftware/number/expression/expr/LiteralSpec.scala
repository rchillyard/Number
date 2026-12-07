/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.eager.{RationalNumber, Real, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class LiteralSpec extends AnyFlatSpec with should.Matchers {

  behavior of "Literal"

  it should "create from WholeNumber" in {
    val lit = Literal(WholeNumber(5))
    lit.value shouldBe WholeNumber(5)
  }

  it should "create from RationalNumber" in {
    val lit = Literal(RationalNumber(3, 2))
    lit.value shouldBe RationalNumber(3, 2)
  }

  it should "normalize to its underlying number" in {
    Literal(WholeNumber(5)).normalize shouldBe WholeNumber(5)
    Literal(RationalNumber(4, 2)).normalize shouldBe WholeNumber(2)
    Literal(RationalNumber(3, 2)).normalize shouldBe RationalNumber(3, 2)
  }

  it should "render correctly" in {
    Literal(WholeNumber(5)).render shouldBe "5"
    Literal(RationalNumber(3, 2)).render shouldBe "1.5"
  }

  it should "materialize to Some of its number" in {
    Literal(WholeNumber(5)).materialize shouldBe WholeNumber(5)
    Literal(RationalNumber(3, 2)).materialize shouldBe RationalNumber(3, 2)
  }

  it should "have correct isAtomic" in {
    Literal(WholeNumber(5)).isAtomic shouldBe true
  }

  // NOTE (#724) `==` compares the REPRESENTATION and `===` the QUANTITY. These pairs are the same
  // quantity written two ways, so they are `===` and not `==` -- and the point of the division is
  // that a hash can follow the first and cannot follow the second.
  behavior of "ValueExpression equals and hashCode (#724)"

  private val sameQuantityDifferentRepresentation: Seq[(String, Expression, Expression)] = Seq(
    ("Literal(Real) and the named constant Two", Literal(Real(Rational(2))), Two),
    ("Literal(Real) and Literal(WholeNumber)", Literal(Real(Rational(5))), Literal(WholeNumber(5))),
    ("Literal(Real) and Literal(RationalNumber)", Literal(Real(Rational(3, 2))), Literal(RationalNumber(3, 2))),
    ("UniFunction over each of a pair", UniFunction(Literal(Real(Rational(2))), Negate), UniFunction(Two, Negate)),
    ("BiFunction over a pair", BiFunction(Literal(Real(Rational(2))), Literal(WholeNumber(7)), Sum), BiFunction(Two, Literal(WholeNumber(7)), Sum)),
    ("BiFunction nested over a pair",
      BiFunction(BiFunction(Literal(Real(Rational(2))), Literal(WholeNumber(7)), Product), Literal(WholeNumber(7)), Sum),
      BiFunction(BiFunction(Two, Literal(WholeNumber(7)), Product), Literal(WholeNumber(7)), Sum))
  )

  it should "treat a different representation as unequal but equivalent" in {
    sameQuantityDifferentRepresentation foreach {
      case (what, x, y) =>
        withClue(s"$what: ") {
          (x == y) shouldBe false
          Eq[Expression].eqv(x, y) shouldBe true
        }
    }
  }

  // NOTE the padding is the point, and four is the number that matters. Scala's immutable Set and
  // Map are specialised classes up to four elements and compare with `equals` alone; at five they
  // become hash tries and consult `hashCode`. Before #724 these held at size two and changed their
  // answer at size six -- the same key found or not found according to how many others there were.
  // Now `equals` and `hashCode` follow the same relation, so the size cannot matter either way.
  private val padding: Seq[Expression] =
    Seq(Literal(WholeNumber(7)), Literal(WholeNumber(8)), Literal(WholeNumber(9)), Literal(WholeNumber(10)))

  it should "give a hashed Set the same answer at any size" in {
    sameQuantityDifferentRepresentation foreach {
      case (what, x, y) =>
        withClue(s"$what: ") {
          Set[Expression](x, y).size shouldBe 2
          (padding.toSet[Expression] + x + y).size shouldBe padding.size + 2
        }
    }
  }

  it should "give a hashed Map the same answer at any size" in {
    sameQuantityDifferentRepresentation foreach {
      case (what, x, y) =>
        withClue(s"$what: ") {
          Map[Expression, String](x -> "found").get(y) shouldBe None
          (padding.map(_ -> "pad").toMap[Expression, String] + (x -> "found")).get(y) shouldBe None
        }
    }
  }

  // NOTE an equal representation must still hash alike, which is the half of the contract that
  // says anything at all. `Literal(v)` and `ValueExpression(v)` differ in `maybeName` and are
  // equal, so this is not merely asserting reflexivity.
  it should "hash equal representations alike" in {
    val pairs = Seq(
      (Literal(WholeNumber(5)): Expression, ValueExpression(WholeNumber(5))),
      (Literal(Real(Rational(3, 2))): Expression, ValueExpression(Real(Rational(3, 2)))),
      (UniFunction(Literal(WholeNumber(5)), Negate), UniFunction(ValueExpression(WholeNumber(5)), Negate))
    )
    pairs foreach {
      case (x, y) =>
        (x == y) shouldBe true
        x.## shouldBe y.##
        (padding.toSet[Expression] + x + y).size shouldBe padding.size + 1
    }
  }

  // NOTE #612 fixed the COMMUTATIVE axis of BiFunction's hash: it combines the operand hashes with
  // addition, so `a + b` and `b + a` hash alike, which its equals requires. That axis was never
  // broken. The other axis was, and is what #724 is about -- it lived in the operands, which is
  // why the fix is in `ValueExpression` and in `operandsMatch` rather than here.
  it should "keep BiFunction's commutative hash (#612)" in {
    val ab = BiFunction(Literal(WholeNumber(3)), Literal(WholeNumber(5)), Product)
    val ba = BiFunction(Literal(WholeNumber(5)), Literal(WholeNumber(3)), Product)
    (ab == ba) shouldBe true
    ab.## shouldBe ba.##
    (padding.toSet[Expression] + ab + ba).size shouldBe padding.size + 1
  }
}