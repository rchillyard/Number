/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.mill

import com.phasmidsoftware.number.core.inner.{NatLog, Rational}
import com.phasmidsoftware.number.core.mill.{Add, CoreMill, CoreMillItem, Empty, Expr, ListMill, MillException, TerminalExpression}
import com.phasmidsoftware.number.core.numerical.{FuzzyEquality, Number}
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

class MillSpec extends AnyFlatSpec with should.Matchers with FuzzyEquality {

  behavior of "Mill"

  it should "pop" in {
    val mill = CoreMill.empty
    mill.pop should matchPattern { case (None, Empty) => }
  }
  it should "push" in {
    val mill = CoreMill.empty.push(Expr(Number.one))
    mill.pop match {
      case (None, _) => fail("logic error")
      case (Some(x), _) => x shouldBe Expr(Number.one)
    }
  }
  private val one: CoreMillItem = CoreMillItem("1")

  it should "iterate" in {
    val mill = CoreMill(one)
    val i = mill.iterator
    i.hasNext shouldBe true
    i.next() shouldBe one
    i.hasNext shouldBe false
  }
  it should "empty" in {
    val mill = CoreMill.empty
    mill.isEmpty shouldBe true
  }
  it should "apply()" in {
    val mill = CoreMill()
    mill.isEmpty shouldBe true
  }
  it should "apply(1)" in {
    val mill = CoreMill(one)
    mill.isEmpty shouldBe false
    mill.evaluate shouldBe Some(TerminalExpression(1))
  }
  it should "process empty list of Items" in {
    val mill = CoreMill()
    mill.evaluate shouldBe None
  }
  it should "create a Mill from list of Items: 42, 37, +" in {
    val target = CoreMill.create(List("42", "37", "+").map(CoreMillItem(_)))
    val items: List[CoreMillItem] = List(Add, Expr(Number(37)), Expr(Number(42)))
    target shouldBe ListMill(items)
  }
  it should "accept list of Items: 42, 37, +" in {
    val target = CoreMill.apply(List("42", "37", "+").map(CoreMillItem(_)) *)
    val items: List[CoreMillItem] = List(Add, Expr(Number(37)), Expr(Number(42)))
    target shouldBe ListMill(items)
  }
  it should "process list of Items: 42, 37, +" in {
    checkMill(Number(79), List("42", "37", "+"))
  }
  it should "process list of Items: 42, 37, -" in {
    checkMill(Number(5), List("42", "37", "-"))
  }
  it should "process list of Items with Swap: 42, 37, Swap, -" in {
    checkMill(Number(-5), List("42", "37", "<>", "-"))
  }
  it should "process list of Items with Noop: 42, 37, +, Noop" in {
    checkMill(Number(79), List("42", "37", "+", ""))
  }
  // NOTE these pin the operand order of the non-commutative operators (#287). calculateDyadic
  // is documented to return f(x2, x1), where x1 is the operand popped first, so "42 37 -" is
  // 42 - 37 and not 37 - 42.
  it should "subtract in stack order: 42, 37, -" in {
    create(List("42", "37", "-")).evaluate.map(_.value) shouldBe Some(Number(5))
  }
  it should "subtract in stack order after Swap: 42, 37, <>, -" in {
    create(List("42", "37", "<>", "-")).evaluate.map(_.value) shouldBe Some(Number(-5))
  }
  it should "divide in stack order: 42, 7, /" in {
    create(List("42", "7", "/")).evaluate.map(_.value) shouldBe Some(Number(6))
  }
  it should "raise to a power in stack order: 3, 2, ∧" in {
    create(List("3", "2", "∧")).evaluate.map(_.value) shouldBe Some(Number(9))
  }
  it should "process list of Items with Clr: 42, 37, +, c" in {
    val x: CoreMill = create(List("42", "37", "+", "c"))
    x.evaluate shouldBe None
  }
  it should "process Noop" in {
    val x: CoreMill = create(List("+", ""))
    an[MillException] shouldBe thrownBy(x.evaluate)
  }
  it should "process list of Items: 3, 2, ∧" in {
    checkMill(Number(9), List("3", "2", "∧"))
  }
  it should "process list of Items: 7, chs" in {
    checkMill(Number(-7), List("7", "CHS"))
  }
  it should "process list of Items: 42, 37, +, 2, *" in {
    checkMill(Number(158), List("42", "37", "+", "2", "*"))
  }
  it should "process list of Items: 2, inv" in {
    checkMill(Number(Rational.half), List("2", "inv"))
  }

  behavior of "parse and evaluate"
  it should "parse and evaluate: 42 37 + 2 *" in {
    checkParse(Number(158), "42 37 + 2 *")
  }
  it should "parse and evaluate: 2 3 ∧" in {
    checkParse(Number(8), "2 3 ∧")
  }
  it should "parse and evaluate: 2 3 /" in {
    checkParse(Number(Rational(2, 3)), "2 3 /")
  }
  it should "parse and evaluate: 2 v" in {
    checkParse(Number(2).sqrt, "2 v")
  }
  it should "parse and evaluate: 73 24 <> -" in {
    checkParse(Number(-49), "73 24 <> -")
  }
  it should "parse and evaluate: 𝛑 cos" in {
    checkParse(Number(-1), "𝛑 cos")
  }
  it should "parse and evaluate: 𝛑 sin" in {
    checkParse(Number.zero, "𝛑 sin")
  }
  it should "parse and evaluate: 𝜀 ln" in {
    checkParse(Number.one, "𝜀 ln")
  }
  it should "parse and evaluate: 2 exp" in {
    checkParse(Number(2, NatLog), "2 exp")
  }

  // See https://hansklav.home.xs4all.nl/rpn/
  it should "parse and evaluate:  12  34  +  56  +  78  -  90  +  12  -  " in {
    checkParse(Number(102), "12  34  +  56  +  78  -  90  +  12  -  ")
  }
  it should "parse and evaluate:  3696" in {
    val w =
      """12 34  *
        |56 78  * +
        |90  12  * - """.stripMargin
    checkParse(Number(3696), w)
  }
  it should "parse and evaluate:  207" in {
    checkParse(Number(207), "6  7  +  5  *  4  +  3  *")
  }
  it should "parse and evaluate:  207 with leading space" in {
    checkParse(Number(207), " 6  7  +  5  *  4  +  3  *")
  }
  it should "parse and evaluate:  207 with trailing space" in {
    checkParse(Number(207), "6  7  +  5  *  4  +  3  * ")
  }
  it should "parse and evaluate:  9" in {
    checkParse(Number(9), "3 2 ∧")
  }
  it should "parse 3 5 + 7 2 – *" in {
    checkParse(Number(40), "3 5 + 7 2 – *")
  }
  // this is from https://en.wikipedia.org/wiki/Shunting-yard_algorithm
  it should "parse 3 4 2 × 1 5 − 2 3 ∧ ∧ ÷ +" in {
    val vo = evaluateParse("3 4 2 × 1 5 − 2 3 ∧ ∧ ÷ +")
    vo should matchPattern { case Some(_) => }
    vo.get shouldEqual Number("3.000*")
  }

  it should "parse and evaluate:  220xxxx with trailing space" in {
    val w =
      """ 6    5  ∧   7    4  ∧ +
        | 8    3  ∧   9    2  ∧ + ×
        | 2    9  ∧   3    8  ∧ +
        | 4    7  ∧   5    6  ∧ + × –""".stripMargin
    checkParse(Number(-220364696), w)
  }

  it should "parse infix" in {
    val vo = ShuntingYardParser.parseInfix("12 + 34  +  56  -  78  +  90  -  12").toOption.flatMap(_.evaluate).map(_.value)
    vo shouldBe Some(Number(102))
  }

  // NOTE this helper, and everything above that uses it, was commented out because it was written
  // in terms of `NumericField`, `Field` and `convertMillExpressionToExpression` (#610). The first two live
  // in modules above `core` and the third no longer exists anywhere. `CoreMillExpression.value` is
  // a `Number`, which is what this module can actually say, so that is what it compares.
  private def checkMill(expected: Number, list: List[String]): Assertion =
    create(list).evaluate.map(_.value) shouldBe Some(expected)

  private def checkParse(expected: Number, w: String): Assertion =
    evaluateParse(w) shouldBe Some(expected)

  private def evaluateParse(w: String): Option[Number] =
    MillParser.parseMill(w).toOption.flatMap(_.evaluate).map(_.value)

  private def create(list: List[String]): CoreMill = {
    val mill = CoreMill.create(list map (CoreMillItem(_)))
    mill
  }
}
