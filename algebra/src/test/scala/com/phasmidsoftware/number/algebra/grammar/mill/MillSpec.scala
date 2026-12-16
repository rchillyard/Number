package com.phasmidsoftware.number.algebra.grammar.mill

import com.phasmidsoftware.number.algebra.grammar.mill.Mill.parseInfix
import com.phasmidsoftware.number.algebra.grammar.{MathAlgebra, PlainRendering}
import com.phasmidsoftware.number.core.numerical.FuzzyNumber
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.{Success, Try}

/**
  * NOTE the mill evaluates through a `MathAlgebra` (#768), so these tests read its values through
  * `MathAlgebra.double`, and its structure, where that is the point, through `PlainRendering`.
  * They used to read the `value` of the mill's own `mill.Expression`, which was a core `Number`;
  * that the mill builds an exact `Expression` is tested in expression's `ExpressionSpec`.
  */
class MillSpec extends AnyFlatSpec with should.Matchers {

  private given MathAlgebra[Double] = MathAlgebra.double

  behavior of "Mill"

  it should "pop" in {
    val mill = Mill.empty
    mill.pop should matchPattern { case (None, Empty) => }
  }
  it should "push" in {
    val mill = Mill.empty.push(Operand(FuzzyNumber.one))
    mill.pop match {
      case (None, _) => fail("logic error")
      case (Some(x), _) => x shouldBe Operand(FuzzyNumber.one)
    }
  }
  private val one: Item = Item("1")

  it should "iterate" in {
    val mill = Mill(one)
    val i = mill.iterator
    i.hasNext shouldBe true
    i.next() shouldBe one
    i.hasNext shouldBe false
  }
  it should "empty" in {
    val mill = Mill.empty
    mill.isEmpty shouldBe true
  }
  it should "apply()" in {
    val mill = Mill()
    mill.isEmpty shouldBe true
  }
  it should "apply(1)" in {
    val mill = Mill(one)
    mill.isEmpty shouldBe false
    mill.evaluate[Double] shouldBe Some(1.0)
  }
  it should "process empty list of Items" in {
    val mill = Mill()
    mill.evaluate[Double] shouldBe None
  }
  it should "create a Mill from list of Items: 42, 37, +" in {
    val target = Mill.create(List("42", "37", "+").map(Item(_)))
    val items: List[Item] = List(Add, Operand(FuzzyNumber(37)), Operand(FuzzyNumber(42)))
    target shouldBe ListMill(items)
  }
  it should "accept list of Items: 42, 37, +" in {
    val target = Mill.apply(List("42", "37", "+").map(Item(_)) *)
    val items: List[Item] = List(Add, Operand(FuzzyNumber(37)), Operand(FuzzyNumber(42)))
    target shouldBe ListMill(items)
  }
  it should "process list of Items: 42, 37, +" in {
    checkMill(79, List("42", "37", "+"))
  }
  it should "process list of Items: 42, 37, -" in {
    checkMill(5, List("42", "37", "-"))
  }
  it should "process list of Items with Swap: 42, 37, Swap, -" in {
    checkMill(-5, List("42", "37", "<>", "-"))
  }
  it should "process list of Items with Noop: 42, 37, +, Noop" in {
    checkMill(79, List("42", "37", "+", ""))
  }
  it should "process list of Items with Clr: 42, 37, +, c" in {
    val x: Mill = create(List("42", "37", "+", "c"))
    x.evaluate[Double] shouldBe None
  }
  it should "process Noop" in {
    val x: Mill = create(List("+", ""))
    an[MillException] shouldBe thrownBy(x.evaluate[Double])
  }
  it should "reject a mill that leaves more than one value (#768)" in {
    val x: Mill = create(List("42", "37"))
    an[MillException] shouldBe thrownBy(x.evaluate[Double])
  }
  it should "reject an operator without enough operands (#768)" in {
    an[MillException] shouldBe thrownBy(create(List("42", "-")).evaluate[Double])
    an[MillException] shouldBe thrownBy(create(List("chs")).evaluate[Double])
    an[MillException] shouldBe thrownBy(create(List("42", "<>")).evaluate[Double])
  }
  it should "process list of Items: 3, 2, ∧" in {
    checkMill(9, List("3", "2", "∧"))
  }
  it should "process list of Items: 7, chs" in {
    checkMill(-7, List("7", "CHS"))
  }
  it should "process list of Items: 42, 37, +, 2, *" in {
    checkMill(158, List("42", "37", "+", "2", "*"))
  }
  it should "process list of Items: 2, inv" in {
    checkMill(0.5, List("2", "inv"))
  }
  it should "process a String: 42 37 + 2 *" in {
    Mill.parse("42 37 + 2 *").toOption.flatMap(_.evaluate[Double]) shouldBe Some(158.0)
  }

  behavior of "evaluate through different algebras (#768)"

  it should "render what it evaluates, operands in the order written" in {
    def render(w: String): Option[String] = Mill.parse(w).toOption.flatMap(_.evaluate(using PlainRendering)).map(_.text)

    render("42 37 -") shouldBe Some("42 - 37")
    render("73 24 <> -") shouldBe Some("24 - 73")
    render("2 3 /") shouldBe Some("2 / 3")
    render("7 chs") shouldBe Some("-7")
    render("42 37 + 2 *") shouldBe Some("(42 + 37) * 2")
    render("2 3 ∧") shouldBe Some("2^3")
  }

  behavior of "parse and evaluate"
  private val p = MillParser

  it should "parse and evaluate: 2 37 + 2 *" in {
    checkParsed(158, "42 37 + 2 *")
  }
  it should "parse and evaluate: 2 3 ∧" in {
    checkParsed(8, "2 3 ∧")
  }
  it should "parse and evaluate: 2 3 /" in {
    checkParsed(2.0 / 3, "2 3 /")
  }
  it should "parse and evaluate: 2 √" in {
    checkParsed(math.sqrt(2), "2 √")
  }
  it should "parse and evaluate: 73 24 <> -" in {
    checkParsed(-49, "73 24 <> -")
  }
  it should "parse and evaluate: 𝛑 cos" in {
    checkParsed(-1, "𝛑 cos")
  }
  it should "parse and evaluate: 𝜀 ln" in {
    checkParsed(1, "𝜀 ln")
  }
  it should "parse and evaluate: 2 exp" in {
    checkParsed(math.exp(2), "2 exp")
  }

  // See https://hansklav.home.xs4all.nl/rpn/
  it should "parse and evaluate:  12  34  +  56  +  78  -  90  +  12  -  " in {
    checkParsed(102, "12  34  +  56  +  78  -  90  +  12  -  ")
  }
  it should "parse and evaluate:  3696" in {
    val w =
      """12 34  *
        |56 78  * +
        |90  12  * - """.stripMargin
    checkParsed(3696, w)
  }
  it should "parse and evaluate:  207" in {
    checkParsed(207, "6  7  +  5  *  4  +  3  *")
  }
  it should "parse and evaluate:  207 with leading space" in {
    checkParsed(207, " 6  7  +  5  *  4  +  3  *")
  }
  it should "parse and evaluate:  207 with trailing space" in {
    checkParsed(207, "6  7  +  5  *  4  +  3  * ")
  }
  it should "parse and evaluate:  9" in {
    checkParsed(9, "3 2 ∧")
  }
  it should "parse 3 5 + 7 2 – *" in {
    checkParsed(40, "3 5 + 7 2 – *")
  }
  // this is from https://en.wikipedia.org/wiki/Shunting-yard_algorithm
  it should "parse 3 4 2 × 1 5 − 2 3 ∧ ∧ ÷ +" in {
    // Wolfram: 3 + 4 * 2 / (1 - 5)^(2^3) = 24577/8192 = 3.0001220703125 exactly.
    checkParsed(3.0001220703125, "3 4 2 × 1 5 − 2 3 ∧ ∧ ÷ +")
  }

  it should "parse and evaluate:  220xxxx with trailing space" in {
    val w =
      """ 6    5  ∧   7    4  ∧ +
        | 8    3  ∧   9    2  ∧ + ×
        | 2    9  ∧   3    8  ∧ +
        | 4    7  ∧   5    6  ∧ + × –""".stripMargin
    checkParsed(-220364696, w)
  }

  it should "parse infix" in {
    parseInfix("12 + 34  +  56  -  78  +  90  -  12").toOption.flatMap(_.evaluate[Double]) shouldBe Some(102.0)
  }

  private def create(list: List[String]): Mill =
    Mill.create(list map (Item(_)))

  private def checkMill(expected: Double, list: List[String]): Assertion =
    checkMill(expected, create(list))

  private def checkParsed(expected: Double, w: String): Assertion = {
    val value: Try[Mill] = p.parseMill(w)
    value should matchPattern { case Success(_) => }
    checkMill(expected, value.get)
  }

  private def checkMill(expected: Double, mill: Mill): Assertion = {
    val q: Option[Double] = mill.evaluate[Double]
    q should matchPattern { case Some(_) => }
    q.get shouldBe expected +- 1E-12
  }
}
