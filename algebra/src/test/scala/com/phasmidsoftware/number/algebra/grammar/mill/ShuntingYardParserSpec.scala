package com.phasmidsoftware.number.algebra.grammar.mill

import com.phasmidsoftware.number.algebra.grammar.mill.ShuntingYardParser.{InfixToken, ShuntingYard, shuntingYard}
import com.phasmidsoftware.number.algebra.grammar.{MathAlgebra, PlainRendering}
import com.phasmidsoftware.number.core.numerical.FuzzyNumber
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.{Success, Try}

/**
  * NOTE the mill evaluates through a `MathAlgebra` (#768), so values are read here through
  * `MathAlgebra.double` and structure through `PlainRendering`. This spec absorbed expression's
  * `mill/ExpressionSpec`, whose tests were the same as these but for its "operator" cases.
  */
class ShuntingYardParserSpec extends AnyFlatSpec with should.Matchers {

  private given MathAlgebra[Double] = MathAlgebra.double

  private def value(w: String): Option[Double] =
    for (s <- p.parseInfix(w).toOption; e <- s.evaluate[Double]) yield e

  private val p = ShuntingYardParser

  behavior of "ShuntingYardParser"
  it should "parse the easy expressions" in {
    ShuntingYardParser.stringParser(shuntingYard, "1") shouldBe Success(ShuntingYard(List(Item("1")), List()))
    ShuntingYardParser.stringParser(shuntingYard, "( 1 + ( ( 2 + 3 ) * ( 4 * 5 ) ) )") shouldBe Success(ShuntingYard(List(Item("1"), Item("2"), Item("3"), Add, Item("4"), Item("5"), Multiply, Multiply, Add), List()))
    ShuntingYardParser.stringParser(shuntingYard, "sin(𝛑) - 1") shouldBe Success(ShuntingYard(List(Item("𝛑"), Sin, Item("1"), Subtract), List()))
  }
  it should "parse the tricky expressions" in {
    val expression = ShuntingYardParser.stringParser(shuntingYard, "sin(𝛑)-1")
    expression shouldBe Success(ShuntingYard(List(Item("𝛑"), Sin, Item("1"), Subtract), List()))
  }

  behavior of "Mill"
  it should "parseInfix 1" in {
    val sy = p.parseInfix("1")
    sy should matchPattern { case Success(_) => }
    val xo: Option[Double] = for (s <- sy.toOption; e <- s.evaluate[Double]) yield e
    xo should matchPattern { case Some(_) => }
    xo.get shouldBe 1.0
  }
  // NOTE this is the commented-out test "parse 1" from `expression/.../expr/ExpressionSpec`,
  // brought here in #677, where the parser it exercises actually lives. It was written as a
  // `matchPattern` on `ListMill(List(Expr(TerminalExpression(Number.one))))`, which never matched
  // anything: `Number.one` in a pattern position is a stable identifier and would have had to be
  // the identical instance. Written as the test above it is written instead, which is what it
  // meant. What it adds over that one is the parentheses and the surrounding spaces.
  it should "parseInfix 1 with parentheses and spaces" in {
    for (w <- Seq("(1)", " (1)", " (1 )", "( 1 ) ", "( 1 )")) {
      value(w) shouldBe Some(1.0)
    }
  }
  it should "parseInfix a fuzzy nested sum" in {
    p.parseInfix("( ( 0.5 + 3 ) + ( 2 * ( 0.5 + 3 ) ) )") should matchPattern { case Success(_) => }
    p.parseInfix("( ( 0.5 + 3.00* ) + ( 2.00* * ( 0.5 + 3.00* ) ) )") should matchPattern { case Success(_) => }
  }
  it should "parseInfix 1 + 2" in {
    val sy = p.parseInfix("1 + 2")
    sy should matchPattern { case Success(_) => }
    val xo: Option[Double] = for (s <- sy.toOption; e <- s.evaluate[Double]) yield e
    xo should matchPattern { case Some(_) => }
    xo.get shouldBe 3.0
  }

    it should "parseInfix ( 1 + 2 ) * 3" in {
    val sy = p.parseInfix("( 1 + 2 ) * 3")
    sy should matchPattern { case Success(_) => }
    val xo: Option[Double] = for (s <- sy.toOption; e <- s.evaluate[Double]) yield e
    xo should matchPattern { case Some(_) => }
    xo.get shouldBe 9.0
    // NOTE this checked the structure of the mill's own tree, DyadicExpression(DyadicExpression(1, 2, "+"), 3, "*");
    // the rendering says the same thing (#768).
    sy.toOption.flatMap(_.evaluate(using PlainRendering)).map(_.text) shouldBe Some("(1 + 2) * 3")
  }

  // From https://www.hpmuseum.org/rpn.htm
  it should "parseInfix ( ( ( 4 + 5 ) * ( 2 + 3 ) + 6 ) / ( 8 + 7 ) ) ∧ 9" in {
    val sy = p.parseInfix("( ( ( 4 + 5 ) * ( 2 + 3 ) + 6 ) / ( 8 + 7 ) ) ∧ 9")
    sy should matchPattern { case Success(_) => }
    val xo: Option[Double] = for (s <- sy.toOption; e <- s.evaluate[Double]) yield e
    xo should matchPattern { case Some(_) => }
    // Wolfram: ((9 * 5 + 6) / 15)^9 = 118587876497/1953125 = 60716.992766464 exactly.
    xo.get shouldBe 60716.992766464 +- 1E-8
  }
  it should "parseInfix ( ( ( ( 4 + ( 4 × ( 2 / ( 1 − 5 ) ) ) ) ∧ 2 ) ∧ 3 )" in {
    val sy = p.parseInfix("( ( ( ( 4 + ( 4 × ( 2 / ( 1 − 5 ) ) ) ) ∧ 2 ) ∧ 3 )")
    sy should matchPattern { case Success(_) => }
    val xo: Option[Double] = for (s <- sy.toOption; e <- s.evaluate[Double]) yield e
    xo should matchPattern { case Some(_) => }
    xo.get shouldBe 64.0 +- 1E-12
  }
  it should "parseInfix 3 + 4 × 2 / ( 1 − 5 ) ∧ 2 ∧ 3" in {
    val sy = p.parseInfix("3 + 4 × 2 / ( 1 - 5 ) ∧ 2 ∧ 3")
    sy should matchPattern { case Success(_) => }
    // 3 4 2 × 1 5 − 2 3 ∧ ∧ ÷ +
    val xo: Option[Double] = for (s <- sy.toOption; e <- s.evaluate[Double]) yield e
    xo should matchPattern { case Some(_) => }
    xo.get shouldBe 3.0001220703125 +- 1E-12
  }
  it should "parseInfix ( 1 + ( ( 2 + 3 ) * ( 4 * 5 ) ) )" in {
    val sy = p.parseInfix("( 1 + ( ( 2 + 3 ) * ( 4 * 5 ) ) )")
    sy should matchPattern { case Success(_) => }
    val xo: Option[Double] = for (s <- sy.toOption; e <- s.evaluate[Double]) yield e
    xo should matchPattern { case Some(_) => }
    xo.get shouldBe 101.0
  }
  it should "parse Infix and evaluate:  9" in {
    val value: Try[Mill] = p.parseInfix("3 ∧ 2")
    value should matchPattern { case Success(_) => }
    value.toOption flatMap (_.evaluate[Double]) shouldBe Some(9.0)
  }
  it should "parse Infix and evaluate:  0.5" in {
    val value: Try[Mill] = p.parseInfix("2 ∧ (1 chs)")
    value should matchPattern { case Success(_) => }
    value.toOption flatMap (_.evaluate[Double]) shouldBe Some(0.5)
  }
  it should "parse Infix and evaluate: sqrt(3)" in {
    val value: Option[Mill] = p.parseInfix("3 ∧ ( 2 ∧ (1 chs) )").toOption
    value.isDefined shouldBe true
    value.flatMap(_.evaluate[Double]).get shouldBe math.sqrt(3) +- 1E-12
  }
  it should "parse Infix and evaluate: sin(𝛑)" in {
    val value: Option[Mill] = p.parseInfix("sin(𝛑)").toOption
    value.isDefined shouldBe true
    val stack: List[Item] = List(Sin, Operand(FuzzyNumber.pi))
    value.get shouldBe ListMill(stack)
    value.flatMap(_.evaluate[Double]).get shouldBe 0.0 +- 1E-12
  }
  it should "parse Infix and evaluate: sin(𝛑/2)" in {
    val value: Option[Mill] = p.parseInfix("sin(𝛑/2)").toOption
    value.isDefined shouldBe true
    value.flatMap(_.evaluate[Double]).get shouldBe 1.0 +- 1E-12
  }
  it should "parse Infix and evaluate: sin(𝛑) - 1" in {
    val value: Option[Mill] = p.parseInfix("sin(𝛑) - 1").toOption
    value.isDefined shouldBe true
    val stack: List[Item] = List(Subtract, Operand(FuzzyNumber.one), Sin, Operand(FuzzyNumber.pi))
    value.get shouldBe ListMill(stack)
    value.flatMap(_.evaluate[Double]).get shouldBe -1.0 +- 1E-12
  }
  it should "shuntingYard" in {
    p.parseInfix("( 1 + 3 ) + ( 2 * 3 )") should matchPattern { case Success(_) => }
    p.parseInfix("( ( 1 + 3 ) + ( 2 * 3 ) )") should matchPattern { case Success(_) => }
    p.parseInfix("( ( 0.5 + 3 ) + ( 2 * ( 0.5 + 3 ) ) )") should matchPattern { case Success(_) => }
  }
  // Test for (fixed) Issue #42
  it should "shuntingYard w/o spaces" in {
    p.parseInfix("(1+3)+(2*3)") should matchPattern { case Success(_) => }
    p.parseInfix("((1+3)+(2*3))") should matchPattern { case Success(_) => }
    p.parseInfix("((0.5+3)+(2*(0.5+3)))") should matchPattern { case Success(_) => }
  }
  it should "operator" in {
    p.stringParser(p.operator, "-") shouldBe Success("-")
    // NOTE three different dashes are accepted, because that is what gets pasted in.
    p.stringParser(p.operator, "−") shouldBe Success("−")
    p.stringParser(p.operator, "–") shouldBe Success("–")
    p.stringParser(p.operator, "/") shouldBe Success("/")
    // NOTE the monadic operators are matched case-insensitively.
    p.stringParser(p.operator, "cos") shouldBe Success("cos")
    p.stringParser(p.operator, "COS") shouldBe Success("COS")
    p.stringParser(p.operator, "+-").isFailure shouldBe true
    // NOTE these were the "operator" cases of expression's mill/ExpressionSpec (#768).
    p.stringParser(p.operator, "+") shouldBe Success("+")
    p.stringParser(p.operator, "×") shouldBe Success("×")
    p.stringParser(p.operator, "∧") shouldBe Success("∧")
    p.stringParser(p.operator, "sin") shouldBe Success("sin")
    p.stringParser(p.operator, "<>") shouldBe Success("<>")
    // NOTE the parentheses are operators here too, which is what the shunting-yard algorithm
    // needs: they go on the operator stack like everything else.
    p.stringParser(p.operator, "(") shouldBe Success("(")
    p.stringParser(p.operator, ")") shouldBe Success(")")
    p.stringParser(p.operator, "1").isFailure shouldBe true
  }
  // NOTE this test was really just to understand instance-method eta expansion a little better.
  it should "essentially do nothing" in {
    val s = new ShuntingYardParser.ShuntingYard(Nil, Nil)
    val f: ShuntingYardParser.InfixToken => ShuntingYardParser.ShuntingYard = s.:+
    f(InfixToken(None, false)) shouldBe s
  }
}
