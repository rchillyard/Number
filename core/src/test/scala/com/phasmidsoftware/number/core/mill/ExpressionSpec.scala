/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.mill

import com.phasmidsoftware.number.core.mill.{CoreMill, CoreMillExpression}
import com.phasmidsoftware.number.core.numerical.Number
import com.phasmidsoftware.number.core.mill.ShuntingYardParser
import org.scalactic.Equality
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.{Success, Try}

class ExpressionSpec extends AnyFlatSpec with should.Matchers {

  // NOTE there was an empty test here named "parseToMillExpression", which names a method that
  // does not exist anywhere in the codebase; it has been deleted rather than written (#674).
  // The subject of this file is the parser below, and the CoreMillExpression it builds is
  // checked through it.
  //
  // NOTE this file absorbed `core/.../mill/ShuntingYardParserSpec` in #677. That spec held
  // twelve tests, of which seven were commented out and all twelve appear here, live: it was an
  // abandoned ancestor rather than an unrun destination, the same shape as `core/src/it` in #639.
  // Its `operator` test asserted the three dashes and the case-insensitivity, which are folded
  // into the one below.

  implicit object NumberEquality extends Equality[Number] {
    def areEqual(a: Number, b: Any): Boolean = b match {
      case n: Number => a.compare(n) == 0
      case _ => false
    }
  }

  behavior of "ShuntingYardParser"
  private val p = ShuntingYardParser
  it should "parseInfix 1" in {
    val sy = p.parseInfix("1")
    sy should matchPattern { case Success(_) => }
    val xo: Option[CoreMillExpression] = for (s <- sy.toOption; e <- s.evaluate) yield e
    xo should matchPattern { case Some(_) => }
    xo.get.value shouldBe Number.one
  }
  it should "parseInfix 1 + 2" in {
    val sy = p.parseInfix("1 + 2")
    sy should matchPattern { case Success(_) => }
    val xo: Option[CoreMillExpression] = for (s <- sy.toOption; e <- s.evaluate) yield e
    xo should matchPattern { case Some(_) => }
    xo.get.value shouldBe Number(3)
  }
  it should "parseInfix ( 1 + 2 ) * 3" in {
    val sy = p.parseInfix("( 1 + 2 ) * 3")
    sy should matchPattern { case Success(_) => }
    val xo: Option[CoreMillExpression] = for (s <- sy.toOption; e <- s.evaluate) yield e
    xo should matchPattern { case Some(_) => }
    xo.get.value shouldBe Number(9)
  }
  // From https://www.hpmuseum.org/rpn.htm
  it should "parseInfix ( ( ( 4 + 5 ) * ( 2 + 3 ) + 6 ) / ( 8 + 7 ) ) ∧ 9" in {
    val sy = p.parseInfix("( ( ( 4 + 5 ) * ( 2 + 3 ) + 6 ) / ( 8 + 7 ) ) ∧ 9")
    sy should matchPattern { case Success(_) => }
    val xo: Option[CoreMillExpression] = for (s <- sy.toOption; e <- s.evaluate) yield e
    xo should matchPattern { case Some(_) => }
    xo.get.value shouldBe Number("60716.992766464000")
  }
  it should "parseInfix ( ( ( ( 4 + ( 4 × ( 2 / ( 1 − 5 ) ) ) ) ∧ 2 ) ∧ 3 )" in {
    val sy = p.parseInfix("( ( ( ( 4 + ( 4 × ( 2 / ( 1 − 5 ) ) ) ) ∧ 2 ) ∧ 3 )")
    sy should matchPattern { case Success(_) => }
    val xo: Option[CoreMillExpression] = for (s <- sy.toOption; e <- s.evaluate) yield e
    xo should matchPattern { case Some(_) => }
    xo.get.value shouldBe Number(64)
  }
  it should "parseInfix 3 + 4 × 2 / ( 1 − 5 ) ∧ 2 ∧ 3" in {
    val sy = p.parseInfix("3 + 4 × 2 / ( 1 - 5 ) ∧ 2 ∧ 3")
    sy should matchPattern { case Success(_) => }
    // 3 4 2 × 1 5 − 2 3 ∧ ∧ ÷ +
    val xo: Option[CoreMillExpression] = for (s <- sy.toOption; e <- s.evaluate) yield e
    xo should matchPattern { case Some(_) => }
    xo.get.value shouldEqual Number(3.0001220703125)
  }
  it should "parseInfix ( 1 + ( ( 2 + 3 ) * ( 4 * 5 ) ) )" in {
    val sy = p.parseInfix("( 1 + ( ( 2 + 3 ) * ( 4 * 5 ) ) )")
    sy should matchPattern { case Success(_) => }
    val xo: Option[CoreMillExpression] = for (s <- sy.toOption; e <- s.evaluate) yield e
    xo should matchPattern { case Some(_) => }
    xo.get.value shouldBe Number(101)
  }
  it should "parse Infix and evaluate:  9" in {
    val value: Try[CoreMill] = p.parseInfix("3 ∧ 2")
    value should matchPattern { case Success(_) => }
    value map (_.evaluate shouldBe Some(9))
  }
  it should "parse Infix and evaluate:  0.5" in {
    val value: Try[CoreMill] = p.parseInfix("2 ∧ -1")
    value should matchPattern { case Success(_) => }
    value map (_.evaluate shouldBe Some(0.5))
  }
  it should "parse Infix and evaluate: sqrt(3)" in {
    val value: Option[CoreMill] = p.parseInfix("3 ∧ ( 2 ∧ -1 )").toOption
    value should matchPattern { case Some(_) => }
    val z: Option[CoreMillExpression] = value.flatMap(_.evaluate)
    z.isDefined shouldBe true
    z.get.value shouldBe Number.root3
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
    p.stringParser(p.operator, "+") shouldBe Success("+")
    p.stringParser(p.operator, "×") shouldBe Success("×")
    p.stringParser(p.operator, "∧") shouldBe Success("∧")
    p.stringParser(p.operator, "÷") shouldBe Success("÷")
    p.stringParser(p.operator, "/") shouldBe Success("/")
    p.stringParser(p.operator, "chs") shouldBe Success("chs")
    p.stringParser(p.operator, "rcl") shouldBe Success("rcl")
    p.stringParser(p.operator, "<>") shouldBe Success("<>")
    // NOTE three different dashes are accepted, because that is what gets pasted in.
    p.stringParser(p.operator, "-") shouldBe Success("-")
    p.stringParser(p.operator, "−") shouldBe Success("−")
    p.stringParser(p.operator, "–") shouldBe Success("–")
    // NOTE the monadic operators are matched case-insensitively.
    p.stringParser(p.operator, "ln") shouldBe Success("ln")
    p.stringParser(p.operator, "LN") shouldBe Success("LN")
    p.stringParser(p.operator, "+-").isFailure shouldBe true
    // NOTE the parentheses are operators here too, which is what the shunting-yard algorithm
    // needs: they go on the operator stack like everything else.
    p.stringParser(p.operator, "(") shouldBe Success("(")
    p.stringParser(p.operator, ")") shouldBe Success(")")
    p.stringParser(p.operator, "1").isFailure shouldBe true
  }

}
