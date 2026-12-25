/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.parse

import com.phasmidsoftware.number.algebra.eager.WholeNumber
import com.phasmidsoftware.number.expression.expr.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.util.Success

/**
  * The plain-text parser builds an `Expression` (#777); until then it was expression's
  * `ExpressionParser`, which built a token sequence that nothing read. The grammar's structure is tested on its own in algebra's PlainGrammarSpec;
  * these tests are of what `ExpressionAlgebra` builds from it.
  */
class PlainParserSpec extends AnyFlatSpec with should.Matchers {

  behavior of "PlainParser"

  private val p = PlainParser

  private def literal(n: Int): Expression = Literal(WholeNumber(n))

  it should "apply number expressions" in {
    p.apply("1") shouldBe Success(One)
    p.apply("1+2") shouldBe Success(BiFunction(One, Two, Sum))
    p.apply("6*7") shouldBe Success(BiFunction(literal(6), literal(7), Product))
    p.apply("6*(3+4)") shouldBe Success(BiFunction(literal(6), BiFunction(literal(3), literal(4), Sum), Product))
    p.apply("42/6") shouldBe Success(BiFunction(literal(42), UniFunction(literal(6), Reciprocal), Product))
    p.apply("1-2") shouldBe Success(BiFunction(One, UniFunction(Two, Negate), Sum))
  }
  it should "apply powers, with a leading minus looser than a power" in {
    p.apply("2^2") shouldBe Success(BiFunction(Two, Two, Power))
    p.apply("-2^2") shouldBe Success(UniFunction(BiFunction(Two, Two, Power), Negate))
  }
  it should "apply pi" in {
    p.apply("pi") shouldBe Success(Pi)
    // NOTE this parser did not take "PI", which core's did; both now read Lexicon.pi (#772).
    p.apply("PI") shouldBe Success(Pi)
    p.apply("π") shouldBe Success(Pi)
    p.apply("𝛑") shouldBe Success(Pi)
    p.apply("\uD835\uDED1") shouldBe Success(Pi)
  }
  it should "not take the text of a unicode escape for pi (#766)" in {
    // NOTE a triple-quoted string does not process a unicode escape, so this is twelve characters,
    // a backslash, "u", "D835" and so on, not the bold pi. It used to parse as Pi because the
    // parser had the same twelve characters as one of its alternatives.
    val text = """\uD835\uDED1"""
    text.length shouldBe 12
    p.apply(text).isSuccess shouldBe false
  }
  it should "apply e" in {
    p.apply("e") shouldBe Success(E)
    p.apply("𝜀") shouldBe Success(E)
  }
  it should "fail with a PlainParserException" in {
    p.apply("1+").failed.get shouldBe a[PlainParserException]
  }
}
