/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import cats.kernel.Eq
import com.phasmidsoftware.matchers.*
import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.Valuable
import com.phasmidsoftware.number.algebra.eager.{Angle, Eager, InversePower, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational.infinity
import com.phasmidsoftware.number.core.inner.{PureNumber, Rational}
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.{piBy2, root2, √}
import com.phasmidsoftware.number.core.numerical.{Constants, Field, FuzzyNumber}
import com.phasmidsoftware.number.expression.expr
import com.phasmidsoftware.number.expression.expr.BiFunction.asAggregate
import com.phasmidsoftware.number.expression.expr.Expression
import com.phasmidsoftware.number.expression.expr.Expression.em.DyadicTriple
import com.phasmidsoftware.number.expression.expr.Expression.{ExpressionOps, matchSimpler, zero}
import com.phasmidsoftware.number.expression.expr.Noop.TEST_STRING
import org.scalactic.Equality
import org.scalatest.BeforeAndAfter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should


/**
  * Test suite for `ExpressionMatchers` and related functionality, extending `AnyFlatSpec` with ScalaTest matchers functionalities.
  *
  * TODO requires more simplification with removal of duplicates, etc. (#480)
  *
  * This class provides unit tests for various operations and matchers related to `Expression` objects.
  * It validates the functionality of arithmetic operations, simplifications, matchers, and custom equality logic for expressions.
  *
  * The tests involve operations such as addition, subtraction, multiplication, division, power, square root,
  * and comparison on various types of `Expression` instances, including `Literal`, `One`, `Number`, and constants like `pi` and `e`.
  *
  * The operations are tested against specific matching rules for common scenarios in symbolic math expressions,
  * ensuring the correctness of `ExpressionMatchers`, custom defined `ExpressionMatchers.ExpressionMatcher` implementations,
  * and simplification functionalities such as `matchSimpler` and `identitiesMatcher`.
  *
  * Behavior-driven tests are grouped by functionality to validate the logic and expected outcomes for:
  * - Matching values via custom expression matchers.
  * - Matching and combining rules using logical OR (`|`).
  * - Simplification logic for trivial arithmetic and symbolic cancellations.
  * - Handling edge cases like exact evaluation, reciprocal, and multi-level symbolic transformations.
  *
  * Several tests focus on validating simplification scenarios, specifically ensuring the cancellation of
  * arithmetic operations like addition/subtraction, multiplication/division, and power/exponentiation inversions.
  *
  * Helper implicits such as `ExpressionEquality` and logging mechanisms (`MatchLogger`) assist in testing and debugging the logic.
  */
class ExpressionMatchersSpec extends AnyFlatSpec with should.Matchers with BeforeAndAfter {

  /**
    * An implicit object providing equality comparison for `Expression` instances.
    *
    * The `ExpressionEquality` object defines custom equality semantics between `Expression` instances
    * and other types based on the following rules:
    *
    * - When comparing two `Expression` instances, their equality is determined using the `Eq` typeclass.
    * - When comparing an `Expression` to an `Eager` instance, the `Eager` instance is first converted
    *   into a `Literal` expression, and then compared using the `Eq` typeclass.
    * - Any other type comparison with an `Expression` is deemed unequal.
    *
    * This object is implicitly used wherever an `Equality[Expression]` implementation is required.
    *
    * TODO make this generally available so that it doesn't have to be copied. (#481)
    */
  implicit object ExpressionEquality extends Equality[Expression] {
    def areEqual(a: Expression, b: Any): Boolean = b match {
      case e: Expression =>
        Eq[Expression].eqv(a, e)
      case e: Eager =>
        Eq[Expression].eqv(a, Literal(e))
      case _ =>
        false
    }
  }

  val sb = new StringBuilder
  implicit val logger: MatchLogger = MatchLogger(LogDebug, classOf[ExpressionMatchers])
  //  implicit val logger: MatchLogger = SBLogger(LogOff, sb)
  val sbLogger: MatchLogger = SBLogger(LogDebug, sb)

  before {
    sb.clear()
  }

  after {
    //    if (sb.nonEmpty) println(sb.toString())
    //    if (sbLogger.logLevel != com.phasmidsoftware.matchers.LogOff)
    //      println("===============================\n")
  }

  val em: ExpressionMatchers = Expression.em
  val eml: ExpressionMatchers = new ExpressionMatchers() {}
  val ems: ExpressionMatchers = new ExpressionMatchers(using sbLogger) {}
  private val two: Eager = Eager.two
  private val one: Eager = Eager.one
  private val half: Eager = Eager.half

  behavior of "value"
  it should "work with value on Literal" in {
    val f: em.ExpressionMatcher[Valuable] = em.value
    f(Literal(one)).successful shouldBe true
  }
  it should "work with value on One" in {
    val f = em.value
    f(One).successful shouldBe true
  }
  it should "work with value on Number.one" in {
    val f = em.value
    f(One).successful shouldBe true
  }
  it should "work with value on Real" in {
    val f = em.value
    f(Literal(FuzzyNumber(Right(1), PureNumber, None))).successful shouldBe true
  }
  it should "fail on non-value" in {
    val x = Expression(1) :* 2
    val f = em.value
    f(x).successful shouldBe false
  }

  behavior of "matchValue"
  it should "work with value 1" in {
    val f: em.ExpressionMatcher[Valuable] = em.matchValue(Eager.one)
    val e: Expression = one
    f(e).successful shouldBe true
  }

  behavior of "|"
  it should "work with | 1 or 2" in {
    val f = em.matchValue(Eager.one)
    val g = f | em.matchValue(Eager.pi)
    f(Literal(one)).successful shouldBe true
    g(Literal(Eager.pi)(Some("π"))).successful shouldBe true
    g(Literal(Eager.e)(Some("e"))).successful shouldBe false
  }

  import Expression.ExpressionOps
  import Matchers.*

  /**
    * Keep in mind that `matchSimpler` only performs one stage (level?) of simplification.
    * If you are testing full simplification, then you must use `simplify`.
    */
  behavior of "matchSimpler"
  it should "matchSimpler 1" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val x: Expression = Eager.pi
    p(Sum ~ x ~ Zero) shouldBe em.Match(x)
    p(Sum ~ Zero ~ x) shouldBe em.Match(x)
    p(Product ~ x ~ One) shouldBe em.Match(x)
    p(Product ~ One ~ x) shouldBe em.Match(x)
    p(Product ~ x ~ Zero) shouldBe em.Match(Zero)
    p(Product ~ Zero ~ x) shouldBe em.Match(Zero)
    p(Power ~ x ~ One) shouldBe em.Match(x)
  }
  it should "identitiesMatcher 1" in {
    import BiFunction.*
    val p = Expression.simplifyIdentities
    val x: Expression = Eager.pi
    p(Sum ~ x ~ Zero) shouldBe em.Match(x)
    p(Sum ~ Zero ~ x) shouldBe em.Match(x)
    p(Product ~ x ~ One) shouldBe em.Match(x)
    p(Product ~ One ~ x) shouldBe em.Match(x)
    p(Product ~ x ~ Zero) shouldBe em.Match(Zero)
    p(Product ~ Zero ~ x) shouldBe em.Match(Zero)
    p(Power ~ x ~ One) shouldBe em.Match(x)
  }
  it should "handle Sum" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Sum ~ Two ~ Zero) shouldBe em.Match(Two)
    p(Sum ~ Zero ~ Two) shouldBe em.Match(Two)
    p(Sum ~ Two ~ Two) shouldBe em.Match(ValueExpression(4))
    p(Sum ~ One ~ Two) shouldBe em.Match(ValueExpression(3))
    // NOTE this was a Miss: a root and a rational were added only where a cell reference was present (#1053).
    // Every sum is a candidate since #1069, and √2 + 1 is the exact quadratic value 1 + √2.
    p(Sum ~ Literal(root2) ~ One) should matchPattern { case em.Match(e: Expression) if e.render == "(1 + √2)" && e.isExact => }
  }
  it should "handle Product" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Product ~ One ~ Zero) shouldBe em.Match(Zero)
    p(Product ~ Zero ~ One) shouldBe em.Match(Zero)
    p(Product ~ Two ~ One) shouldBe em.Match(Two)
    p(Product ~ One ~ Two) shouldBe em.Match(Two)
    p(Product ~ Two ~ Two) shouldBe em.Match(ValueExpression(WholeNumber(4)))
    p(Product ~ Two ~ ValueExpression(3)) shouldBe em.Match(ValueExpression(WholeNumber(6)))
  }
  it should "handle Power" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Power ~ Two ~ Zero) shouldBe em.Match(One)
    p(Power ~ Two ~ One) shouldBe em.Match(Two)
    p(Power ~ One ~ Two) shouldBe em.Match(One)
    p(Power ~ Two ~ Two) shouldBe em.Match(ValueExpression(4))
  }
  it should "cancel -1 and - 1" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    sb.append("cancel -1 and - 1:\n")
    val x: Expression = Expression.one
    val y = Expression.minusOne
    val result = p(Sum ~ y ~ x)
    result.successful shouldBe true
    result.get shouldBe Zero
  }
  it should "cancel multiplication and division" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val x = Literal(Eager.pi) :* 2
    val y = One / 2
    val result = p(Product ~ x ~ y)
    result shouldBe em.Match(Pi)
  }
  it should "cancel multiplication and division with simplify" in {
    val x = Literal(Eager.pi) :* 2
    val y = One / 2
    (x * y).simplify shouldBe Pi
  }
  it should "cancel 1 and - -1" in {
    sb.append("cancel 1 and - -1:\n")
    val x: Expression = Expression.one
    val y = -x
    val z = x :+ y
    val p = matchSimpler(z)
    p should matchPattern { case em.Match(Zero) => }
  }
  it should "cancel 1 and - -1 b" in {
    sb.append("cancel 1 and - -1 b:\n")
    val x: Expression = Expression.one
    val y = MinusOne :* x
    val z = x :+ y
    val p = matchSimpler(z)
    p should matchPattern { case em.Match(Zero) => }
  }
  it should "cancel 2 * 1/2 (a)" in {
    val x = Expression.one :* 2
    val y = x.reciprocal
    val z = x * y
    val p = matchSimpler(z)
    p shouldBe em.Match(Literal(WholeNumber(1)))
  }
  it should "cancel 2 * 1/2 (b)" in {
    val x = Expression(2) :* Expression.one
    val y = x.reciprocal
    val z = y * x
    val p = matchSimpler(z)
    p shouldBe em.Match(Literal(WholeNumber(1)))
  }
  it should "cancel ∧2 and sqrt for 7" in {
    val seven = Expression(7)
    val x: Expression = seven.sqrt
    val y = x ∧ 2
    val p = matchSimpler(y)
    p shouldBe em.Match(seven)
  }
  it should "show that lazy evaluation sometimes works even when you don't use it (a)" in {
    val seven = Expression(7)
    val x: Expression = seven.sqrt
    val y = x ∧ two
    val simplify = y.simplify
    simplify.isExact shouldBe true
    simplify shouldBe seven
  }
  it should "cancel multiplication and division 2" in {
    val x = Literal(Eager.pi) :* 2 / 2
    matchSimpler(x).get shouldBe Pi
  }
  it should "cancel 1 and - -1 (a)" in {
    val x: Expression = Expression.one
    val y = -x
    val z = x :+ y
    matchSimpler(z).get shouldBe Zero
  }
  it should "cancel 2 and * 1/2" in {
    val x = Expression.one :* 2
    val y = x.reciprocal
    val z = x * y
    matchSimpler(z).get shouldBe ValueExpression(WholeNumber(1))
  }
  it should "cancel 2 * 1/2" in {
    val x = Expression.one :* 2
    val y = x.reciprocal
    val z = y * x
    matchSimpler(z).get shouldBe ValueExpression(WholeNumber(1))
  }
  it should "cancel ∧2 and sqrt" in {
    val seven = Expression(7)
    val x: Expression = seven.sqrt
    val y = x ∧ 2
    matchSimpler(y).get shouldBe Expression(7)
  }
  it should "cancel addition and subtraction of 3" in {
    val x = One :+ 3 - 3
    x shouldBe One
    matchSimpler(x).isEmpty shouldBe true
  }
  it should "cancel addition and subtraction of e" in {
    val y: Expression = One :+ E
    val z = y :+ expr.UniFunction(E, Negate)
    matchSimpler(z).get shouldBe One
  }
  it should "work for multi-levels 1" in {
    val x = (One :+ 3 - 3) :* (Two / 4)
    matchSimpler(x).get shouldBe Half
  }
  it should "work for multi-levels 2" in {
    val x = (One :+ E - E) * (Pi / 4)
    val simpler = matchSimpler(x).get
    simpler.materialize.render shouldBe "¼𝛑"
    simpler shouldBe Literal(Angle(Rational.quarter))(Some("¼𝛑"))
  }

  behavior of "matchSimpler 2"
  it should "simplify (1+2)*(2+1)" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val a = BiFunction(One, Two, Sum)
    val b = BiFunction(Two, One, Sum)
    val z = p(Product ~ a ~ b)
    z shouldBe em.Match(Literal(WholeNumber(9)))
  }
  it should "properly simplify 1 * (√3 / √3 * 3)" in {
    val z: Expression = Expression(3).sqrt
    val x = z :* z.reciprocal * Eager(3)
    val simplified = x.simplify
    val asIs = simplified.evaluateAsIs
    asIs shouldBe Some(Eager(3))
  }
  it should "simplify e * 2 / 2" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val e: Eager = Eager.e
    val x: Expression = Literal(e)(Some("e")) * Eager.two
    val y: Expression = Expression(Eager.two).reciprocal
    val actual = p(Product ~ y ~ x)
    val expected = Expression(e)
    actual shouldBe em.Match(expected)
  }
  it should "simplify root3 * 2 / 2" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val root3: numerical.FuzzyNumber = √(3) // TODO (temporary) this should be of type Valuable (#482)
    val x: Expression = Literal(root3) :* Eager.two
    val y: Expression = Expression(Eager.two).reciprocal
    val result = p(Product ~ x ~ y)
    result shouldBe em.Match(Literal(root3))
  }
  // TODO Issue #140
  // NOTE Expression.apply(String) was removed in 1.13.0; the interpolators that replaced it live
  // in the parse module, which these tests cannot use, so this calls the conversion directly.
  it should "simplify root4 * 2 / 2 part 1" in {
    val x = Expression.fromString("√4") :* Eager.two
    val y: Expression = Expression(Eager.two).reciprocal
    val product = x :* y
    // NOTE this simplified to [√4] until #828, when the 2 stopped being folded into the root;
    // √4 now normalizes to 2 before the 2 and ½ cancel.
    product.simplify.render shouldBe "2"
    product.materialize shouldBe Eager.two
  }
  it should "simplify root4 * 2 / 2 part 2" in {
    BiFunction(Literal(4), Half, Power).materialize shouldBe WholeNumber(2)
  }
  it should "distribute" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val a = BiFunction(One, Two, Sum)
    val b = BiFunction(Two, One, Sum)
    val z = p(Product ~ a ~ b)
    z shouldBe em.Match(Literal(WholeNumber(9))(None))
  }
  it should "distributeProductSum a" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val a = BiFunction(One, Two, Sum)
    val b = BiFunction(Two, One, Sum)
    val z = p(Product ~ a ~ b)
    z shouldBe em.Match(Expression(9))
  }
  it should "distributeProductSum b" in {
    import Rational.r
    val x = Eager("2.00")
    val y = Eager("3.00")
    val a = BiFunction(One, Literal(x), Sum)
    val b = BiFunction(Literal(half), Literal(y), Sum)
    val z = a :* b
    z.evaluateAsIs shouldBe Some(Eager(numerical.RealField(r"21/2")))
  }
  it should "distributeProductPower on root(3) * root(3)" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val x = Expression(3).sqrt
    val q = p(Product ~ x ~ x)
    q should matchPattern { case em.Match(_) => }
    q.get.materialize shouldBe Eager(3)
  }

  behavior of "simplifyAggregate"
  it should "asAggregate" in {
    val root3: Expression = Expression(3).sqrt
    val x: BiFunction = (root3 :* root3.reciprocal * Eager(3)).asInstanceOf[BiFunction]
    asAggregate(x).get shouldBe Aggregate(Product, Seq(root3, root3.reciprocal, Eager(3)))
  }

  it should "simplifyAggregate 1" in {
    val p = em.simplifyAggregate
    val x: Aggregate = Aggregate.total(One, 3, -3)
    val result: em.MatchResult[Expression] = p(x)
    result shouldBe em.Match(One)
  }
  it should "simplifyAggregate 2" in {
    val root3 = Expression(3).sqrt
    val p = em.simplifyAggregate
    val x: Aggregate = Aggregate.total(One, root3, -root3)
    val result: em.MatchResult[Expression] = p(x)
    result shouldBe em.Match(One)
  }
  it should "simplifyAggregate 3" in {
    val root3 = Expression(3).sqrt
    val p = em.simplifyAggregate
    val x: Aggregate = Aggregate(Product, Seq(One, root3, root3.reciprocal))
    x.simplify shouldBe One
    val result: em.MatchResult[Expression] = p(x)
    result shouldBe em.Match(One)
    println(s"simplifyAggregate 3: x=$x; simplified=${x.simplify}; result=$result")
  }
  it should "simplifyAggregate 4" in {
    val root3 = Expression(3).sqrt
    val p = em.simplifyAggregate
    val x: Aggregate = Aggregate(Product, Seq(root3, One, root3.reciprocal))
    val result: em.MatchResult[Expression] = p(x)
    result shouldBe em.Match(One)
    //    println(s"simplifyAggregate 4: x=${x.render}; simplified=${x.simplify.render}; result=$result")
  }
  it should "simplifyAggregate 5" in {
    val root3: Expression = Expression(3).sqrt
    val x: BiFunction = (root3 :* root3.reciprocal * Eager(3)).asInstanceOf[BiFunction]
    val x1: Expression = asAggregate(x).get
    //    println(s"x1=$x1\nx2=$x2")
    val simplified = x1.simplify
    //    println(s"simplifyAggregate 5:\n  x1=${x1.render};\n  x1 simplified=${x1.simplify.render};\n  x2 simplified=${x2.simplify.render}")
    val asIs = simplified.evaluateAsIs
    asIs shouldBe Some(Eager(3))
  }


  behavior of "simplify"
  it should "cancel addition and subtraction (a)" in {
    val x = Pi :+ 3 - 3
    val simplified = x.simplify
    simplified.evaluateAsIs shouldBe Some(Eager.pi)
  }
  it should "use multiply instead of addition" in {
    val x = Pi :+ Pi
    val simplified = x.simplify
    simplified shouldBe Pi * 2
  }
  it should "work for Negate" in {
    val x = expr.UniFunction(One, Negate)
    x.simplify shouldBe MinusOne
  }
  it should "work for Negate Negate" in {
    val x = expr.UniFunction(expr.UniFunction(One, Negate), Negate)
    x.simplify shouldBe One
  }
  it should "work for Reciprocal" in {
    val x = expr.UniFunction(Two, Reciprocal)
    x.simplify shouldBe Literal(half)
  }
  it should "work for Reciprocal Reciprocal" in {
    val x = expr.UniFunction(expr.UniFunction(Pi, Reciprocal), Reciprocal)
    x.simplify shouldBe Pi
  }
  it should "work for Negate Zero" in {
    val x = expr.UniFunction(Zero, Negate).simplify
    x shouldBe Zero
  }
  it should "work for Negate MinusOne" in {
    val x = expr.UniFunction(MinusOne, Negate).simplify
    x shouldBe One
  }
  it should "work for Reciprocal Zero" in {
    val x = expr.UniFunction(Zero, Reciprocal).simplify
    x shouldBe Expression(infinity)
  }
  it should "work for Reciprocal One" in {
    val x = expr.UniFunction(One, Reciprocal).simplify
    x shouldBe One
  }
  it should "work for Reciprocal Two" in {
    val x = expr.UniFunction(Two, Reciprocal).simplify
    x shouldBe Literal(half)
  }
  it should "work for Exp Infinity" in {
    val expression = Expression(infinity)
    val x = expr.UniFunction(expression, Exp).simplify
    println(s"exp(∞) simplified to: $x (class: ${x.getClass.getSimpleName})")
    x shouldBe Infinity
  }
  it should "work for Exp neg Infinity" in {
    val x = expr.UniFunction(Expression(infinity.negate), Exp).simplify
    x shouldBe Zero
  }
  it should "work for Exp Zero" in {
    val x = expr.UniFunction(Zero, Exp)
    x.simplify shouldBe One
  }
  it should "work for Exp One" in {
    val x = expr.UniFunction(One, Exp)
    x.simplify shouldBe E
  }
  it should "work for Ln Zero" in {
    val x = expr.UniFunction(Zero, Ln)
    x.simplify shouldBe UniFunction(Infinity, Negate)
  }
  it should "work for Ln One" in {
    val x = expr.UniFunction(One, Ln)
    x.simplify shouldBe Zero
  }
  it should "work for Ln e" in {
    val x = expr.UniFunction(Eager.e, Ln)
    x.simplify shouldBe One
  }
  it should "work for Sine 0" in {
    val x = expr.UniFunction(Angle.zero, Sine)
    val simplify = x.simplify
    simplify shouldBe Zero
  }
  it should "work for Sine pi/2" in {
    val x = expr.UniFunction(Angle.piBy2, Sine)
    x.simplify shouldBe One
  }
  it should "work for Sine pi" in {
    val x = expr.UniFunction(Pi, Sine)
    x.simplify shouldBe Zero
  }
  it should "work for Cosine 0" in {
    val x = expr.UniFunction(Angle.zero, Cosine)
    x.simplify shouldBe One
  }
  it should "work for Cosine pi/2" in {
    val x = expr.UniFunction(Literal(piBy2), Cosine)
    x.simplify shouldBe Zero
  }
  it should "work for Cosine pi" in {
    val x = expr.UniFunction(Pi, Cosine)
    x.simplify shouldBe MinusOne
  }

  behavior of "simplify rather than matchSimpler"
  it should "matchSimpler 1" in {
    import BiFunction.*
    val x: Expression = Eager.pi
    (Sum ~ x ~ Zero).simplify shouldBe x
    (Sum ~ Zero ~ x).simplify shouldBe x
    (Product ~ x ~ One).simplify shouldBe x
    (Product ~ One ~ x).simplify shouldBe x
    (Product ~ x ~ Zero).simplify shouldBe Zero
    (Product ~ Zero ~ x).simplify shouldBe Zero
    (Power ~ x ~ One).simplify shouldBe x
  }
  it should "identitiesMatcher 1" in {
    import BiFunction.*
    val x: Expression = Eager.pi
    (Sum ~ x ~ Zero).simplify shouldBe x
    (Sum ~ Zero ~ x).simplify shouldBe x
    (Product ~ x ~ One).simplify shouldBe x
    (Product ~ One ~ x).simplify shouldBe x
    (Product ~ x ~ Zero).simplify shouldBe Zero
    (Product ~ Zero ~ x).simplify shouldBe Zero
    (Power ~ x ~ One).simplify shouldBe x
  }
  it should "handle Sum" in {
    import BiFunction.*
    (Sum ~ Two ~ Zero).simplify shouldBe Two
    (Sum ~ Zero ~ Two).simplify shouldBe Two
    (Sum ~ Two ~ Two).simplify shouldBe ValueExpression(4)
    (Sum ~ One ~ Two).simplify shouldBe ValueExpression(3)
//    (Sum ~ One ~ Literal(root2)).simplify shouldBe (ValueExpression(3))  // This one is not supposed to match
  }
  it should "handle Product" in {
    import BiFunction.*
    (Product ~ One ~ Zero).simplify shouldBe Zero
    (Product ~ Zero ~ One).simplify shouldBe Zero
    (Product ~ Two ~ One).simplify shouldBe Two
    (Product ~ One ~ Two).simplify shouldBe Two
    (Product ~ Two ~ Two).simplify shouldBe ValueExpression(WholeNumber(4))
    (Product ~ Two ~ ValueExpression(3)).simplify shouldBe ValueExpression(WholeNumber(6))
  }
  it should "handle Power" in {
    import BiFunction.*
    (Power ~ Two ~ Zero).simplify shouldBe One
    (Power ~ Two ~ One).simplify shouldBe Two
    (Power ~ One ~ Two).simplify shouldBe One
    (Power ~ Two ~ Two).simplify shouldBe ValueExpression(4)
  }
  it should "cancel -1 and - 1" in {
    import BiFunction.*
    sb.append("cancel -1 and - 1:\n")
    val x: Expression = Expression.one
    val y = Expression.minusOne
    (Sum ~ y ~ x).simplify shouldBe Zero
  }
  it should "cancel multiplication and division" in {
    import BiFunction.*
    //    val p = Expression.matchSimpler
    val x = Literal(Eager.pi) :* 2
    val y = One / 2
    val result = (Product ~ x ~ y).simplify
    result shouldBe Pi
  }
  it should "cancel multiplication and division with simplify" in {
    val x = Literal(Eager.pi) * 2
    val y = One / 2
    (x * y).simplify shouldBe Pi
  }
  it should "simplify sqrt(7)∧2" in {
    val x: Expression = Expression(7)
    val y = x.sqrt
    val z = y ∧ 2
    val q = z.simplify
    q shouldBe Expression(7)
  }
  it should "cancel 1 and - -1" in {
    sb.append("cancel 1 and - -1:\n")
    val x: Expression = Expression.one
    val y = -x
    val z = x :+ y
    val p = z.simplify
    p should matchPattern { case Zero => }
  }
  it should "cancel 1 and - -1 b" in {
    sb.append("cancel 1 and - -1 b:\n")
    val x: Expression = Expression.one
    val y = MinusOne * x
    val z = x :+ y
    val p = z.simplify
    p should matchPattern { case Zero => }
  }
  it should "cancel 2 * 1/2 (a)" in {
    val x = Expression.one * 2
    val y = x.reciprocal
    val z = x * y
    val p = z.simplify
    p shouldBe One
  }
  it should "cancel 2 * 1/2 (b)" in {
    val x = Expression(2) * Expression.one
    val y = x.reciprocal
    val z = y * x
    val p = z.simplify
    p shouldBe One
  }
  it should "cancel ∧2 and sqrt for 7" in {
    val seven = Expression(7)
    val x: Expression = seven.sqrt
    val y = x ∧ 2
    val p = y.simplify
    p shouldBe seven
  }
  it should "show that lazy evaluation sometimes works even when you don't use it (a)" in {
    val seven = Expression(7)
    val x: Expression = seven.sqrt
    val y = x ∧ two
    val simplify = y.simplify
    simplify.isExact shouldBe true
    simplify shouldBe seven
  }
  it should "cancel multiplication and division 2" in {
    val x = Literal(Eager.pi) * 2 / 2
    x.simplify shouldBe Pi
  }
  it should "cancel multiplication and division backwards" in {
    val x = Literal(Eager.pi) / 2 * 2
    x.simplify shouldBe Pi
  }
  it should "cancel 1 and - -1 (a)" in {
    val x: Expression = Expression.one
    val y = -x
    val z = x :+ y
    z.simplify shouldBe Zero
  }
  it should "cancel 2 and * 1/2" in {
    val x = Expression.one * 2
    val y = x.reciprocal
    val z = x * y
    z.simplify shouldBe One
  }
  it should "cancel 2 * 1/2" in {
    val x = Expression.one * 2
    val y = x.reciprocal
    val z = y * x
    z.simplify shouldBe One
  }
  it should "cancel ∧2 and sqrt" in {
    val seven = Expression(7)
    val x: Expression = seven.sqrt
    val y = x ∧ 2
    y.simplify shouldBe Expression(7)
  }
  it should "cancel addition and subtraction of 3" in {
    val x = One :+ 3 - 3
    x.simplify shouldBe One
  }
  it should "cancel addition and subtraction of e" in {
    val y: Expression = One :+ E
    val z = y :+ expr.UniFunction(E, Negate)
    z.simplify shouldBe One
  }
  it should "work for multi-levels 1" in {
    val x = (One :+ 3 - 3) * (Two / 4)
    x.simplify shouldBe Half
  }
  it should "work for multi-levels 2" in {
    val x = (One :+ E - E) * (Pi / 4)
    val simpler = x.simplify
    simpler shouldBe Literal(Angle(Rational.quarter))(Some("¼𝛑"))
  }

  behavior of "complementaryTermsEliminatorAggregate"
  it should "eliminate * 2 / 2 in Aggregate" in {
    val x = Aggregate.product(Pi, 2, Reciprocal(Eager.two))
    val p: em.Matcher[Aggregate, Expression] = em.complementaryTermsEliminatorAggregate
    val result: em.MatchResult[Expression] = p(x)
    result shouldBe em.Match(Aggregate.product(Pi))
  }
  it should "eliminate 2 :+ -2 in Aggregate" in {
    val x = Aggregate.total(Pi, 2, Negate(Eager.two))
    val p: em.Matcher[Aggregate, Expression] = em.complementaryTermsEliminatorAggregate
    val result: em.MatchResult[Expression] = p(x)
    result shouldBe em.Match(Aggregate.total(Pi))
  }
  it should "eliminate √3 and -√3 in Aggregate" in {
    val root3 = Expression(3).sqrt
    val x = Aggregate.total(3, root3, expr.UniFunction(root3, Negate), -1)
    val p: em.Matcher[Aggregate, Expression] = em.complementaryTermsEliminatorAggregate
    val result: em.MatchResult[Expression] = p(x)
    result shouldBe em.Match(Aggregate.total(-1, 3))
  }
  it should "eliminate square root ∧ 2 in Aggregate" in {
    val x = Aggregate.total(Pi, 2, Negate(Eager.two))
    val p: em.Matcher[Aggregate, Expression] = em.complementaryTermsEliminatorAggregate
    val result: em.MatchResult[Expression] = p(x)
    result shouldBe em.Match(Aggregate.total(Pi))
  }
  behavior of "simplifyAtomic"
  it should "leave atomic expression as is" in {
    val p = matchSimpler
    val x: Expression = One
    val result = p(x)
    result shouldBe em.Miss("AtomicExpression: simplifyAtomic: NamedConstant", One)
  }
  it should "simplify literal expression one" in {
    val p = matchSimpler
    val x: Expression = Literal(Eager.one)
    val result = p(x)
    result shouldBe em.Match(One)
  }
  it should "simplify literal expression pi" in {
    val p = matchSimpler
    val x: Expression = Literal(Eager.pi)
    val result = p(x)
    result shouldBe em.Match(Pi)
  }

  behavior of "simplify aggregate, etc."
  it should "aggregate 1" in {
    val target = One * Pi :+ Two * MinusOne
    target match {
      case biFunction: BiFunction =>
        val result = em.matchBiFunctionAsAggregate(biFunction)
        result.successful shouldBe false
    }
  }
  it should "aggregate 2" in {
    val target = One * Pi :+ Two * MinusOne :+ Two
    target match {
      case biFunction: BiFunction =>
        val result = em.matchBiFunctionAsAggregate(biFunction)
        result.successful shouldBe true
        result.get shouldBe Pi
    }
  }
  it should "simplify aggregate 1" in {
    val x: Expression = Aggregate(Sum, Seq(One, 3, -3))
    //val result: em.MatchResult[Field] = em.simplifier(x) map (_.materialize)
    val result: Valuable = x.simplify.materialize
    result should matchPattern { case Eager.one => }
  }
  // TODO Issue #140
  it should "simplify aggregate 1a" in {
    // NOTE: this does not create an Aggregate but instead creates a BiFunction and succeeds.
    val biFunction: Expression = BiFunction(Pi, -Pi, Sum)
    val literalAngleZero: Expression = biFunction.simplify
    literalAngleZero shouldBe Literal(Angle.zero)
    literalAngleZero.materialize shouldBe Angle.zero

    // NOTE this part was marked "not working yet" (#493), but it runs and passes: the complementary
    // terms evaluator now cancels Pi against -Pi in an Aggregate as it does in a BiFunction.
    val target: Expression = Aggregate(Sum, Seq(Pi, -Pi))
    val simplify = target.simplify
    simplify shouldBe Literal(Angle.zero)
  }

  it should "simplify aggregate 2a" in {
    val target: Expression = Aggregate(Sum, Seq(Pi, -Pi))
    val simplify = target.simplify
    val result: Valuable = simplify.materialize
    result shouldBe Angle.zero
  }
  // TODO Issue #140
  it should "simplify aggregate 2b" in {
    // NOTE: this does not create a Aggregate but instead creates a BiFunction.
    val target: Expression = CompositeExpression.create(Sum, Eager.pi, Angle.negPi)
    //val expected = ExactNumber(0, Radian) // Ideally, the result should equal this but for now, we only test isZero.
    //val result: em.MatchResult[Field] = em.simplifier(target.simplify) map (_.materialize)
    val result = target.simplify.materialize
    // NOTE this asserted `result shouldBe Angle.zero` until 1.12.0, and that passed by luck.
    // `Angle.negPi` used to be its own normal form; once -𝛑 normalizes to +𝛑 (#668, following the
    // rule in `Modulo.normalize`) this materializes as `Angle(2)` instead. 2𝛑 and 0 are the same
    // point, and the expression layer deliberately does not normalize angles -- see
    // `Expression.normalizeIfAppropriate`, "we don't want to turn 2𝛑 into zero" -- so the
    // assertion is now written against the normal form, which is what the test actually means.
    //
    // There is a real defect behind this and it is NOT about normalization: `target.simplify`
    // renders as `0𝛑` while `target.simplify.materialize` gives `Angle(2)`. Simplify and
    // materialize disagree about the same expression. Filed as #670, together with the rule that
    // an angle-valued expression should be modulated while an angle on the way to a number should
    // not. This test deliberately does not pin the un-normalized value, because it is not yet
    // explained and #670 is expected to change it.
    result match {
      case a: Angle =>
        a.normalize shouldBe Angle.zero
      case x =>
        fail(s"expected an Angle but got $x")
    }
    //    result match {
    //      case em.Match(x: Field) =>
    //        convertToNumber(x).isZero shouldBe true
    //      case _ => fail("expected a Field")
    //    }
  }
  it should "simplify binary expression 3" in {
    val target: Expression = BiFunction(Literal(root2), Literal(root2) * MinusOne, Sum)
    //val value1 = em.simplifier(target)
    val value1 = target.simplify
    value1 shouldBe Zero

    val result = value1.materialize
    result shouldBe Eager.zero
    //    val result = value1 map (_.materialize)
    //    result match {
    //      case em.Match(x: Field) => convertToNumber(x) shouldBe Number.zero
    //      case x => fail(s"expected a Match(Field) but got $x")
    //    }
  }
  it should "simplify aggregate 3a" in {
    val target: Expression = Aggregate(Sum, Seq(Literal(root2), Literal(root2) * Eager.minusOne))
    val result = target.simplify.materialize
    result shouldBe Eager.zero
  }
  it should "simplify aggregate 4a" in {
    val target: Expression = Aggregate(Sum, Seq(One, E, expr.UniFunction(E, Negate)))
    val result = target.simplify
    result shouldBe One
  }
  // Was Issue #88 but that was fixed a while ago.
  it should "simplify aggregate 4b" in {
    val root3 = Expression(3).sqrt
    val root3PlusOne = root3 plus Expression.one
    val root3MinusOne = root3 plus Expression(Eager.minusOne)
    val expression = root3PlusOne * root3MinusOne
    val result = expression.simplify
    //val result = em.simplifier(expression)
    result shouldBe Two
  }

  behavior of "simplifyAndEvaluate (a)"
  it should "show ∧2 and sqrt for illustrative purposes (a)" in {
    val y: Expression = ValueExpression(7).sqrt ∧ Eager.two
    y.materialize shouldBe Eager(7)
  }
  it should "evaluate E * 2" in {
    // NOTE one digit wider since #702: a product states its own rounding, and 2e is a product.
    // NOTE (#706) narrows from [14] to [12]: Rule 1 combines in quadrature rather than applying
    // sqrt(2) to the larger magnitude whatever the ratio. The product's own rounding is still in
    // the figure -- it is the rule above it that stopped inflating.
    (Literal(Eager.e) * 2).materialize.render shouldBe "5.43656365691809≈" // #900: its fuzz is noise, so the shortest decimal within it, marked ≈; #874 had the same digits marked *; the places never understate the fuzz; #591 had "5.436563656918090*", and before that "5.4365636569180900[12]"
  }

  behavior of "simplifyTerms"
  it should "work for BiFunction 1" in {
    val target: CompositeExpression = BiFunction(Two * Two, MinusOne * MinusOne, Sum)
    //val result: Expression = em.simplifyTerms(target)
    val result: Expression = Expression.simplifyOperands(target).getOrElse(target)

    result shouldBe BiFunction(4, One, Sum)
  }
  it should "work for BiFunction 2" in {
    val target: CompositeExpression = BiFunction(Two, MinusOne, Sum)
    //val result: Expression = em.simplifyTerms(target)
    val result: Expression = Expression.simplifyOperands(target).getOrElse(target)
    result shouldBe target
  }
  it should "work for UniFunction" in {
    val target: CompositeExpression = expr.UniFunction(Two * Two, Negate)
    //val result: Expression = em.simplifyTerms(target)
    val result: Expression = Expression.simplifyOperands(target).getOrElse(target)
    result shouldBe expr.UniFunction(4, Negate)
  }
  it should "work for Aggregate total" in {
    val target: CompositeExpression = Aggregate.total(Two * Two, MinusOne * MinusOne)
    //val result: Expression = em.simplifyTerms(target)
    val result: Expression = Expression.simplifyOperands(target).getOrElse(target)
    result shouldBe Aggregate(Sum, Seq(4, One))
  }
  it should "work for Aggregate product 1" in {
    val target: CompositeExpression = Aggregate.product(Two * Two, MinusOne * MinusOne)
    //val result: Expression = em.simplifyTerms(target)
    //    Expression.identitiesMatcher
    val result: Expression = Expression.simplifyOperands(target).getOrElse(target)
    result shouldBe Aggregate(Product, Seq(4, One))
  }

  behavior of "biFunctionAggregator"
  it should "work for 7 :+ 2 - 3 a" in {
    val x: Expression = Expression(7) :+ 2 - 3
    x shouldBe BiFunction(Literal(WholeNumber(7))(Some("7")), MinusOne, Sum)
    x.materialize shouldBe Eager(6)
  }
  it should "work for 7 :+ 2 - 3 b" in {
    val x: Expression = Expression(7) :+ 2 :+ -3
    val result = x match {
      case b: BiFunction => em.matchBiFunctionAsAggregate(b)
      case _ => em.Miss("not a BiFunction chain", x)
    }
    result.successful shouldBe true
    result shouldBe em.Match(Literal(6))
    result.get.materialize shouldBe Eager(6)
  }
  it should "work for 7 * 2 * -3" in {
    val x: Expression = Expression(7) * 2 * -3
    //val p = em.matchBiFunction & em.biFunctionAggregator
    //val result = p(x)
    val result = x match {
      case b: BiFunction => em.matchBiFunctionAsAggregate(b)
      case _ => em.Miss("not a BiFunction chain", x)
    }
    result shouldBe em.Match(Literal(-42))
  }

  behavior of "biFunctionSimplifier"
  it should "work for square of square root" in {
    val p = Expression.matchSimpler
    val seven = Expression(7)
    val x: Expression = seven.sqrt
    val y = x ∧ 2
    val z = p(y)
    z.successful shouldBe true
    z.get shouldBe seven
  }
  it should "work for products" in {
    val p = Expression.matchSimpler
    val x: Expression = 7 * 2
    val y = x * 3
    val z: ExpressionMatchers#MatchResult[Expression] = p(y)
    z.successful shouldBe true
    z.get.materialize shouldBe Eager(numerical.RealField(42))
  }
  it should "work for sums" in {
    val p = Expression.matchSimpler
    val seven = Expression(7)
    val x: Expression = seven :+ 2
    val y = x :+ 3
    val z: ExpressionMatchers#MatchResult[Expression] = p(y)
    z.successful shouldBe true
    z.get.materialize shouldBe Eager(numerical.RealField(12))
  }
  it should "gather powers of 2 and * 1/2" in {
    val x: Expression = 7
    val y = x.sqrt
    val z = y ∧ 2
    val p = Expression.matchSimpler
    p(z) shouldBe em.Match(Expression(7))
  }

  behavior of "matchSimplifyDyadicTerms"

  // NOTE these were commented out as calls on `em.matchSimplifyDyadicTerms` with
  // `import em.TildeOps`. Neither exists: the matcher is reached through
  // `Expression.matchSimpler` now, and the tilde syntax comes from `import BiFunction.*`, as the
  // live "matchSimplifyDyadicTermsTwoLevels" and "biFunctionSimplifier" tests below show. That
  // is the only change (#677). The identity cases they assert are also covered by
  // "biFunctionSimplifier should simplify"; what these add is the folding of two literals.
  //
  // The fifth of them, "cancel -1 and - 1", is deleted rather than restored: it asserted
  // `Sum ~ -One ~ One` is Zero, and the live "matchSimplifyDyadicTermsTwoLevels should match 1"
  // asserts that in both operand orders already.
  it should "handle Sum" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Sum ~ Two ~ Zero) shouldBe em.Match(Two)
    p(Sum ~ Zero ~ Two) shouldBe em.Match(Two)
    p(Sum ~ Two ~ Two) shouldBe em.Match(Literal(4))
    p(Sum ~ One ~ Two) shouldBe em.Match(Literal(3))
    // NOTE the following should Miss but instead, it generates an inexact match.
    //    p(Sum ~ One ~ Literal(root2)) should matchPattern { case em.Miss(_,_) => }
  }
  it should "handle Product" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Product ~ One ~ Zero) shouldBe em.Match(Zero)
    p(Product ~ Zero ~ One) shouldBe em.Match(Zero)
    p(Product ~ Two ~ One) shouldBe em.Match(Two)
    p(Product ~ One ~ Two) shouldBe em.Match(Two)
    p(Product ~ Two ~ Two) shouldBe em.Match(Literal(4))
    p(Product ~ Two ~ Literal(3)) shouldBe em.Match(Literal(6))
  }
  it should "handle Power" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Power ~ Two ~ Zero) shouldBe em.Match(One)
    p(Power ~ Two ~ One) shouldBe em.Match(Two)
    p(Power ~ One ~ Two) shouldBe em.Match(One)
    p(Power ~ Two ~ Two) shouldBe em.Match(Literal(4))
  }
  it should "cancel multiplication and division" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val x = Literal(Eager.pi) * 2
    val y = One / 2
    val result = p(Product ~ x ~ y)
    result shouldBe em.Match(Pi)
  }

  behavior of "matchComplementary"
  // TODO Issue #140
  it should "cancel plus and minus" in {
    val p = Expression.matchSimpler
    val x = Literal(Eager.pi)
    val y = -x
    val result = p(BiFunction(x, y, Sum))
    // NOTE as with "simplify aggregate 2b" above, this asserted `IsEager(Angle.zero)` until
    // 1.12.0 and passed only because `Angle.negPi` was its own normal form (#668). The sum is
    // still zero; it now arrives as a multiple of a whole turn, which the expression layer
    // deliberately leaves un-normalized (#670). Asserting the normal form is what the test means.
    result match {
      case em.Match(IsEager(a: Angle)) =>
        a.normalize shouldBe Angle.zero
      case x =>
        fail(s"expected a Match of an Angle but got $x")
    }
  }

  // NOTE these two are #670 itself, stated as tests. The rule is that an angle-valued result is
  // modulated while an angle on its way to a number of some other sort keeps its whole turns,
  // and before 1.12.0 only the second half held. Each test asserts the un-modulated value as
  // well as the answer, deliberately: without that, both would pass just as well if addition
  // went back to modulating, and then neither would be checking anything.
  it should "keep the whole turn in a sum of two half-turns" in {
    val wholeTurn = BiFunction(Literal(Eager.pi), Literal(Eager.pi), Sum)
    wholeTurn.materialize match {
      case a: Angle =>
        a should not be Angle.zero
        a.normalize shouldBe Angle.zero
      case x =>
        fail(s"expected an Angle but got $x")
    }
  }

  it should "still fold sine of a whole turn exactly" in {
    // The angle reaching Sine is Angle(2), not Angle(0), so this passes only because
    // SineCos.applyExact modulates at its point of use. That is the design in miniature.
    BiFunction(Literal(Eager.pi), Literal(Eager.pi), Sum).sin.materialize shouldBe Eager.zero
  }

  behavior of "matchDyadicTrivial"
  it should "handle Sum" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Sum ~ Two ~ Zero) shouldBe em.Match(Two)
    p(Sum ~ Zero ~ Two) shouldBe em.Match(Two)
    p(Sum ~ Two ~ Two) shouldBe em.Match(Expression(4))
    p(Sum ~ One ~ Two) shouldBe em.Match(Literal(Eager(3)))
  }
  it should "handle Product" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Product ~ One ~ Zero) shouldBe em.Match(Zero)
    p(Product ~ Zero ~ One) shouldBe em.Match(Zero)
    p(Product ~ Two ~ One) shouldBe em.Match(Two)
    p(Product ~ One ~ Two) shouldBe em.Match(Two)
    p(Product ~ Two ~ Two) shouldBe em.Match(Expression(4))
    p(BiFunction(Two, 3, Product)) shouldBe em.Match(Expression(6))
  }
  it should "handle Power 1" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Power ~ Two ~ Zero) shouldBe em.Match(One)
    p(Power ~ Two ~ One) shouldBe em.Match(Two)
    p(Power ~ One ~ Two) shouldBe em.Match(One)
    p(Power ~ Two ~ Two) shouldBe em.Match(Expression(4))
  }
  it should "handle Power 2" in {
    import BiFunction.*
//    val p = Expression.matchSimpler
    (Power ~ Literal(Eager.root2) ~ Two).simplify shouldBe Two
  }
  it should "cancel multiplication and division" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val x = Literal(Angle.pi) * 2
    val y = One / 2
    val result = p(Product ~ x ~ y)
    result shouldBe em.Match(Pi)
  }
  it should "cancel value and reciprocal 1" in {
    val p = em.matchComplementaryExpressions
    val x = Literal(Angle.pi)
    val y = expr.UniFunction(x, Reciprocal)
    val result = p(Product ~ x ~ y)
    result should matchPattern { case em.Match(One) => }
  }
  it should "cancel value and reciprocal 2" in {
    val p = em.matchComplementaryExpressions
    val x = Literal(Angle.pi)
    val y = expr.UniFunction(x, Reciprocal)
    val result = p(Product ~ y ~ x)
    result should matchPattern { case em.Match(One) => }
  }

  behavior of "matchComplementaryExpressions"
  it should "work for plus and minus" in {
    em.matchComplementaryExpressions(Sum ~ One ~ expr.UniFunction(One, Negate)) shouldBe em.Match(Zero)
    em.matchComplementaryExpressions(Sum ~ expr.UniFunction(One, Negate) ~ One) shouldBe em.Match(Zero)
    em.matchComplementaryExpressions(Sum ~ BiFunction(Two, One, Sum) ~ expr.UniFunction(One, Negate)) shouldBe em.Match(Two)
    em.matchComplementaryExpressions(Sum ~ expr.UniFunction(One, Negate) ~ BiFunction(Two, One, Sum)) shouldBe em.Match(Two)
    em.matchComplementaryExpressions(Sum ~ BiFunction(One, Two, Sum) ~ expr.UniFunction(One, Negate)) shouldBe em.Match(Two)
    em.matchComplementaryExpressions(Sum ~ expr.UniFunction(One, Negate) ~ BiFunction(One, Two, Sum)) shouldBe em.Match(Two)
  }
  it should "work for reciprocals" in {
    em.matchComplementaryExpressions(Product ~ Two ~ expr.UniFunction(Two, Reciprocal)) shouldBe em.Match(One)
    em.matchComplementaryExpressions(Product ~ expr.UniFunction(Two, Reciprocal) ~ Two) shouldBe em.Match(One)
    em.matchComplementaryExpressions(Product ~ BiFunction(Two, One, Product) ~ expr.UniFunction(Two, Reciprocal)) shouldBe em.Match(One)
    em.matchComplementaryExpressions(Product ~ expr.UniFunction(Two, Reciprocal) ~ BiFunction(Two, One, Product)) shouldBe em.Match(One)
    em.matchComplementaryExpressions(Product ~ BiFunction(One, Two, Product) ~ expr.UniFunction(Two, Reciprocal)) shouldBe em.Match(One)
    em.matchComplementaryExpressions(Product ~ expr.UniFunction(Two, Reciprocal) ~ BiFunction(One, Two, Product)) shouldBe em.Match(One)
    val root3 = Expression(3).sqrt
    em.matchComplementaryExpressions(Product ~ expr.UniFunction(root3, Reciprocal) ~ root3) shouldBe em.Match(One)
  }

  behavior of "matchSimplifyDyadicTermsTwoLevels"

  it should "match 1" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    // CONSIDER these shouldn't be handled by matchSimplifyDyadicTermsTwoLevels since they are handled by matchComplementary (#484)
    p(Sum ~ One ~ expr.UniFunction(One, Negate)) shouldBe em.Match(Zero)
    p(Sum ~ expr.UniFunction(One, Negate) ~ One) shouldBe em.Match(Zero)
  }
  it should "match 2" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Sum ~ One ~ expr.UniFunction(Pi, Cosine)) shouldBe em.Match(Zero)
    p(Sum ~ expr.UniFunction(Pi, Cosine) ~ One) shouldBe em.Match(Zero)
    p(Sum ~ expr.UniFunction(Angle.zero, Cosine) ~ expr.UniFunction(Pi, Cosine)) shouldBe em.Match(Zero)
  }

  behavior of "biFunctionSimplifier"

  it should "simplify" in {
    val p = Expression.matchSimpler
    p(BiFunction(Two, Zero, Sum)) shouldBe em.Match(Two)
    p(BiFunction(Zero, Two, Sum)) shouldBe em.Match(Two)
    p(BiFunction(Two, One, Product)) shouldBe em.Match(Two)
    p(BiFunction(One, Two, Product)) shouldBe em.Match(Two)
    p(BiFunction(Two, One, Power)) shouldBe em.Match(Two)
    p(BiFunction(One, Two, Power)) shouldBe em.Match(One)
  }
  it should "simplify √3 * -1 as -√3" in {
    val root3 = Expression(3).sqrt
    val expression = BiFunction(root3, MinusOne, Product)
    val simplify = expression.simplify
    simplify shouldBe expr.UniFunction(Literal(InversePower(2,3)), Negate)
  }
  it should "simplify √3 * 1 as √3" in {
    val root3 = Expression(3).sqrt
    val expression = BiFunction(root3, One, Product)
    expression.simplify shouldBe Literal(InversePower(2,3))
  }

  it should "simplify (√3 :+ 1)(√3 - 1) as 2 exactly" in {
    //    val em = eml // Ln this unit test
    // Expect matches:
    // matchTwoDyadicTripleLevels: Match: *~+~{3 ^ (2 ^ -1)}~1~+~{3 ^ (2 ^ -1)}~(1 * -1)
    // matchTwoDyadicTripleLevels: Match: *~^~3~(2 ^ -1)~^~3~(2 ^ -1)
    // simplifier: Match: 3
    // matchDyadicTrivial: Match: 3
    // biFunctionTransformer: Match: 3
    // biFunctionSimplifier: Match: 3
    // simplifier: Match: 3
    // matchAndCollectTwoDyadicLevels: Match: 3
    // matchDyadicTwoLevels: Match: 3
    // matchTwoDyadicLevelsR: Match: *~1~^~3~(2 ^ -1)
    // exactFieldMaterializer: Match: -1
    // matchTwoDyadicTripleLevels: Match: *~^~3~(2 ^ -1)~*~1~-1
    // matchTwoDyadicLevelsL: Match: *~^~3~(2 ^ -1)~(1 * -1)
    // matchTwoDyadicLevelsR: Match: *~{3 ^ (2 ^ -1)}~*~1~-1
    // exactFieldMaterializer: Match: 1
    // exactFieldMaterializer: Match: -1 (twice)
    // matchTwoDyadicLevelsR: Match: *~-1~^~3~(2 ^ -1)
    // matchTwoDyadicLevelsR: Match: *~-1~^~3~(2 ^ -1)
    // exactFieldMaterializer: Match: -1
    // simplifier: Match: 2
    // matchAndCollectTwoDyadicLevels: Match: 2
    // matchDyadicTwoLevels: Match: 2
    // simplifier: Match: 2
    // evaluateExactDyadicTriple: Match: 2
    val root3 = Expression(3).sqrt
    // biFunctionTransformer: Match: 2
    // biFunctionSimplifier: Match: 2
    val x: Expression = (root3 :+ 1) * (root3 - 1)
    val z: Expression = x.simplify
    z shouldBe Expression(2)
  }
  it should "evaluate (√3 :+ 1)(√3 :+ -1) as 2 exactly" in {
    val root3: Expression = Expression(3).sqrt
    val x: Expression = (root3 :+ 1) * (root3 :+ MinusOne)
    //val p = em.biFunctionSimplifier
    //val q: em.MatchResult[Expression] = p(x)
    val q: em.MatchResult[Expression] = em.Match(x.simplify)
    q.successful shouldBe true
  }
  it should "biFunctionSimplifier on (1 :+ -3)" in {
    //val p: em.ExpressionTransformer = em.biFunctionSimplifier
    val r: BiFunction = BiFunction(One, -3, Sum)
    //val z: em.MatchResult[Expression] = p(r)
    val k: em.MatchResult[Expression] = em.Match(r.simplify)
    //val value1: em.MatchResult[Expression] = z flatMap em.simplifier
    //val value2: em.MatchResult[Option[Field]] = value1 map (_.evaluateAsIs)
    //val value3: em.MatchResult[Field] = em.unpack(value2)
    //val k: em.MatchResult[Expression] = value3 map (Expression(_))
    k shouldBe em.Match(Expression(-2))
  }
  it should "biFunctionSimplifier on (1 :+ √3)(1 - √3)" in {
    //val p = em.simplifier
    val x = Expression(3).sqrt
    //    val x = Eager.root3
    val y = -x
    val a = BiFunction(One, x, Sum)
    val b = BiFunction(One, y, Sum)
    val r = BiFunction(a, b, Product)
    //val z: em.MatchResult[Expression] = p(r.simplify)
    //val k: em.MatchResult[Expression] = z flatMap em.simplifier
    //print(s"r: ${r.simplify}")
    val k: em.MatchResult[Expression] = em.Match(r.simplify)
    k shouldBe em.Match(Expression(-2))
  }
  it should "simplify 1 :+ 2 - 2" in {
    val p = Expression.matchSimpler
    val x = One plus Two - Two
    x shouldBe One
    val r = p(x)
    r should matchPattern { case em.Miss(_, _) => }
  }
  it should "properly simplify 1 :+ 2 - 2 :+ 0" in {
    val p = Expression.matchSimpler
    val x = One plus Two - Two :+ Zero
    x shouldBe One
    val r = p(x)
    r should matchPattern { case em.Miss(_, _) => }
  }

  // (fixed) Issue #57
  // NOTE this uses deprecated code.
  it should "simplify expressions involving square root 3" in {
    val xo = Expression.parse("( 3 ∧ ( 2 ∧ (1 chs) ) )")
    val yo = Expression.parse("( ( 3 ∧ ( 2 ∧ (1 chs) ) ) * (1 chs) )")
    val zo = for (x <- xo; y <- yo)
      yield Expression.matchSimpler(x * y) // 1st round
//          .flatMap(Expression.matchSimpler) // 2nd round
    zo.map(mr => mr.map(_.simplify)) should matchPattern { case Some(_) => }
    zo.get shouldBe em.Match(Expression(-3))
  }

  behavior of "various"
  // TODO Issue #140
  it should "distributeProductSum c" in {
    val x = Eager("2.00*")
    val y = Eager("3.00*")
    val a = BiFunction(One, Literal(x), Sum)
    val b = BiFunction(Literal(half), Literal(y), Sum)
    val z = a * b
    val eo = Expression.parse("( ( 3.00* :+ 0.5 ) :+ ( 2.00* * ( 3.00* :+ 0.5 ) ) )")
    eo map (e => {
      val result = matchSimpler(e)
      result.get should ===(z)
    })
  }
  it should "properly simplify 1 :+ root3 - root3 :+ 0" in {
    val z: Expression = Expression(3).sqrt
    val x = z plus -z :+ Zero
    val r = One :+ x
    val simplified = r.simplify
    simplified shouldBe One
  }
  it should "properly simplify (1 :+ root3) :+ (zero - root3)" in {
    val root3 = Expression(3).sqrt
    val x: Expression = One :+ root3
    val z = Zero - root3
    val expression = x :+ z
    val simplified = expression.simplify
    simplified shouldBe One
  }
  it should "properly simplify (1 * root3) * (3 / root3)" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val root3 = Expression(3).sqrt
    val x: Expression = One * root3
    val z = Expression(3) * root3.reciprocal
    val r = p(Product ~ x ~ z)
    r should matchPattern { case em.Match(_) => }
    r.get shouldBe Expression(3)
  }
  // TODO Issue #140
  it should "simplify 2 root(3) all squared" in {
    val x = Expression(3).sqrt
    val a: Expression = BiFunction(Two, x, Product)
    val z: Expression = a ∧ Literal(2)
    val simplified = z.simplify
    simplified shouldBe Expression(12)
  }

  behavior of "value with logging"
  // TODO Issue #140
  it should "work with value on Literal" in {
    val em = ems
    import em.MatcherOps
    implicit val logger: MatchLogger = em.matchLogger
    val f = em.value :| "value"
    f(Literal(1)).successful shouldBe true
    sb.toString shouldBe "trying matcher value on 1...\n... value: Match: WholeNumber(1)\n"
  }
  it should "work with value on One" in {
    val em = ems
    import em.MatcherOps
    implicit val logger: MatchLogger = em.matchLogger
    val f = em.value :| "value"
    f(One).successful shouldBe true
    sb.toString shouldBe "trying matcher value on 1...\n... value: Match: WholeNumber(1)\n"
  }
  it should "work with value on Number.one" in {
    val em = ems
    import em.MatcherOps
    implicit val logger: MatchLogger = em.matchLogger
    val f = em.value :| "value"
    f(One).successful shouldBe true
    sb.toString shouldBe "trying matcher value on 1...\n... value: Match: WholeNumber(1)\n"
  }
  it should "work with value on Real" in {
    val em = ems
    import em.MatcherOps
    implicit val logger: MatchLogger = em.matchLogger
    val f = em.value :| "value"
    f(Literal(FuzzyNumber(Right(1), PureNumber, None))).successful shouldBe true
    sb.toString shouldBe "trying matcher value on 1...\n... value: Match: WholeNumber(1)\n"
  }
  it should "fail on non-value" in {
    val em = ems
    val x = Expression(1) * 2
    import em.MatcherOps
    implicit val logger: MatchLogger = em.matchLogger
    val f = em.value :| "value"
    f(x).successful shouldBe false
    sb.toString shouldBe "trying matcher value on (1 * 2)...\n... value((1 * 2)): Miss: value: (1 * 2)\n"
  }

  behavior of "biFunctionTransformer (2)"

  import BiFunction.*

  private val p = Expression.matchSimpler
  it should "simplify 1 :+ 1" in {

    val r = p(Sum ~ One ~ One)
    r.successful shouldBe true
    r.get shouldBe Two
  }
  it should "simplify pi :+ pi" in {
    val r = p(Sum ~ Pi ~ Pi)
    r.successful shouldBe true
    r.get shouldBe Pi * 2
    r.get.materialize.normalize shouldBe Angle.zero
  }
  it should "simplify 1 :+ 0" in {
    val r = p(Sum ~ One ~ Zero)
    r.successful shouldBe true
    r.get shouldBe One
  }
  it should "fail to simplify 1 :+ pi" in {
    val r = p(Sum ~ One ~ Pi)
    r.successful shouldBe false
  }
  it should "simplify 1 :+ -1" in {
    val r = p(Sum ~ One ~ MinusOne)
    r.successful shouldBe true
    r.get shouldBe Zero
  }
  it should "simplify 1 * 1" in {
    val r = p(Product ~ One ~ One)
    r.successful shouldBe true
    r.get shouldBe One
  }
  // Issue #105 (fixed)
  it should "simplify pi * pi" in {
    val r = p(Product ~ Pi ~ Pi)
    r.successful shouldBe true
    r.get shouldBe BiFunction(Pi, Two, Power)
  }
  it should "simplify 1 * 0" in {
    val r = p(Product ~ One ~ Zero)
    r.successful shouldBe true
    r.get shouldBe Zero
  }
  // TODO Issue #140
  it should "simplify 1 * -1" in {
    val r = p(Product ~ One ~ MinusOne)
    r.successful shouldBe true
    r.get shouldBe MinusOne
  }
  // TODO Issue #140
  it should "evaluateAsIs 2 ∧ -1" in {
    val r: Expression = Two ∧ MinusOne
    import Rational.RationalOps
    r.evaluateAsIs shouldBe Some(Eager(1 :/ 2))
  }
  it should "fail to simplify 2 ∧ 1/2" in {
    val x = Two
    val half = Expression(Rational.half)
    val r = p(Power ~ x ~ half)
    r.successful shouldBe true
  }

  behavior of "evaluateMonadicDuple"

  it should "simplify E" in {
    import UniFunction.*
    val p = Expression.matchSimpler
    val r = p(Exp ~ One)
    r.successful shouldBe true
    r.get shouldBe E
  }
  it should "simplify ln(E)" in {
    import UniFunction.*
    val p = Expression.matchSimpler
    val r = p(Ln ~ E)
    r.successful shouldBe true
    r.get shouldBe One
  }
  it should "simplify ln(1)" in {
    import UniFunction.*
    val p = Expression.matchSimpler
    val r = p(Ln ~ One)
    r.successful shouldBe true
    r.get shouldBe Zero
  }
  it should "simplify ln(-1)" in {
    import UniFunction.*
    val p = Expression.matchSimpler
    val r = p(Ln ~ MinusOne)
    r.successful shouldBe true
    val actual = r.get
    val expected = (I * Pi).simplify
    actual shouldBe expected
  }

  // CONSIDER move the following (#486)
  behavior of "matchSimplifyBiFunction"
  // Issue #106 (fixed)
  it should "simplify multiple similar ops" in {
    val p = Expression.matchSimpler
    p(Expression(2) * 3 * 5 * Eager.e) shouldBe em.Match(E * 30)
    // TODO we would like the following to be E * 30 (#487)
    //    em.simplifier(E * 2 * 3 * 5) shouldBe em.Match(E * 2 * 15)
    //    em.simplifier(Expression(5) * 2 * 3 * Eager.e) shouldBe em.Match(E * 30)
  }

  behavior of "two levels"
  it should "get 0 from -√3 :+ √3" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val root3 = Eager(numerical.RealField(√(3)))
    val e1: BiFunction = BiFunction(Literal(root3), MinusOne, Product)
    val e: DyadicTriple = Sum ~ Literal(root3) ~ e1
    val result = p(e)
    result.successful shouldBe true
    result.get shouldBe Zero
  }
  it should "get 0 from √3 :+ -√3" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val root3 = Expression(3).sqrt
    val e1: BiFunction = BiFunction(root3, MinusOne, Product)
    val e: DyadicTriple = Sum ~ root3 ~ e1
    val result = p(e)
    result.successful shouldBe true
    result.get shouldBe Zero
  }
  // test for Issue #126 (fixed)
  it should "get 1 from 1/√3 * √3" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val root3: Eager = Eager.root3
    val e1: BiFunction = BiFunction(Literal(root3), MinusOne, Power)
    val e: DyadicTriple = Product ~ Literal(root3) ~ e1
    val result = p(e)
    result.successful shouldBe true
    result.get shouldBe One
  }
  private lazy val root3Expression = Literal(Eager(Constants.root3))

  it should "simplify -1 * √3 as negate(√3)" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val e: DyadicTriple = Product ~ MinusOne ~ root3Expression
    val result = p(e)
    result.successful shouldBe true
    result.get shouldBe UniFunction(numerical.FuzzyNumber.root3, Negate)
  }
  it should "simplify √3 * -1 as negate(√3)" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val e: DyadicTriple = Product ~ root3Expression ~ MinusOne
    val result = p(e)
    result.successful shouldBe true
    result.get shouldBe UniFunction(numerical.FuzzyNumber.root3, Negate)
  }
  // TODO Issue #140
  it should "simplify various" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    p(Sum ~ BiFunction(Two, MinusOne, Product) ~ Two) shouldBe em.Match(Zero)
    p(Sum ~ Two ~ BiFunction(Two, MinusOne, Product)) shouldBe em.Match(Zero)
    p(Sum ~ BiFunction(MinusOne, Two, Product) ~ Two) shouldBe em.Match(Zero)
    p(Sum ~ Two ~ BiFunction(MinusOne, Two, Product)) shouldBe em.Match(Zero)
  }
  // TODO Issue #140
  it should "simplify root3 * 2 / 2" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    //    val root3: Expression = Expression(3).sqrt.simplify
    val x: Expression = root3Expression * Eager.two
    val y: Expression = Expression(Eager.two).reciprocal
    (x * y).materialize shouldBe Eager.root3  // this does all simplification
    val result = p(Product ~ x ~ y) // This just does one level of simplification.
    result shouldBe em.Match(Literal(Eager.root3))
  }

  behavior of "matchAndCollectTwoDyadicLevels"
  // TODO Issue #140
  it should "work for √3 * √3" in {
    import BiFunction.*
    val p = Expression.matchSimpler
    val e1: BiFunction = BiFunction(Expression(3), Expression(Rational.half), Power)
    val e2: BiFunction = BiFunction(Expression(3), Expression(Rational.half), Power)
    val e: DyadicTriple = Product ~ e1 ~ e2
    val triple: DyadicTriple = e
    val result = p(triple)
    result.successful shouldBe true
    val actual = result.get
    actual shouldBe Literal(3)
  }
  it should "work for √3 :+ -√3" in {
    val p = Expression.matchSimpler
    val root3: Expression = Expression(3).sqrt
    val e1 = BiFunction(root3, One, Product)
    val e2 = BiFunction(root3, MinusOne, Product)
    val result = p(Sum ~ e1 ~ e2)
    result.successful shouldBe true
    result.get shouldBe Zero
  }
  // NOTE Issue #148
  it should "work for (π :+ 1) * (π - 1)" in {
    val p = Expression.matchSimpler
    val e1 = BiFunction(Pi, One, Sum)
    val e2 = BiFunction(Literal(Eager.pi), MinusOne, Sum)
    val result = p(Product ~ e1 ~ e2)
    result shouldBe em.Match(BiFunction(-1, BiFunction(Pi, 2, Power), Sum))
    val actual = result.get
    val expected = BiFunction(MinusOne, Pi ∧ 2, Sum)
    actual shouldBe expected
  }

  behavior of "complementaryTermsEliminatorBiFunction"
  it should "match 1 and -1 in addition" in {
    val x: Expression = 1
    val y: Expression = -1
    val z: em.MatchResult[Expression] = em.complementaryTermsEliminatorBiFunction(em.isComplementary)(BiFunction(x, y, Sum))
    z.successful shouldBe true
    z.get shouldBe zero
  }

  it should "evaluate to Angle.zero" in {
    val maybeExpression: Option[Expression] = Sum.complementaryResult(Pi, -Pi)
    val someLiteral = Some(Literal(Angle.zero))
    maybeExpression shouldBe someLiteral
  }

  it should "give None where the result is not the identity (#397)" in {
    Sum.complementaryResult(Two, One) shouldBe None
    Product.complementaryResult(Two, Two) shouldBe None
  }

  behavior of "ExpressionMonoFunction.isComplementary (#397)"
  it should "pair exp with ln, and negate and reciprocal with themselves" in {
    Exp.isComplementary(Ln) shouldBe true
    Ln.isComplementary(Exp) shouldBe true
    Negate.isComplementary(Negate) shouldBe true
    Reciprocal.isComplementary(Reciprocal) shouldBe true
    Exp.isComplementary(Exp) shouldBe false
    Negate.isComplementary(Reciprocal) shouldBe false
  }

  behavior of "asAggregate with Multiple"

  it should "flatten BiFunction + BiFunction into Aggregate" in {
    val e = BiFunction(BiFunction(One, Two, Sum), BiFunction(Expression(3), Expression(4), Sum), Sum)
    BiFunction.asAggregate(e).get shouldBe Aggregate(Sum, Seq(One, Two, Expression(3), Expression(4)))
  }

  it should "flatten Aggregate + Aggregate into Aggregate" in {
    val e = BiFunction(Aggregate(Sum, Seq(One, Two)), Aggregate(Sum, Seq(Expression(3), Expression(4))), Sum)
    BiFunction.asAggregate(e).get shouldBe Aggregate(Sum, Seq(One, Two, Expression(3), Expression(4)))
  }

  it should "flatten Aggregate + BiFunction into Aggregate" in {
    val e = BiFunction(Aggregate(Sum, Seq(One, Two)), BiFunction(Expression(3), Expression(4), Sum), Sum)
    BiFunction.asAggregate(e).get shouldBe Aggregate(Sum, Seq(One, Two, Expression(3), Expression(4)))
  }

  it should "flatten BiFunction + Aggregate into Aggregate" in {
    val e = BiFunction(BiFunction(One, Two, Sum), Aggregate(Sum, Seq(Expression(3), Expression(4))), Sum)
    BiFunction.asAggregate(e).get shouldBe Aggregate(Sum, Seq(One, Two, Expression(3), Expression(4)))
  }

  it should "not flatten Power" in {
    val e = BiFunction(BiFunction(Two, Expression(3), Power), Expression(4), Power)
    BiFunction.asAggregate(e).get shouldBe Aggregate(Power, Seq(Two, Expression(3) :* Expression(4)))
  }

  it should "return None for mixed operators" in {
    val e = BiFunction(BiFunction(One, Two, Sum), Expression(3), Product)
    BiFunction.asAggregate(e) shouldBe None
  }

  it should "flatten nested Aggregate within Aggregate" in {
    val p = Expression.matchSimpler
    val inner = Aggregate(Sum, Seq(Two, 3))
    val outer = Aggregate(Sum, Seq(One, inner, 4))
    val result = p(outer)
    result.successful shouldBe true
    result.get shouldBe Literal(10)
  }

  it should "not flatten Power into Aggregate" in {
    val p = Expression.matchSimpler
    val e = BiFunction(BiFunction(Two, 3, Power), 4, Power)
    val result = p(e)
    result.successful shouldBe true
    result.get shouldBe Literal(4096) // (2^3)^4 = 2^(3*4)
  }

  it should "simplify (1 + 2) * 3" in {
    val p = Expression.matchSimpler
    val e = BiFunction(BiFunction(One, Two, Sum), Expression(3), Product)
    val result = p(e)
    result.successful shouldBe true
    result.get shouldBe ValueExpression(9)
  }

  behavior of "complementary terms in Aggregate"

  it should "cancel x and -x in Aggregate Sum" in {
    val p = Expression.matchSimpler
    val e = Aggregate(Sum, Seq(Pi, Two, -Pi))
    val result = p(e)
    result.successful shouldBe true
    result.get shouldBe Two
  }

  it should "cancel x and 1/x in Aggregate Product" in {
    val p = Expression.matchSimpler
    val e = Aggregate(Product, Seq(Pi, Two, UniFunction(Pi, Reciprocal)))
    val result = p(e)
    result.successful shouldBe true
    result.get shouldBe Two
  }
  
  it should "cancel every term of an Aggregate Product to one, not zero (#460)" in {
    val e = Aggregate(Product, Seq(Pi, E, UniFunction(Pi, Reciprocal), UniFunction(E, Reciprocal)))
    // DERIVED: pi * e * (1/pi) * (1/e) = 1
    Expression.em.complementaryTermsEliminatorAggregate(e) shouldBe em.Match(One)
  }

  it should "cancel every term of an Aggregate Sum to zero, an angle when the first term is (#460)" in {
    val e = Aggregate(Sum, Seq(Pi, E, UniFunction(Pi, Negate), UniFunction(E, Negate)))
    // DERIVED: pi + e - pi - e = 0, and pi is an Angle
    Expression.em.complementaryTermsEliminatorAggregate(e) shouldBe em.Match(Literal(Angle.zero))
  }

  behavior of "simplifyParity"

  it should "simplify sinh(x) + sinh(-x) to zero" in {
    val x = Two
    val result = Expression.simplifyParity(BiFunction(UniFunction(x, Sinh), UniFunction(-x, Sinh), Sum))
    result shouldBe em.Match(Zero)
  }

  it should "simplify sin(x) + sin(-x) to zero" in {
    val x = Two
    val result = Expression.simplifyParity(BiFunction(UniFunction(x, Sine), UniFunction(-x, Sine), Sum))
    result shouldBe em.Match(Zero)
  }

  it should "simplify cosh(x) + cosh(-x) to 2*cosh(x)" in {
    val x = Two
    val result = Expression.simplifyParity(BiFunction(UniFunction(x, Cosh), UniFunction(-x, Cosh), Sum))
    result shouldBe em.Match(Two * UniFunction(x, Cosh))
  }

  it should "not simplify exp(x) + exp(-x)" in {
    val x = Two
    val result = Expression.simplifyParity(BiFunction(UniFunction(x, Exp), UniFunction(-x, Exp), Sum))
    result should matchPattern { case em.Miss(_, _) => }
  }

  behavior of "Error match"
  it should "propagate Error through simplify" in {
    an[ExpressionException] shouldBe thrownBy(Noop(TEST_STRING).simplify)
  }

  behavior of "getApproximateDouble (#948)"
  it should "give the nominal value of an inexact approximation, not NaN" in {
    // Wolfram: N[Sqrt[2], 20] = 1.4142135623730950488
    ExpressionMatchers.getApproximateDouble(Expression(WholeNumber(2)).sqrt) shouldBe math.sqrt(2) +- 1E-15
  }
  it should "give the value of an exact one" in {
    ExpressionMatchers.getApproximateDouble(Expression(WholeNumber(7))) shouldBe 7.0
  }
}

case class SBLogger(override val logLevel: LogLevel, sb: StringBuilder) extends MatchLogger(logLevel, { w => sb.append(s"$w\n"); () })

