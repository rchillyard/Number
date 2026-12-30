/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import cats.kernel.Eq
import com.phasmidsoftware.number.algebra
import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.FuzzyEq.~=
import com.phasmidsoftware.number.algebra.eager.*
import com.phasmidsoftware.number.algebra.eager.RationalNumber.half
import com.phasmidsoftware.number.algebra.eager.Real.∞
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, ComplexPolar}
import com.phasmidsoftware.number.expression.algebraic.QuadraticEquation
import com.phasmidsoftware.number.expression.core.FuzzyEquality
import com.phasmidsoftware.number.expression.expr
import com.phasmidsoftware.number.expression.expr.Expression.{ExpressionOps, em}
import com.phasmidsoftware.number.expression.expr.Root.phi
import org.scalactic.Equality
import org.scalatest.BeforeAndAfter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should


class ExpressionSpec extends AnyFlatSpec with should.Matchers with BeforeAndAfter with FuzzyEquality with ExpressionMatcherPatterns {

  type OldExpression = com.phasmidsoftware.number.expression.expr.Expression
  type OldNumber = com.phasmidsoftware.number.core.numerical.FuzzyNumber

  implicit object ExpressionEquality extends Equality[Expression] {
    def areEqual(a: Expression, b: Any): Boolean =
      b match {
        case v: Eager =>
          a.compare(Literal(v)) == 0
        case n: numerical.FuzzyNumber =>
          new ExpressionOps(a).compare(Literal(n)) == 0
        case _ =>
          false
      }
  }

  behavior of "Eq"
  it should "equate One with Literal(Eager.one)" in {
    summon[Eq[Expression]].eqv(One, Literal(Eager.one)) shouldBe true
  }
  it should "equate Pi with Literal(Eager.pi)" in {
    summon[Eq[Expression]].eqv(Pi, Literal(Eager.pi)) shouldBe true
  }

  behavior of "evaluate"

  it should "evaluate i as an inverse power" in {
    val i: Expression = I
    i.evaluateAsIs shouldBe Some(Eager.i)
  }

  // Tests for #Issue 149 this has to do with imaginary numbers
  it should "evaluate i * 2" in {
    val x: Expression = I * 2
    val result: Eager = x.materialize
    val expected = algebra.eager.Complex(ComplexCartesian(numerical.FuzzyNumber.zero, numerical.FuzzyNumber.two))
    result.fuzzyEqv(0.5)(expected) match {
      case scala.util.Success(true) =>
      case _ => fail("evaluate i * 2")
    }
  }

  it should "evaluate 2 * i" in {
    val x: Expression = Two * I
    val result: Eager = x.materialize
    val expected = algebra.eager.Complex(ComplexCartesian(numerical.FuzzyNumber.zero, numerical.FuzzyNumber.two))
    result.fuzzyEqv(0.5)(expected) match {
      case scala.util.Success(true) =>
      case _ => fail("evaluate 2 * i")
    }
  }

  it should "evaluate ∅ * 3 * i" in {
    val x: Expression = ∅ * 3 * I
    val result: Eager = x.materialize
    val expected = algebra.eager.Complex(ComplexCartesian(numerical.FuzzyNumber.zero, numerical.FuzzyNumber.three))
    result.fuzzyEqv(0.5)(expected) match {
      case scala.util.Success(true) =>
      case _ => fail("evaluate ∅ * 3 * i")
    }
  }

  behavior of "infinity"

  def simplifiesTo(e: Expression, expected: Expression): org.scalatest.Assertion =
    e.simplify shouldBe expected

  it should "obey the Infinity rules" in {
    // NOTE (#724) this asserted `Expression(∞) shouldBe Infinity`. `∞` is `Real.infinity` and
    // `Infinity` holds `Eager(Rational.infinity)`, so the two are the same quantity in different
    // representations: `===` and not `==`, now that `==` compares the representation and `===`
    // the quantity. Both halves are asserted, since the pair is a good example of the division.
    (Expression(∞) == Infinity) shouldBe false
    Eq[Expression].eqv(Expression(∞), Infinity) shouldBe true
    // NOTE an indeterminate form says why it has no value (#1071); these were Noop("NaN").
    simplifiesTo(-Infinity + Infinity, Noop("∞ − ∞ is undefined"))
    simplifiesTo(Infinity + -Infinity, Noop("∞ − ∞ is undefined"))
    simplifiesTo(Zero * Infinity, Noop("0 × ∞ is undefined"))
    simplifiesTo(Infinity * Zero, Noop("0 × ∞ is undefined"))
  }
  it should "give ∞ times a number the product of the signs (#1071)" in {
    simplifiesTo(MinusOne * Infinity, -Infinity)
    simplifiesTo(Infinity * MinusOne, -Infinity)
    simplifiesTo(Two * Infinity, Infinity)
    simplifiesTo(MinusOne * -Infinity, Infinity)
    simplifiesTo(-Infinity * -Infinity, Infinity)
  }

  it should "obey the Noop rules" in {
    simplifiesTo(Noop.apply + Noop.apply, Noop.apply)
    simplifiesTo(-Noop.apply + Noop.apply, Noop.apply)
    simplifiesTo(Noop.apply + Noop.apply, Noop.apply)
    simplifiesTo(Noop.apply + Noop.apply, Noop.apply)
  }

  behavior of "parse"

  // NOTE a commented-out test named "parse 1" lived here. It is about `ShuntingYardParser`, not
  // about `Expression`, so in #677 it moved to `ShuntingYardParserSpec` (now in `algebra`, #768),
  // beside that parser's other tests, rather than being re-enabled here. It is split in two
  // there: the parenthesis-and-whitespace cases and the fuzzy nested sum.
  it should "parse and evaluate sqrt(3)" in {
    val eo: Option[Expression] = Expression.parse("3 ∧ ( 2 ∧ (1 chs) )")
    eo should matchPattern { case Some(_) => }
    // NOTE chs is a negation, which it was not until #768: it used to be a product with -1.
    eo.get shouldBe BiFunction(3, BiFunction(2, UniFunction(1, Negate), Power), Power)
    eo.get.materialize shouldBe Eager.root3
  }
  // NOTE what happens if you try to parse a signed integer: it fails (see test above)
  // NOTE it used to throw a MillException out of a method that returns an Option (#829).
  it should "fail to evaluate 3 ∧ ( 2 ∧ -1 )" in {
    Expression.parse("3 ∧ ( 2 ∧ -1 )") shouldBe None
  }
  it should "yield None for juxtaposed values the mill cannot combine (#829)" in {
    Expression.parse("2 𝛑") shouldBe None
  }

  // NOTE that the apply function always takes a Field and returns a Field. Not to be confused with applyExact.
  behavior of "ExpressionMonoFunction"
  it should "work for Negate" in {
    val f: ExpressionMonoFunction = Negate
    f(Eager.zero) shouldBe Eager.zero
    f(Eager.one) shouldBe Eager.minusOne
    f(Eager.minusOne) shouldBe Eager.one
    f(f(Eager.two)) shouldBe Eager.two
  }
  it should "work for Reciprocal" in {
    val f: ExpressionMonoFunction = Reciprocal
    f(Eager.zero) shouldBe Eager.infinity
    f(Eager.one) shouldBe Eager.one
    f(Eager.half) should ===(Eager.two)
    f(Eager.two) shouldBe Eager.half
    f(Eager.e) shouldBe NaturalExponential(WholeNumber.minusOne)
  }
  it should "work for Exp" in {
    val f: ExpressionMonoFunction = Exp
    f(Eager.zero) shouldBe Eager.one
    f(Eager.one) shouldBe Eager.e
  }
  it should "work for Ln" in {
    val f: ExpressionMonoFunction = Ln
    f(Eager.one) shouldBe Eager.zero
    f(Eager.e) shouldBe Eager.one
  }
  it should "work for Sine" in {
    val f: ExpressionMonoFunction = Sine
    f(Angle.piBy2) shouldBe Eager.one
    f(Angle.zero) shouldBe Eager.zero
  }
  it should "work for Cosine" in {
    val f: ExpressionMonoFunction = Cosine
    f(Angle.piBy2) shouldBe Eager.zero
    f(Angle.zero) shouldBe Eager.one
  }


  behavior of "evaluateAsIs for UniFunction"
  it should "work for Exp(1)" in {
    val x = expr.UniFunction(One, Exp)
    val result = x.evaluateAsIs
    result shouldBe Some(Eager.e)
  }
  it should "work for Reciprocal" in {
    expr.UniFunction(Two, Reciprocal).evaluateAsIs shouldBe Some(Eager.half)
  }
  it should "work for Ln(-1)" in {
    val x = expr.UniFunction(MinusOne, Ln)
    val result = x.evaluateAsIs
    result shouldBe Some(Complex(ComplexPolar(numerical.FuzzyNumber.pi, numerical.FuzzyNumber.piBy2.makeNegative, 1)))
  }

  behavior of "materialize UniFunction"
  it should "work for Exp(1)" in {
    val x = expr.UniFunction(One, Exp)
    val result = x.materialize
    result shouldBe Eager.e
  }
  it should "work for Reciprocal" in {
    expr.UniFunction(Two, Reciprocal).materialize shouldBe Eager.half
  }
  it should "work for Exp(Ln(2))" in {
    val x = expr.UniFunction(expr.UniFunction(Two, Ln), Exp)
    val result = x.materialize
    result shouldBe Eager.two
  }

  behavior of "Expression"
  it should "simplifyAndEvaluate" in {
    val x1 = Eager.one
    val x2 = Eager.pi
    val e = BiFunction(Literal(x1), Literal(x2), Sum)
    val result: Eager = e.materialize
    result.toField shouldEqual numerical.RealField(numerical.FuzzyNumber(Math.PI + 1))
  }
  it should "render" in {
    val e = BiFunction(Literal(1), Pi, Sum)
    e.toString shouldBe """(1 + 𝛑)"""
    e.render shouldBe "1 + 𝛑" // #906: a sum has no parentheses of its own; toString keeps them
    // NOTE the fuzz widened when a dyadic operation began to state its own rounding (#702).
    // It was "4.141592653589793*", i.e. a fuzz too fine to render: adding 1 to pi rounds, and
    // one unit roundoff of 4.14 is 4.6E-16.
    // NOTE it widened again at #750, from [38] to [68], and the cause is the SHAPE rather than
    // the arithmetic. Both terms here are double-precision noise -- pi's own 5.0E-16 and the
    // addition's own 4.6E-16, each about one ULP of the value it belongs to -- so Rule 1 is
    // exactly the rule they should meet, and it preserves the Box. Until #750 the gate was a
    // fixed 4.44E-16 whatever the value, so at 4.14 these missed it, went to the full
    // convolution and came back a Trapezoid; a Trapezoid states less of its half-width at one
    // sigma than a Box does, which is why the rendered figure was smaller.
    e.materialize.render shouldBe "4.141592653589793≈" // #900: noise is marked ≈; #874 had "4.14159265358979*"; the places never understate the fuzz; #591 had "4.141592653589793*", and before that "4.14159265358979300[69]"
  }
  it should "evaluate 3 5 + 7 2 – *" in {
    val expression = (Expression(3) :+ 5) * (7 - 2)
    val result = expression.simplify.materialize
    result shouldEqual WholeNumber(40)
  }

  behavior of "ExpressionOps"
  it should "evaluate +" in {
    val x: Expression = Expression(1) :+ 2
    x shouldBe BiFunction(Expression(1), Expression(2), Sum)
  }
  it should "evaluate -" in {
    val x = Expression(1) - 2
    val simplifiedExpression = x.simplify
    val result = simplifiedExpression.materialize
    result shouldBe Eager.minusOne
  }
  it should "evaluate *" in {
    val x = Expression(3) * 2
    x.materialize shouldEqual Eager(6)
  }
  // TODO Issue #140
  it should "evaluate /" in {
    // CONSIDER should this be Valuable(3)? (#488)
    val x = Expression(6) / 2
    x.materialize shouldEqual RationalNumber(3)
  }
  // TODO Issue #140
  it should "evaluate ∧ 2" in {
    val x = Expression(6) ∧ 2
    x.materialize shouldEqual Eager(36)
  }
  // CONSIDER Issue #150 (?) [This is not really a feature of "Number"]
  it should "evaluate sqrt 36" in {
    val x = Expression(36).sqrt
    x.materialize shouldEqual Eager(6)
  }
  // TODO Issue #140
  it should "evaluate sin pi/2" in {
    val x: Expression = Pi / 2
    val y: Expression = x.sin
    y.materialize shouldBe Eager.one
  }
  it should "evaluate atan" in {
    val zero: Expression = expr.Zero
    zero.atan(Eager.one).materialize shouldBe Angle.piBy2
    One.atan(0).materialize shouldBe Angle.zero
    MinusOne.atan(0).materialize shouldBe Angle.pi
    One.atan(Eager.root3).evaluateAsIs shouldBe Some(Angle.piBy3)
    One.atan(One).evaluateAsIs shouldBe Some(Eager.piBy4)
  }
  it should "evaluate log 2" in {
    val base = Two
    One.log(base).materialize shouldBe Eager.zero
    Two.log(base).materialize shouldBe Eager.one
    //    Expression(4).log(base).materialize.asCoreNumber shouldBe Some(Number.two)
  }
  it should "fail a logarithm to a base of 1, 0 or below, saying why (#443)" in {
    // NOTE each of these materialized to NaN until 1.16.0.
    simplifiesTo(Expression(8).log(One), Noop("a logarithm to base 1 is undefined"))
    simplifiesTo(Expression(8).log(Zero), Noop("a logarithm to base 0 is undefined"))
    simplifiesTo(Expression(8).log(Expression(-2)), Noop("a logarithm to base -2 is undefined"))
    scala.util.Try(Expression(8).log(One).materialize).isSuccess shouldBe false
    // DERIVED: 2³ = 8 and (½)⁻³ = 8; a base in (0, 1) is valid (#935).
    Expression(8).log(Two).materialize shouldBe WholeNumber(3)
    Expression(8).log(Expression(half)).materialize shouldBe WholeNumber(-3)
  }
  it should "evaluate log e" in {
    val base = E
    One.log(base).materialize shouldBe Eager.zero
    E.log(base).materialize shouldBe Eager.one
  }
  it should "evaluate log 10" in {
    val base = Expression(10)
    One.log(base).materialize shouldBe Eager.zero
    Expression(10).log(base).materialize shouldBe Eager.one
  }
  it should "fail log 1 x or log 0 x, where core gives NaN (#935, #443)" in {
    // NOTE this threw a CoreException until #935, which made the guard on FuzzyNumber.log
    // return NaN, as its scaladoc promises, rather than throw for any base not above one.
    // Core still does (its own #935 test); since #443 an expression fails before it gets there, saying why.
    Two.log(Expression(1)).simplify shouldBe Noop("a logarithm to base 1 is undefined")
    Two.log(Expression(0)).simplify shouldBe Noop("a logarithm to base 0 is undefined")
  }
  it should "evaluate log ½ 8 (#935)" in {
    // DERIVED: (1/2)^-3 = 8.
    // NOTE until #956 the result was exact but a Real, Real(-3), because the exact path refused any base not above one.
    Expression(8).log(Expression(Rational.half)).materialize shouldBe WholeNumber(-3)
    Expression(8).log(Expression(Rational.half)).simplify shouldBe Expression(-3)
  }
  it should "evaluate the log of 0 (#956)" in {
    // DERIVED: ln 0 = -∞, so log_2 0 = -∞ and log_½ 0 = +∞. Until #956 both were +∞.
    Expression(0).log(Two).materialize shouldBe RationalNumber(Rational.infinity.negate)
    Expression(0).log(Expression(Rational.half)).materialize shouldBe RationalNumber(Rational.infinity)
  }
  // TODO Issue #140
  it should "evaluate ln E" in {
    val x: Expression = E
    val y: Expression = x.ln
    y.materialize shouldBe Eager.one
  }
  it should "evaluate e^E" in {
    val x: Expression = E
    val y: Expression = x.exp
    val materialized: Eager = y.materialize
    materialized should ===(Real("15.154262241479259"))
  }
  it should "evaluate 1 from complex expression 1" in {
    val e = E + -(MinusOne + E)
    e.simplify shouldBe One
  }
  it should "evaluate 1 from complex expression 2" in {
    val e = ∅ -(E - 1) + E
    e.simplify shouldBe One
  }
  // TODO Issue #140
  it should "evaluate ln 2E" in {
    val x: Expression = E * 2
    val y: Expression = x.ln
    val result = y.materialize
    val expected = Real("1.693147180559945(13)")
    result === expected
  }
  // TODO Issue #140
  it should "evaluate xxx" in {
    val x: Expression = E.log(Two) // lg E with value close to √2
    val y: Expression = x.reciprocal.simplify
    val result: Eager = y.materialize
    val expected: Eager = eager.Real("0.6931471805599453(13)")
    result should ===(expected)
  }
  // (fixed) we should be able to compare y with L2 (this tests for Issue #125)
  it should "evaluate xxx 2" in {
    val x: Expression = E.log(Two) // lg E with value close to √2
    val y: Expression = x.reciprocal.simplify
    val z = L2.simplify
    y === z
  }

  behavior of "toString"
  // TODO Issue #140
  it should "work for (sqrt 7)∧2" in {
    val seven: Expression = 7
    val result: Expression = seven.sqrt ∧ 2
    result.toString shouldBe BiFunction(BiFunction(WholeNumber(7), RationalNumber(Rational.half), Power), 2, Power).toString
  }

  behavior of "various operations"
  it should "evaluate E * 2" in {
    val z: Eager = (E * 2).materialize
    val q = z.toField.normalize
    // NOTE one digit wider since #702: a product states its own rounding, and 2e is a product.
    // NOTE (#706) narrows from [14] to [12]: Rule 1 combines in quadrature rather than applying
    // sqrt(2) to the larger magnitude whatever the ratio. Same figure as ExpressionMatchersSpec's
    // "evaluate E * 2", which asserts the same quantity through the matchers.
    q.render shouldBe "5.43656365691809≈" // #900: its fuzz is noise, so the shortest decimal within it, marked ≈; #874 had the same digits marked *; the places never understate the fuzz; #591 had "5.436563656918090*", and before that "5.4365636569180900[12]"
  }

  behavior of "isExact"
  // TODO Issue #140
  // Note: Atomic constant exactness is tested in AtomicExpressionSpec
  it should "be true for any sum of exact Numbers of the same representation (not e)" in {
    (One :+ Eager.two).isExact shouldBe true
    (Pi :+ Eager.pi).isExact shouldBe true
  }
  it should "be false for any product of exact Numbers and a NaturalExponential representation (except for one)" in {
    (Expression(2) * Eager.e).materialize.isExact shouldBe false
    (Expression(1) * Eager.e).materialize.isExact shouldBe true
    (Expression(2) * Eager.one).materialize.isExact shouldBe true
  }
  it should "be true for product of one exact Numbers and a NaturalExponential representation" in {
    val expression = Expression(1) * Eager.e
    expression.isExact shouldBe true
  }
  it should "be true for product of zero exact Numbers and a NaturalExponential representation" in {
    (Expression(0) * Eager.e).isExact shouldBe true
  }

  behavior of "depth"
  // Note: Atomic expression depth is tested in AtomicExpressionSpec
  it should "be 2 for any UniFunction expression" in {
    expr.UniFunction(1, Negate).depth shouldBe 2
    expr.UniFunction(1, Cosine).depth shouldBe 2
    expr.UniFunction(1, Sine).depth shouldBe 2
  }
  it should "be more than 1 for other expression" in {
    (E * 2).depth shouldBe 2
    (E * 2 / 2).depth shouldBe 3
    (Expression(7).sqrt ∧ 2).depth shouldBe 3
  }

  behavior of "Euler"
  // NOTE formerly Issue #151
  it should "demonstrate Euler's identity 1" in {
    val iPi = Complex(ComplexCartesian(0, numerical.FuzzyNumber.pi))
    val euler: Expression = E ∧ iPi
    euler.materialize shouldBe Eager.minusOne
  }
  // NOTE formerly Issue #151
  it should "demonstrate Euler's identity 2" in {
    val iPi = numerical.Complex.convertToPolar(ComplexCartesian(0, numerical.FuzzyNumber.pi))
    val euler: Expression = Expression(Eager.e) ∧ Complex(iPi)
    euler.materialize shouldBe Eager.minusOne
  }

  behavior of "FieldExpression"
  it should "Zero be equal to zero" in {
    val target = Literal(Eager.zero)
    target shouldBe Zero
    target should matchPattern { case IsEager(Eager.zero) => }
    target should matchPattern { case ValueExpression(Eager.zero, _) => }
  }
  it should "One be equal to one" in {
    val target = Literal(Eager.one)
    target shouldBe One
    target should matchPattern { case IsEager(Eager.one) => }
    target should matchPattern { case ValueExpression(Eager.one, _) => }
  }

  behavior of "simplifyConstant"
  // TODO Issue #140
  // TODO move this into behavior of "simplifyExpand" (#489)
  it should "simplify biFunction expressions" in {
    val em: ExpressionMatchers = Expression.em
    Expression.simplifyExpand(BiFunction(Two, MinusOne, Product)) shouldBe em.Match(Expression(-2))
    BiFunction(Two, MinusOne, Product).simplify shouldBe Expression(-2)
    BiFunction(BiFunction(Two, MinusOne, Product), Two, Sum).evaluateAsIs shouldBe Some(Eager.zero)
  }

  behavior of "simplifyExpand"
  // TODO Issue #140
  it should "simplify biFunction expressions" in {
    val em: ExpressionMatchers = Expression.em
    Expression.simplifyExpand(BiFunction(Literal(Angle.twoPi)(None), RationalNumber.half, Product)) should matchPattern { case em.Match(IsEager(Angle.pi)) => }
  }

  behavior of "simplify"

  it should "simplify field expressions" in {
    import cats.syntax.eq.*

    Expression(1).simplify shouldBe Expression(1)
    Pi.simplify shouldBe Pi

    val root: Expression = phi
    val literal = Literal(QuadraticSolution.phi)

    // For eqv test (they are not the same)
    root.eqv(literal) shouldBe false

    // For fuzzy equality, you need to materialize/evaluate the expressions first
    (root.materialize ~= literal.materialize) shouldBe true

    // NOTE this simplifies to phi exactly, as a QuadraticSolution, so no fuzzy comparison is needed (#494)
    val eager = root.simplify.normalize.materialize
    (eager === Eager.phi) shouldBe true
  }
  it should "simplify constant expressions" in {
    Expression(1).simplify shouldBe Expression(1)
    Pi.simplify shouldBe Pi
  }
  it should "simplify unary expressions" in {
    expr.UniFunction(One, Negate).simplify shouldBe MinusOne
    expr.UniFunction(Two, Reciprocal).simplify shouldBe Half
  }
  it should "simplify binary expressions" in {
    BiFunction(Two, MinusOne, Product).simplify shouldBe Expression(-2)
  }
  it should "simplify function expressions" in {
    expr.UniFunction(expr.UniFunction(One, Negate), Negate).simplify shouldBe One
    expr.UniFunction(Two, Reciprocal).simplify shouldBe Expression(Eager.half)
    expr.UniFunction(Eager.pi, Sine).simplify shouldBe Expression(Eager.zero)
  }
  it should "simplify biFunction expressions" in {
    BiFunction(BiFunction(Two, MinusOne, Product), Two, Sum).simplify shouldBe Zero
    BiFunction(BiFunction(Two, MinusOne, Product), Two, Sum).evaluateAsIs shouldBe Some(Eager.zero)
  }

  // NOTE appears to have fixed infinite recursion
  it should "simplify aggregate expressions" in {
    Aggregate.total(BiFunction(Two, MinusOne, Product), Two).simplify shouldBe Zero
    Aggregate.total(Two).simplify shouldBe Two
    Aggregate.empty(Sum).simplify shouldBe Zero
  }
  // #944: until then, depth threw empty.max, and the ordering of operands uses depth.
  it should "give an empty aggregate the depth of an atom" in {
    Aggregate.empty(Sum).depth shouldBe 1
    Aggregate.empty(Product).depth shouldBe 1
    Aggregate.total(Two).depth shouldBe 2
    summon[Ordering[Expression]].compare(Aggregate.empty(Sum), Aggregate.total(Two)) should be < 0
  }
  it should "aggregate 2" in {
    val target = (One * Pi * Two * MinusOne).simplify
    // NOTE this was the product ∅ * -2 * 𝛑 until #1061, when a whole number times an angle became exact, as 𝛑 * 2 already was.
    // DERIVED: 1·𝛑·2·(−1) = −2𝛑, the angle −2.
    target.materialize match {
      case Angle(n, _) => n shouldBe WholeNumber(-2)
      case x => fail(s"expected an angle, but got $x")
    }
    target.render shouldBe "-2𝛑"
  }
  it should "evaluate e * e" in {
    val expression: Expression = E * E
    // NOTE #906: e² is exact, as core keeps it; this simplified to the function exp(2).
    expression.simplify shouldBe Literal(algebra.eager.NaturalExponential(algebra.eager.WholeNumber(2)))
  }
  // TODO Issue #140
  it should "evaluate phi * phi" in {
    val phi = expr.Root(QuadraticEquation.goldenRatioEquation, 0)
    val expression: Expression = phi * phi
    val simplified = expression.simplify
    simplified.approximation().get.value === 2.61803398875
  }
  // TODO Issue #140
  it should "evaluate 1 / phi" in {
    val phi = expr.Root(QuadraticEquation.goldenRatioEquation, 0)
    val expression: Expression = phi.reciprocal
    val simplified = expression.simplify
    simplified.approximation(true).get.value.toDouble shouldBe 0.61803398875 +- 1E-11
  }
  it should "evaluate - phi" in {
    val phi: Root = expr.Root(QuadraticEquation.goldenRatioEquation, 0)
    val expression: Expression = phi.negate
    val simplified = expression.simplify
    simplified.approximation(true).get.value.toDouble shouldBe -1.61803398875 +- 1E-11
    simplified.materialize shouldBe QuadraticEquation(1, -1).solve(1)
  }

  behavior of "Sum"
  it should "add pi to -pi" in {
    val x1 = Pi
    val x2 = Pi * MinusOne
    val e: Expression = x1 :+ x2
    val simplify = e.simplify
    simplify.materialize shouldBe Angle.zero
  }

  behavior of "structuralMatcher"
  it should "evaluate 1/2 * 2" in {
    import Expression.ExpressionOps
    val expression: Expression = Literal(half) * 2
    val x: CompositeExpression = expression.asInstanceOf[CompositeExpression]
    val y: em.MatchResult[Expression] = x.structuralMatcher(x)
    y shouldBe em.Match(One)
  }
  it should "evaluate e * e" in {
    val expression: Expression = E * E
    val x: CompositeExpression = expression.asInstanceOf[CompositeExpression]
    val y: em.MatchResult[Expression] = x.structuralMatcher(x)
    y shouldBe em.Match(BiFunction(E, ValueExpression(2), Power))
    val simplified = y.get.simplify
    simplified shouldBe Literal(algebra.eager.NaturalExponential(algebra.eager.WholeNumber(2))) // #906: was exp(2)
  }
  it should "evaluate phi * phi" in {
    val phi = expr.Root(QuadraticEquation.goldenRatioEquation, 0)
    val expression: Expression = phi * phi
    val x: CompositeExpression = expression.asInstanceOf[CompositeExpression]
    val y: em.MatchResult[Expression] = x.structuralMatcher(x)
    y shouldBe em.Match(BiFunction(phi, ValueExpression(2), Power))
  }

  behavior of "Expression.apply(String)"
  it should "" in {
    // NOTE than when you explicitly specify "math," you don't need to add a type annotation of Expression
    val expression = Expression.fromString("√(4)")
    expression shouldBe BiFunction(ValueExpression(4), RationalNumber(Rational.half), Power)
  }

  behavior of "Expression worksheet"
  it should "work" in {

    val six = ∅ + 1 + 2 + 3
    six.materialize.render shouldBe "6"

    val fortyTwo = ∅ * 6 * 7
    fortyTwo.materialize.render shouldBe "42"

    val root3 = Expression(3).sqrt

    val root3PlusOne: Expression = root3 + Expression.one
    val root3MinusOne = root3 + Expression(-1)

    // Note the use of an implicit converter from Expression to Number.
    val x: Eager = root3PlusOne.materialize
    val y: Eager = root3MinusOne.materialize

    (x ~= Real(2.732050807568877)) shouldBe true
    (y ~= Real(0.7320508075688772)) shouldBe true

    // Two should be exactly 2
    val two: Eager = (root3PlusOne * root3MinusOne).materialize
    two shouldBe WholeNumber.two

    val half: Expression = One / 2
    // This should be rendered as ½
    half.materialize shouldBe RationalNumber.half

  }

  behavior of "simplifyExpand"
  it should "simplifyExpand 1" in {
    val x1 = Eager.one
    val x2 = Eager.pi
    val e = BiFunction(Literal(x1), Literal(x2), Sum)
    e.simplifyLazy(e).successful shouldBe false
  }
  // NOTE Test case for Issue #142
  // NOTE This is actually Issue #143
  it should "simplifyExpand 2" in {
    Expression.fromString("sin(𝛑) * (1 chs)") match {
      case expression: CompositeExpression =>
        val simplified = expression.simplify
        simplified shouldBe Literal(WholeNumber(0))(Some("0")) // NOTE this should be Zero, not Literal(WholeNumber(0))
      case x =>
        fail(s"expected CompositeExpression, got $x")
    }
  }
  it should "simplifyExpand 3" in {
    val e: CompositeExpression = ((Expression(3) :+ 5) * (7 - 2)).asInstanceOf[CompositeExpression]
    val m = e.simplifyLazy(e)
    m.successful shouldBe true
    val expected = Expression(40)
    m.get should matchPattern { case `expected` => }
  }
}