/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import cats.implicits.catsSyntaxEq
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager.CanPower
import com.phasmidsoftware.number.algebra.eager
import com.phasmidsoftware.number.algebra.eager.{Angle, Complex, Eager, InversePower, IsInfinite, IsInteger, QuadraticSolution, RationalNumber, WholeNumber}
import com.phasmidsoftware.number.core.inner.{PureNumber, Radian, Rational, Representation}
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.expression.algebraic
import com.phasmidsoftware.number.expression.algebraic.QuadraticEquation
import com.phasmidsoftware.number.expression.expr.Expression.em.DyadicTriple
import com.phasmidsoftware.number.expression.expr.Expression.{ExpressionOps, em, given_LatexRenderer_Expression, matchSimpler}
import com.phasmidsoftware.number.expression.expr.ExpressionMatchers.componentsSimplifier
import com.phasmidsoftware.number.{algebra, core, expression}

import scala.language.implicitConversions

/**
  * This class represents a dyadic function of the two given expressions.
  *
  * @param a the first expression being operated on.
  * @param b the second expression being operated on.
  * @param f the function to be applied to a and b.
  */
case class BiFunction(a: Expression, b: Expression, f: ExpressionBiFunction) extends BinaryFunction(a, b, f) {

  /**
    * Renders the `CompositeExpression` as a string representation of the expression itself,
    * typically in a structured or human-readable mathematical format.
    *
    * NOTE a product renders through `ProductRendering`: number, `i` and `𝛑` juxtaposed, then the
    * other factors joined by `·`, with no parentheses of its own. A power is the one operator that
    * needs parentheses around a product operand (#825).
    *
    * @return a string representation of the `CompositeExpression` as an expression.
    */
  lazy val renderAsExpression: String = f match {
    case Product =>
      ProductRendering.render(Seq(a, b))
    case Power =>
      def operand(x: Expression): String = if ProductRendering.isProduct(x) then s"(${x.render})" else ProductRendering.grouped(x)
      s"(${operand(a)} $f ${operand(b)})"
    // NOTE a sum has no parentheses of its own (#906): 1 + π rendered as "(1 + 𝛑)" at the top level, which no
    // other form did. Whatever takes a sum as an operand and binds tighter groups it: see `ProductRendering.grouped`.
    case Sum =>
      CompositeExpression.renderSum(Seq(a, b))
    case _ =>
      s"(${ProductRendering.grouped(a)} $f ${ProductRendering.grouped(b)})"
  }

  /**
    * Simplifies the components of a `BiFunction` expression by applying a matcher that reduces its
    * constituent expressions (`x` and `y`), individually, to their simpler forms.
    *
    * @return An `AutoMatcher` for the `Expression` type that matches and simplifies `BiFunction` expressions.
    */
  lazy val operandsMatcher: em.AutoMatcher[Expression] =
    em.Matcher("BiFunction:operandsMatcher") {
      case x@HasEuler() =>
        em.Miss(s"BiFunction:operandsMatcher: Euler should not be simplified here: $x", this)
      case b: BiFunction =>
        b.simplifyComponents
    }

  /**
    * Simplifies a given `BiFunction` expression where trivial simplifications can be applied.
    * This method identifies patterns in the expression that represent mathematical identities
    * or redundancies and replaces them with their simplified form. Examples of such patterns
    * include removing identities, handling zero and one in products or powers, and other basic
    * algebraic simplifications.
    *
    * The simplifications include:
    * - Removing or simplifying identity elements (e.g., `x * 1 = x`, `x + 0 = x`).
    * - Handling special cases like zeroes in products or powers.
    * - Applying reductions for specific constants or algebraic terms.
    *
    * If no simplification can be applied, the method encapsulates this as a "miss" result.
    * Implementations of this method aim to provide lightweight simplification logic,
    * with more complex cases deferred to other parts of the system.
    *
    * @return an `em.AutoMatcher[Expression]` instance encapsulating the simplified `Expression`
    *         if simplification was possible, or a "miss" if no trivial simplification could be applied.
    */
  lazy val identitiesMatcher: em.AutoMatcher[Expression] =
    em.Matcher[Expression, Expression]("BiFunction:identitiesMatcher") {
      // TODO these identity checks should use the isComplementary method for consistency (#411)
      case BiFunction(a, b, f) if matchingIdentity(a, f, left = true).contains(true) =>
        em.Match(b)
      case BiFunction(a, b, f) if matchingIdentity(b, f, left = false).contains(true) =>
        em.Match(a)
      case BiFunction(a, b, Sum) =>
        matchBiFunctionIdentitiesSum(a, b)
      case BiFunction(a, b, Product) =>
        matchBiFunctionIdentitiesProduct(a, b)
      case BiFunction(a, b, Power) =>
        matchBiFunctionIdentitiesPower(a, b)
      case BiFunction(a, b, Log) =>
        matchBiFunctionIdentitiesLog(a, b)
      case BiFunction(a, b, Atan) =>
        matchBiFunctionIdentitiesAtan(a, b)
      case _ =>
        em.Miss[Expression, Expression]("BiFunction: identitiesMatcher: no trivial simplifications", this)
    }

  /**
    * Simplifies a `CompositeExpression` represented as a `BiFunction` by applying various matchers
    * to identify opportunities for simplification. Specifically:
    * - Converts the `BiFunction` into an `Aggregate` for consistent simplification processing.
    * - Attempts to simplify complementary terms within the `BiFunction`.
    * - Applies additional simplification logic as defined by `Expression.structuralMatcher` and `matchSimpler`.
    *
    * TODO try to shorten this method. (#412)
    *
    * If the expression cannot be simplified, the result will indicate the failure.
    *
    * @return an `em.AutoMatcher[Expression]` that encapsulates the logic for simplifying the `BiFunction`.
    *         It provides either the simplified `Expression` or indicates that no simplification was possible.
    */
  lazy val structuralMatcher: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("BiFunction:structuralMatcher") {
    // NOTE: Canonical ordering — swap commutative operands if out of order.
    // NOTE a Noop keeps its own message, so that "∞ − ∞ is undefined" reaches the caller (#1071).
    case BiFunction(n@Noop(_), _, _) =>
      em.Match(n)
    case BiFunction(_, n@Noop(_), _) =>
      em.Match(n)
    case BiFunction(Infinity, UniFunction(Infinity, Negate), Sum) | BiFunction(UniFunction(Infinity, Negate), Infinity, Sum) =>
      em.Match(Noop(BiFunction.infinityMinusInfinity))
    // NOTE ∞ times a number of known sign is ∞ with the product of the signs: -1/0 is -∞ (#1071).
    // A factor whose sign is unknown, whose signum is 0 though it is not zero, is left alone.
    case BiFunction(x, y, Product) if BiFunction.signedInfinity(x, y).orElse(BiFunction.signedInfinity(y, x)).nonEmpty =>
      em.Match(BiFunction.signedInfinity(x, y).orElse(BiFunction.signedInfinity(y, x)).get)
    // NOTE a fuzzy factor that appears more than once is one quantity, raised to a power (#971).
    // Collecting it here, before its neighbours are combined with it, keeps its uses correlated: g·t·t
    // is g·t², whose fuzz is 2 × t's, not g·t combined with t as if they were independent.
    // leaveOperandsAsIs keeps the operands from being combined first.
    case RepeatedFactors(factors) =>
      em.Match(factors.reduceLeft((x, y) => BiFunction(x, y, Product)))
    // NOTE an angle divided by an angle is a pure number: 𝛑 / 2𝛑 is ½ (#1064).
    case BiFunction(x, y, Product) if ExpressionMatchers.angleQuotient(x, y).orElse(ExpressionMatchers.angleQuotient(y, x)).nonEmpty =>
      em.Match(ExpressionMatchers.angleQuotient(x, y).orElse(ExpressionMatchers.angleQuotient(y, x)).get)
    case IsCommutative(x, y, f) if summon[Ordering[Expression]].gt(x, y) =>
      em.Match(BiFunction(y, x, f)).flatMap(structuralMatcher)
    case BiFunction(Zero, Infinity, Product) | BiFunction(Infinity, Zero, Product) =>
      em.Match(Noop(BiFunction.zeroTimesInfinity))
    // NOTE a logarithm to a base of 1, 0 or below is undefined, and fails as ∞ − ∞ does; it materialized to NaN (#443).
    case BiFunction(_, base, Log) if BiFunction.isInvalidLogBase(base) =>
      em.Match(Noop(BiFunction.logarithmToBase(base)))
    // NOTE: any other BiFunction involving Infinity results in Infinity
    case BiFunction(Infinity, _, _) | BiFunction(_, Infinity, _) =>
      em.Match(Infinity)
    case BiFunction(a, b, Sum) if a == b =>
      em.Match(a * Two)
    case BiFunction(BiFunction(w, x, Power), BiFunction(y, z, Power), Product) if w == y =>
      em.Match(w ∧ (x + z))
    case BiFunction(a, IsEager(b), Sum) if a.references.isEmpty && a.materialize.add(b).toOption.exists(_.isZero) && a.maybeRep(AnyContext).contains(Radian) =>
      em.Match(Literal(Angle.zero))
    case BiFunction(BiFunction(x, k1, Product), BiFunction(y, k2, Product), Sum) if k1 == k2 =>
      em.Match(BiFunction(k1, BiFunction(x, y, Sum), Product))
    // cos(θ) + i·sin(θ)  →  Euler(1, θ)  (either operand order via EulerSumCommutative)
    case SumExpression(EulerSumCommutative(θ1, θ2)) if θ1 == θ2 =>
      em.Match(Euler(One, θ1))
    // cos(θ) - i·sin(θ)  →  Euler(1, -θ)  (conjugate)
    case BiFunction(Cos(θ1), UniFunction(BiFunction(I, Sin(θ2), Product), Negate), Sum) if θ1 == θ2 =>
      em.Match(Euler(One, -θ1))
    // NOTE: EulerProductCommutative was attempted here but never matched because
    // exp(i*θ) is always simplified to Euler(1, θ) before structuralMatcher runs.
    // The r * Euler(1, θ) cases below handle both orderings instead.
    case BiFunction(a, b, Product) if a == b =>
      em.Match(a ∧ Two)
    case BiFunction(BiFunction(w, x, Sum), BiFunction(y, UniFunction(z, Negate), Sum), Product) if w == y && x == z =>
      em.Match((w ∧ Two) - (x ∧ Two))
    // NOTE a power is not distributed over a product with a cell reference (#1040). (a·b)^p is a^p·b^p
    // only where a and b are not both negative, and a reference's sign is not known until it is
    // evaluated: sqrt(A1·-4) with A1 = -1 is 2, but √-4·√A1 is -2. Kept whole, the product is
    // evaluated first, which also keeps sqrt(A1·2) exact (√3 for A1 = 3/2).
    case x@BiFunction(BiFunction(a, b, Product), p, Power) if x.references.isEmpty =>
      em.Match((a ∧ p) * (b ∧ p))
    // NOTE nor is a power of a power with a cell reference collapsed (#1041). (a^b)^p is a^(b·p) only
    // where a is not negative or b·p keeps the sign: (A1^2)^(1/2) is |A1|, not A1.
    case x@BiFunction(BiFunction(a, b, Power), p, Power) if x.references.isEmpty =>
      em.Match(a ∧ (b * p))
    case BiFunction(NthRoot(radicand, n, _), IsIntegral(exp), Power) if n == exp =>
      em.Match(Literal(radicand)(None))
    case BiFunction(a, UniFunction(b, Negate), Product) if a == b =>
      minusXSquared(a)
    case BiFunction(UniFunction(b, Negate), a, Product) if b == a =>
      minusXSquared(a)
    case b@BiFunction(r1: Root, r2: Root, Sum) =>
      em.matchIfDefined(r1 add r2)(b)

    // de Moivre rules — must come before HasEuler guard
    case BiFunction(Euler(r1, t1), Euler(r2, t2), Product) =>
      em.Match(Euler(r1 * r2, t1 + t2).simplify)
    case BiFunction(Euler(r1, t1), UniFunction(Euler(r2, t2), Reciprocal), Product) =>
      em.Match(Euler(r1 * UniFunction(r2, Reciprocal), t1 - t2).simplify)
    case BiFunction(Euler(r, t), n, Power) =>
      val result = Euler(r ∧ n, t * n)
      val simplified = result.simplify
      em.Match(simplified)
    case BiFunction(Euler(r1, t), Euler(r2, UniFunction(t2, Negate)), Sum) if r1 == r2 && t == t2 =>
      em.Match(Two * r1 * UniFunction(t, Cosine))
    case BiFunction(Euler(r1, t), UniFunction(Euler(r2, UniFunction(t2, Negate)), Negate), Sum) if r1 == r2 && t == t2 =>
      em.Match(Two * I * r1 * UniFunction(t, Sine))

    // r * Euler(1, θ)  →  Euler(r, θ)
    case BiFunction(r, Euler(One, θ), Product) =>
      em.Match(Euler(r, θ))
    case BiFunction(Euler(One, θ), r, Product) =>
      em.Match(Euler(r, θ))

    // NOTE these cases fire only while exp(i*θ) is still unsimplified: once it has become a special
    // value (Euler(1,π/2) → I, for example) the outer Power is no longer of this shape. EulerSpec's
    // "simplify exp(i*π/2)^2 to -1 via de Moivre" covers them (#191).
    case BiFunction(UniFunction(BiFunction(I, θ, Product), Exp), n, Power) =>
      em.Match(Euler(One, θ * n).simplify)
    case BiFunction(UniFunction(BiFunction(θ, I, Product), Exp), n, Power) =>
      em.Match(Euler(One, θ * n).simplify)

    // I^n cycles with period 4
    case BiFunction(I, IsIntegral(n), Power) => n % 4 match {
      case 0 => em.Match(One)
      case 1 => em.Match(I)
      case 2 => em.Match(MinusOne)
      case 3 => em.Match(UniFunction(I, Negate))
    }

    case x@HasEuler() =>
      em.Miss("structuralMatcher: deferred — has Euler operand", x)
    case x@BiFunction(_, _, _) =>
      x.genericStructuralSimplification
    case x =>
      em.Miss("structuralMatcher", x)
  }

  /**
    * Determines whether to leave operands unchanged based on specific conditions.
    *
    * @return true if this is a product with a repeated fuzzy factor (#971), or if it is to stay as it
    *         is (see `CompositeExpression.staysIntact`), false otherwise.
    */
  override def leaveOperandsAsIs: Boolean = this match {
    case RepeatedFactors(_) =>
      true
    case _ =>
      super.leaveOperandsAsIs
  }

  /**
    * Render this BiFunction for debugging purposes.
    *
    * @return a String showing a, f, and b in parentheses (or in braces if not exact).
    */
  override lazy val toString: String = this match {
    case x@HasEuler() =>
      s"BiFunction(${x.a}, ${x.b}, ${x.f})"
    case BiFunction(a, b, f) =>
      f match {
        case Log => s"log_${b.show}(${a.show})"
        // NOTE show is render, which writes a product without parentheses (#825), and a sum without them
        // too (#906), so an operand that is a sum is grouped here: (1 + √3) * (√3 + -1) printed as
        // (1 + √3 * √3 + -1) until it was.
        case Power =>
          def operand(x: Expression): String = if ProductRendering.isProduct(x) then s"(${x.show})" else ProductRendering.grouped(x)
          s"(${operand(a)} ^ ${operand(b)})"
        case Sum => s"(${a.show} + ${b.show})"
        case Product => s"(${ProductRendering.grouped(a)} * ${ProductRendering.grouped(b)})"
        case Atan => s"atan(${a.show},${b.show})"
      }
  }

  /**
    * Regular hashCode method.
    *
    * NOTE this must agree with `equals` below, which treats a commutative `f` as symmetric in its
    * operands. Hashing `(f, a, b)` in order would give `a + b` and `b + a` different hash codes
    * while `equals` calls them equal, so for a commutative `f` the operand hashes are combined
    * with addition, which is itself commutative (#612).
    *
    * @return an Int depending on f and, for a commutative f, on a and b without regard to order.
    */
  override lazy val hashCode: Int =
    if (f.commutes)
      java.util.Objects.hash(f, Integer.valueOf(a.hashCode + b.hashCode))
    else
      java.util.Objects.hash(f, a, b)

  /**
    * An equals method which considers two BiFunctions, which are non-identical but symmetric, to be equal.
    *
    * @param obj the other object.
    * @return true if the values of these two expressions would be the same (without any evaluation).
    */
  override def equals(obj: Any): Boolean = obj match {
    case BiFunction(c, d, g) =>
      f == g && (operandsMatch(c, d) || f.commutes && operandsMatch(d, c))
    case _ =>
      false
  }

  private def minusXSquared(x: Expression) = {
    val xSq = Expression.simplifyExpand(BiFunction(x, Two, Power)).getOrElse(BiFunction(x, Two, Power)) // x²
    em.Match(-xSq)
  }

  /**
    * Lazily initializes the `simplifyComponents` value which represents a simplified combination
    * of components based on provided terms and a lambda function.
    *
    * The lambda function takes a sequence of components, extracts two elements (newX, newY)
    * from the sequence, and combines them with a binary function `f` to produce the result.
    *
    * The initialization relies on `componentsSimplifier`, which processes the given terms
    * and applies the provided lambda function for simplification.
    */
  private lazy val simplifyComponents =
    componentsSimplifier(terms, { xs => val Seq(newX, newY) = xs; BiFunction(newX, newY, f) })

  /**
    * A private lazy evaluation that represents a generic structural simplification process.
    * Combines various functions and matchers using logical operators to streamline and simplify
    * structural components within the specified context.
    *
    * The simplification process includes:
    * - Eliminating complementary terms using a bi-function.
    * - Matching bi-functions as aggregates and combining literals.
    * - Applying alternative match simplification through `alt(matchSimpler)`.
    *
    * Operates within the scope of the current object (`this`) to apply context-specific simplifications.
    */
  private lazy val genericStructuralSimplification =
    ((em.complementaryTermsEliminatorBiFunction(em.isComplementary) |
      em.matchBiFunctionAsAggregate & em.literalsCombiner) &
      em.alt(matchSimpler))(this)

  /**
    * Determines if the two given operands match `a` and `b`.
    *
    * @param op1 the first operand
    * @param op2 the second operand
    * @return true if the operands match the criteria, false otherwise
    */
  /**
    * NOTE this read `a === op1 && b === op2`, comparing the operands' QUANTITIES while `hashCode`
    * above hashes them, so every `BiFunction` inherited whatever inconsistency its operands had
    * (#724). `BiFunction(Literal(Real(Rational(2))), x, Sum) == BiFunction(Two, x, Sum)` was true
    * with hash codes 1216194252 and -918340012. #612 fixed the commutative axis of that hash and
    * this is the other one, which lives in the leaves. `==` is now the representation comparison
    * and is what a hash can follow; `===` remains the quantity comparison and is deliberately not
    * used here.
    */
  private def operandsMatch(op1: Expression, op2: Expression): Boolean =
    a == op1 && b == op2

  /**
    * Matches two expressions and simplifies them into a BiFunction if they are equal.
    * If the expressions do not satisfy the conditions for simplification, a Miss is returned.
    *
    * @param a the first expression to be matched
    * @param b the second expression to be matched
    * @return a MatchResult containing the simplified BiFunction if the expressions are equal,
    *         or a Miss if the conditions for simplification are not met
    */
  private def matchBiFunctionIdentitiesSum(a: Expression, b: Expression): em.MatchResult[Expression] =
    (a, b) match {
      case AdditiveIdentityCommutative(a, _) =>
        em.Match(a)
      case (QuadraticRoot(quadratic: QuadraticEquation, b1, _), QuadraticRoot(e2, b2, _)) if quadratic == e2 && b1 != b2 =>
        em.Match(quadratic.conjugateSum)
      case SumSymmetricCommutative(x, y) => (x, y) match {
        case (IsSinSquared(z1), IsCosSquared(z2)) if z1 === z2 =>
          em.Match(One)
        case (IsCoshSquared(z1), UniFunction(IsSinhSquared(z2), Negate)) if z1 === z2 =>
          em.Match(One)
        case (IsCosSquared(z1), UniFunction(IsSinSquared(z2), Negate)) if z1 === z2 =>
          em.Match(UniFunction(BiFunction(Two, z1, Product), Cosine))
        case _ =>
          em.Miss[Expression, Expression]("BiFunction: matchBiFunctionSum: no Pythagorean simplification for Sum", this)
      }
      case _ =>
        em.Miss[Expression, Expression]("BiFunction: matchBiFunctionSum: no trivial simplification for Sum", this)
    }

  /**
    * Attempts to simplify two given expressions through pattern matching for special cases
    * of product operations that can be reduced to simpler forms.
    *
    * @param a the first expression to match and simplify
    * @param b the second expression to match and simplify
    * @return a match result containing the simplified expression if a trivial simplification pattern is found,
    *         otherwise a miss result with an explanation
    */
  private def matchBiFunctionIdentitiesProduct(a: Expression, b: Expression): em.MatchResult[Expression] =
    (a, b) match {
      case (Zero, _) | (_, Zero) =>
        em.Match(Zero)
      case MultiplicativeIdentityCommutative(a, _) =>
        em.Match(a)
      case ExpressionNegationCommutative(a, _) =>
        em.Match(-a)
      // TODO determine whether we really need this case--and where does it belong? (#400)
      // CONSIDER move it to simplifyByEvaluation? (#400)
      // CONSIDER what's an appropriate guard? both variables exact? (#400)
      //      case IsImaginaryExpressionCommutative(m, x) =>
      //        simplifyComplexProduct(m, x)
      case InversePowerTimesNumberCommutative(ip, b) if foldsIntoRoot(ip.n, b) =>
        em.matchIfDefined(simplifyInversePowerTimesNumber(ip, b))(this)
      // NOTE two roots of the same degree, either of which may be the QuadraticRoot that sqrt(c) simplifies to,
      // combine into one: √2·√3 is √6 and √2·√8 is 4 (#1068). The case above sees only literal roots.
      case (PrincipalRoot(p1), PrincipalRoot(p2)) if p1.n == p2.n =>
        em.Match(Literal(InversePower(p1.n, p1.number * p2.number).normalize))
      // NOTE likewise a root over a root of the same degree, which (𝛗 - 𝛙)/√5 needs to be 1 (#1068, #1069).
      case (PrincipalRoot(p1), UniFunction(PrincipalRoot(p2), Reciprocal)) if p1.n == p2.n && !p2.number.isZero =>
        em.matchIfSuccess(p1.number.divide(p2.number).map(q => Literal(InversePower(p1.n, q).normalize)))((a, b))
      case (UniFunction(PrincipalRoot(p2), Reciprocal), PrincipalRoot(p1)) if p1.n == p2.n && !p2.number.isZero =>
        em.matchIfSuccess(p1.number.divide(p2.number).map(q => Literal(InversePower(p1.n, q).normalize)))((a, b))
      case (QuadraticRoot(quadratic: QuadraticEquation, b1, _), QuadraticRoot(e2, b2, _)) if quadratic == e2 && b1 != b2 =>
        em.Match(quadratic.conjugateProduct)
      // CONSIDER the following case should be copied for Sum (not just Product) (#400)
      // NOTE a cell reference is not exact, but its value is not combined here: it is used only when
      // the formula is evaluated (#1042).
      case (a, b) if !a.isExact && !b.isExact && a.references.isEmpty && b.references.isEmpty =>
        // NOTE if both a and b are inexact, we might as well combine them here
        // CONSIDER is this really such a good idea? We have simplifyByEvaluation to fall back on later. (#400)
        em.matchIfSuccess(a.materialize.multiply(b.materialize).map(Literal(_)))((a, b))
      case _ =>
        em.Miss[Expression, Expression]("BiFunction: matchBiFunctionProduct: no trivial simplification for Product", this)
    }

  /**
    * Simplifies the multiplication of an `InversePower` instance with a number that supports exponentiation.
    *
    * @param ip The `InversePower` instance representing an inverse power.
    * @param b  A numeric type instance capable of being raised to a power.
    */
  private def simplifyInversePowerTimesNumber(ip: InversePower, b: CanPower[eager.Number]) =
    b.pow(WholeNumber(ip.n)) map (e => Literal(InversePower(ip.n, ip.number * e)))

  /**
    * Determines whether a factor `b` may be folded into an `n`th root, as in `√x · b = √(x·b²)`.
    *
    * Only another `n`th root is folded, so that `√2 · √3` becomes `√6`. A coefficient stays outside:
    * `2 · √3` is the conventional `2√3`, not `√12` (#828).
    * For an even root, `b` must also be non-negative, since `b²` discards the sign (#834), and an
    * imaginary `b` is never folded: `√3 · i` would become `√−3`, which renders and evaluates
    * differently from `i · √3` (#830).
    *
    * @param n the degree of the root.
    * @param b the factor.
    * @return true if `b` may be folded into the root.
    */
  private def foldsIntoRoot(n: Int, b: CanPower[eager.Number]): Boolean = b match {
    case e: Eager if eager.IsImaginary.unapply(e).isDefined => false
    case InversePower(m, x) => m == n && (n % 2 == 1 || x.signum >= 0)
    case _ => false
  }

  /**
    * Attempts to match and simplify a bi-function of type "Power" based on specific rules.
    *
    * @param a The base expression of the power.
    * @param b The exponent expression of the power.
    * @return A MatchResult containing the simplified expression if a matching rule is found,
    *         or a Miss result if no rules apply.
    */
  private def matchBiFunctionIdentitiesPower(a: Expression, b: Expression): em.MatchResult[Expression] =
    (a, b) match {
      case (_, IsZero(_)) | (IsUnity(_), _) =>
        em.Match(One)
      case (x, IsUnity(_)) =>
        em.Match(x)
      case (_, IsMinusOne(_)) =>
        em.Match(a.reciprocal)
      case (_, Infinity) | (_, ValueExpression(IsInfinite(_), _)) =>
        em.Match(Infinity)
      case (E, ValueExpression(Complex(c), _)) if c.isImaginary && c.modulus == numerical.FuzzyNumber.pi =>
        em.Match(MinusOne)
      case (E, ValueExpression(v: eager.Number, _)) =>
        em.Match(UniFunction(v, Exp))
      case (E, UniFunction(x, Ln)) =>
        em.Match(x)
      // NOTE in practice the operands are simplified first, so log_e(x) has already become ln(x) and
      // the case above catches it: CompositeExpressionSpec's "simplify x^(log_x(y)) to y" passes with
      // this case deleted. It stays as the fallback for an unsimplified operand (#415).
      case (E, BiFunction(x, E, Log)) =>
        em.Match(x)
      case (E, BiFunction(I, Pi, Product)) | (E, BiFunction(Pi, I, Product)) =>
        em.Match(MinusOne)
      // NOTE a case for e to the power ComplexPolar(π, π/2) was here, marked TESTME. It could not be
      // reached: that value is imaginary with modulus π, so the first Complex case above matches it
      // (#416). ExpressionEdgeCasesSpec's "Euler's identity with complex polar" covers the input.
      case (E, x) =>
        em.Match(UniFunction(x, Exp))
      case (r@IsEager(QuadraticSolution.phi), IsIntegral(w)) if w >= 1 =>
        em.Match((r + One) ∧ (w - 1))
      case (r@QuadraticRoot(algebraic.QuadraticEquation(p, q), branch, _), exp) if p.negate.isUnity =>
        exp.evaluate(RestrictedContext(PureNumber)) match {
          case Some(rn: Q) =>
            rn.toRational match {
              case rat if rat != Rational.one =>
                // NOTE since #943 power gives the unsimplified power when it has nothing better, which must not match.
                r.power(rat) match {
                  case BiFunction(`r`, _, Power) =>
                    em.Miss("phi identity: no simpler form of the power", this)
                  case x =>
                    em.Match(x)
                }
              case _ =>
                em.Miss("phi identity: exponent is unity or not rational", this)
            }
          case _ =>
            em.Miss("phi identity: exponent not suitable", this)
        }
      case (r@QuadraticRoot(algebraic.QuadraticEquation(p, q), branch, _), IsInteger(w)) =>
        val expression = (r + q) ∧ (w - 1)
        em.Match(expression)
      // CONSIDER generalizing this later but beware the general case breaks a lot of tests. (#417)
      case (Two, IsEager(RationalNumber(r, _))) if r == Rational.half =>
        em.Match(Root.squareRoot(Rational(2), 0))
      case (x, BiFunction(y, z, Log)) if x == z =>
        em.Match(y)
      case _ =>
        em.Miss[Expression, Expression]("BiFunction: matchBiFunctionPower: no trivial simplifications for Power", this)
    }

  /**
    * Matches two expressions and attempts to simplify them based on a set of predefined rules
    * for handling specific cases. If matching succeeds, a simplified `Expression` is returned.
    * Otherwise, it returns a failed match result with an appropriate message.
    *
    * @param a the first `Expression` to be matched
    * @param b the second `Expression` to be matched
    * @return an `em.MatchResult[Expression]`, representing either a successfully matched and
    *         simplified expression or a failure with a descriptive message
    */
  private def matchBiFunctionIdentitiesLog(a: Expression, b: Expression): em.MatchResult[Expression] =
    (a, b) match {
      case (One, _) =>
        em.Match(Zero)
      case (a, b) if a == b =>
        em.Match(One)
      case (a, E) =>
        em.Match(UniFunction(a, Ln))
      case _ =>
        em.Miss[Expression, Expression]("BiFunction: matchBiFunctionLog: no trivial simplifications for Log", this)
    }

  /**
    * Matches two expressions and attempts to simplify arctangent operations.
    *
    * The Atan function computes angles based on the relationship between two parameters.
    * This method handles common special cases where the angle can be determined exactly.
    *
    * Special cases:
    * - atan(x>0, 0) = 0 (positive x-axis)
    * - atan(x<0, 0) = π (negative x-axis)
    * - atan(1, 1) = π/4 (45 degrees)
    * - atan(0, 1) = π/2 (90 degrees, positive y-axis)
    *
    * @param a the first parameter of the arctangent function
    * @param b the second parameter of the arctangent function
    * @return a MatchResult containing the simplified angle expression if a pattern matches,
    *         otherwise a Miss indicating no simplification was found
    */
  private def matchBiFunctionIdentitiesAtan(a: Expression, b: Expression): em.MatchResult[Expression] =
    (a, b) match {
      case (x, Zero) if x.signum > 0 =>
        em.Match(Literal(Angle.zero)) // atan(x>0, 0) = 0
      case (x, Zero) if x.signum < 0 =>
        em.Match(Literal(Angle.pi)) // atan(x<0, 0) = π
      case (One, One) =>
        em.Match(Literal(Angle.piBy4)) // atan(1, 1) = π/4
      case (Zero, One) =>
        em.Match(Literal(Angle.piBy2)) // atan(0, 1) = π/2
      case _ =>
        em.Miss[Expression, Expression]("BiFunction: matchBiFunctionIdentitiesAtan: no trivial simplifications for Atan", this)
    }

  /**
    * Checks if a given `Expression` matches the identity element of a specific `ExpressionBiFunction`.
    * This method identifies if the evaluated value of the given `Expression` is equal to the identity
    * element provided by the `ExpressionBiFunction`. The search for the identity depends on whether
    * the function operates on the left or right operand.
    *
    * @param exp  the `Expression` to be evaluated and checked against the identity element.
    * @param f    the `ExpressionBiFunction` containing the potential identity elements.
    * @param left a boolean determining whether to check the left operand's identity (`true`) or
    *             the right operand's identity (`false`). If the right identity is not present,
    *             the method will fall back to the left identity.
    * @return an `Option[Boolean]` indicating whether the `Expression` matches the identity:
    *         - `Some(true)` if the match is successful.
    *         - `Some(false)` if the match fails or if the `Expression` is not atomic.
    *         - `None` if no identity element exists in the provided `ExpressionBiFunction`.
    */
  private def matchingIdentity(exp: Expression, f: ExpressionBiFunction, left: Boolean): Option[Boolean] =
    exp match {
      // NOTE a cell reference is not an identity, whatever its value now: A1 + B2 is not B2 because
      // A1 is 0, since B2 may have no value (#1051, as #1042). This leaked even while External.isZero was false.
      case expression: AtomicExpression if expression.references.isEmpty =>
        for
          identity <- if left then f.maybeIdentityL else f.maybeIdentityR orElse f.maybeIdentityL
          field <- expression.evaluateAsIs
        yield field == identity
      case _ =>
        Some(false)
    }
}

/**
  * This class represents a dyadic function of the two given expressions.
  *
  * @param a the first expression being operated on.
  * @param b the second expression being operated on.
  * @param f the function to be applied to a and b.
  */
abstract class BinaryFunction(a: Expression, b: Expression, f: ExpressionBiFunction) extends Multiple {
  /**
    * Attempts to retrieve a representation based on the provided context.
    * This method evaluates whether there is an applicable representation within the given context.
    *
    * @param context the context in which the representation is evaluated.
    * @return an optional `Representation` if one qualifies under the provided context; otherwise, `None`.
    */
  def maybeRep(context: Context): Option[Representation] =
    evaluate(context) flatMap (v => v.maybeRep(context))

  /**
    * Determines whether this `Valuable` is exact, i.e., has no approximation.
    *
    * CONSIDER it may be possible that there are non-approximatable entities that are not exact either. (#393)
    *
    * The method returns `true` if there is no approximate representation
    * available (i.e., `approximation` is `None`), indicating that the
    * entity is exact. Otherwise, it returns `false`.
    *
    * @return a `Boolean` indicating whether the entity is exact (`true`)
    *         or has an approximation (`false`).
    */
  lazy val isExact: Boolean = a.isExact && b.isExact

  /**
    * Method to determine the depth of this Expression.
    *
    * @return the depth (an atomic expression has depth of 1).
    */
  lazy val depth: Int =
    1 + math.max(a.depth, b.depth)

  /**
    * Action to simplify this Expression as a Field.
    * NOTE that because we need to be able to evaluate this Expression exactly,
    * we need to be sure that the Context passed in to f.evaluate is not None.
    *
    * @return the materialized Field.
    */
  def evaluate(context: Context): Option[Eager] =
    f.evaluate(a, b)(context)

  /**
    * Provides the terms that comprise this `CompositeExpression`.
    *
    * @return a sequence of `Expression` objects representing the individual terms of this `CompositeExpression`.
    */
  lazy val terms: Seq[Expression] =
    Seq(a, b)

  /**
    * Provides an approximation of this number, if applicable.
    *
    * This method attempts to compute an approximate representation of the number
    * in the form of a `Real`, which encapsulates uncertainty or imprecision
    * in its value. If no meaningful approximation is possible for the number, it
    * returns `None`.
    *
    * @param force see `approximateUnlessExact`: an exact `BiFunction` declines unless forced,
    *              while its operands are forced either way.
    * @return an `Option[Real]` containing the approximate representation
    *         of this `Number`, or `None` if no approximation is available.
    */
  // NOTE: this used to end in `maybeValuable.asInstanceOf[Option[eager.Real]]`, with a TODO (#394)
  // saying the cast was a potential ClassCastException. It was: `f` is `(Eager, Eager) => Eager`,
  // and nothing obliges it to return a `Real`. √2 is the case that finally hit it -- `Power` on two
  // exact operands yields `Complex(ComplexPolar(√2, 0𝛑, 2))`, a Complex that happens to be real.
  // Asking the result for its own approximation is both honest and total: `Complex.approximation`
  // already narrows to the modulus when `isReal`, and returns None when it is genuinely complex,
  // which is the right answer for a method typed `Option[Real]`.
  def approximation(force: Boolean): Option[eager.Real] =
    approximateUnlessExact(force) {
      // NOTE an operand with no approximation has no real one, which is not an error: see the NOTE above (#419).
      for {
        x <- a.approximation(true)
        y <- b.approximation(true)
        z <- f(x, y) match {
          case r: eager.Real => Some(r)
          case e => e.approximation(true)
        }
      } yield z
    }

  /**
    * Attempts to compute an approximation of a complex operation defined by `f`
    * using the approximations of components `a` and `b`. The operation can be
    * a sum, product, power, or other types defined by `f`.
    *
    * @param force A boolean flag indicating whether the approximation should
    *              forcibly be computed even if conditions might not favor it.
    *
    * @return An `Option` containing the computed `Eager` result if successful,
    *         or `None` if the approximation cannot be determined.
    */
  override def approximationComplex(force: Boolean = false): Option[Eager] =
    for {
      za <- a.approximationComplex(force)
      zb <- b.approximationComplex(force)
      result <- f match {
        case Sum =>
          Some(Eager(za.toField + zb.toField))
        case Product =>
          Some(Eager(za.toField `multiply` zb.toField))
        case Power =>
          Some(Eager(za.toField `power` zb.toField))
        case _ => None
      }
    } yield result
}

object BiFunction {
  /**
    * Constructs a BiFunction instance based on the provided DyadicTriple.
    * The method converts the left side of the DyadicTriple to a tuple and pairs it with the right side,
    * creating a BiFunction with the extracted components.
    *
    * NOTE: this is here mostly for historical purposes.
    * We no longer use DyadicTriple except as a convenience in the unit tests.
    *
    * @param dt the DyadicTriple from which the BiFunction will be initialized.
    *           The left side of the DyadicTriple is expected to provide a tuple,
    *           and the right side will be combined with this tuple to construct the BiFunction.
    * @return a new BiFunction initialized with the components derived from the given DyadicTriple.
    */
  def apply(dt: DyadicTriple): BiFunction = {
    val tuple = (dt.l.asTuple, dt.r)
    new BiFunction(tuple._1._2, tuple._2, tuple._1._1)
  }

  // NOTE the message a Noop carries for an indeterminate form; a spreadsheet shows it as the cell's error (#1071).
  private[expr] val infinityMinusInfinity: String = "∞ − ∞ is undefined"
  private[expr] val zeroTimesInfinity: String = "0 × ∞ is undefined"
  private[expr] def logarithmToBase(base: Expression): String = s"a logarithm to base ${base.render} is undefined"

  /**
    * Whether `base` is one no logarithm can be taken to: 1, 0, or a number known to be negative (#443).
    * A base that holds a reference stands as a variable and is never judged by its value (#1083);
    * once its value is substituted, at materialization, it is judged like any other.
    */
  private[expr] def isInvalidLogBase(base: Expression): Boolean =
    base.references.isEmpty && (base.signum < 0 || base.isExact && (base.isZero || base.isUnity))

  /**
    * The product of `x`, which is ∞ or -∞, and `y`, where `y` has a known sign (#1071).
    * A zero `y` is left to the 0 × ∞ case; a `y` whose sign is unknown gives `None`.
    */
  private[expr] def signedInfinity(x: Expression, y: Expression): Option[Expression] = {
    val maybeSign: Option[Int] = x match {
      case Infinity => Some(1)
      case UniFunction(Infinity, Negate) => Some(-1)
      case _ => None
    }
    for {
      s <- maybeSign
      t = y match {
        case Infinity => 1
        case UniFunction(Infinity, Negate) => -1
        case _ => y.signum
      }
      if t != 0
    } yield if s * t > 0 then Infinity else UniFunction(Infinity, Negate)
  }

  /**
    * Analyzes the current instance and tries to interpret it as an aggregate expression.
    * An aggregate expression is a specific pattern of nested operations (e.g., sums, products, powers)
    * that can be represented in a more general form.
    *
    * The method matches different cases where the current instance can be reduced to an
    * aggregate representation. If such a representation exists, it returns it wrapped
    * in an `Option`. If the instance does not match any of the aggregate patterns,
    * it returns `None`.
    *
    * @return An `Option` containing the aggregate representation, or `None` if the instance
    *         cannot be interpreted as an aggregate.
    */
  def asAggregate(b: BiFunction): Option[Expression] = b match {
    case BiFunction(Multiple(f, xs), Multiple(g, ys), Commutes(h)) if f == g && g == h =>
      Some(Aggregate(f, xs ++ ys))
    case BiFunction(Multiple(f, xs), y, Commutes(h)) if f == h =>
      Some(Aggregate(f, xs :+ y))
    case BiFunction(x, Multiple(f, ys), Commutes(h)) if f == h =>
      Some(Aggregate(f, x +: ys))
    case BiFunction(BiFunction(w, x, Sum), BiFunction(y, z, Sum), Product) =>
      Some(Aggregate(Sum, Seq(w :* y, w :* z, x :* y, x :* z)).simplify) // TODO why simplify? (#420)
    case BiFunction(BiFunction(w, x, Power), y, Power) =>
      Some(Aggregate(Power, Seq(w, x :* y)))
      // TODO combine the following two cases (#421)
    case BiFunction(a, UniFunction(BiFunction(b, c, Sum), Negate), Sum) =>
      Some(Aggregate(Sum, Seq(a, -b, -c)))
    case BiFunction(UniFunction(BiFunction(a, b, Sum), Negate), c, Sum) =>
      Some(Aggregate(Sum, Seq(-a, -b, c)))
    case _ =>
      None
  }

  implicit def convertFromDyadicTriple(dt: DyadicTriple): BiFunction = apply(dt)

  import com.phasmidsoftware.number.algebra.util.LatexRenderer

  /**
    * LatexRenderer for BiFunction expressions: `a + b`, `a \cdot b`, `a^{b}`, `\log_{b}(a)`, or the
    * function applied to both operands. An operand is parenthesized where it binds less tightly
    * than its operator, so `(a + b) \cdot c` keeps its grouping.
    *
    * NOTE this was `s"{$a ${bi.f} $b}"`, which wrote the function's name -- "*", "∧", "log" -- as
    * text between the operands, and grouped with braces, which LaTeX does not show (#766).
    */
  implicit val biFunctionLatexRenderer: LatexRenderer[BiFunction] = LatexRenderer.instance { bi =>
    val toLatex = summon[LatexRenderer[Expression]].toLatex
    bi.f match {
      // NOTE a negative second operand is written as a difference, "\pi - 1" rather than "\pi + (-1)" (#1008).
      case Sum =>
        val first = latexOperand(bi.a, sumPrecedence)
        val second = toLatex(bi.b)
        if precedence(bi.b) >= productPrecedence && second.startsWith("-") then s"$first - ${second.drop(1)}"
        else s"$first + ${latexOperand(bi.b, productPrecedence)}"
      // NOTE the factors in the order render writes them (#906): e × 2 renders as 2·e, and was written e · 2.
      case Product =>
        ProductRendering.ordered(Seq(bi.a, bi.b)).zipWithIndex.map {
          case (x, 0) => latexOperand(x, productPrecedence)
          case (x, _) => latexOperand(x, powerPrecedence)
        }.mkString(s" ${LatexRenderer.latexCdot} ")
      case Power =>
        s"${latexOperand(bi.a, atomicPrecedence)}^{${toLatex(bi.b)}}"
      case Log =>
        s"\\log_{${toLatex(bi.b)}}(${toLatex(bi.a)})"
      case f =>
        LatexRenderer.operator(f.name, toLatex(bi.a), toLatex(bi.b))
    }
  }

  /**
    * How tightly an expression binds, for deciding where its LaTeX needs parentheses: a sum least,
    * then a product or a negation, then a power, and anything else -- a value, a constant, a
    * function applied in parentheses -- most of all.
    */
  private[expr] val sumPrecedence: Int = 1
  private[expr] val productPrecedence: Int = 2
  private[expr] val powerPrecedence: Int = 3
  private[expr] val atomicPrecedence: Int = 4

  private def precedence(x: Expression): Int = x match {
    case BiFunction(_, _, Sum) => sumPrecedence
    case BiFunction(_, _, Product) | UniFunction(_, Negate) => productPrecedence
    case BiFunction(_, _, Power) => powerPrecedence
    case _ => atomicPrecedence
  }

  /**
    * The LaTeX of an operand, in parentheses if it binds less tightly than `minimum`.
    *
    * @param x       the operand
    * @param minimum the least precedence that needs no parentheses
    * @return the operand's LaTeX
    */
  private[expr] def latexOperand(x: Expression, minimum: Int): String = {
    val latex = summon[LatexRenderer[Expression]].toLatex(x)
    if (precedence(x) < minimum || latex.startsWith("-") && minimum > sumPrecedence) s"($latex)" else latex
  }
}

object ProductExpression {
  /**
    * Extractor for `BiFunction(a, b, Product)` — returns `(a, b)` as a tuple
    * suitable for use with `CommutativeExtractor` subtypes.
    *
    * @param expr the `Expression` to match
    * @return `Some((a, b))` if the expression is a Product, `None` otherwise
    */
  def unapply(expr: Expression): Option[(Expression, Expression)] =
    expr match {
      case BiFunction(a, b, Product) => Some((a, b))
      case _ => None
    }
}

/**
  * Extractor for `BiFunction(a, b, Sum)` — returns `(a, b)` as a tuple
  * suitable for use with `CommutativeExtractor` subtypes.
  */
object SumExpression {
  def unapply(expr: Expression): Option[(Expression, Expression)] =
    expr match {
      case BiFunction(a, b, Sum) => Some((a, b))
      case _ => None
    }
}

/**
  * Commutative extractor for the Euler recognition pattern cos(θ) + i·sin(θ).
  *
  * Matches a pair `(left, right)` where one side is `cos(θ)` and the other is
  * `i·sin(θ)` (in either multiplication order), returning `(θ_from_cos, θ_from_sin)`.
  * The caller guards with `θ1 == θ2`.
  *
  * `extractLeft` excludes the `i·sin` shape so the two roles are mutually exclusive,
  * preventing the swap path from producing spurious matches.
  */
object EulerSumCommutative extends CommutativeExtractor[Expression, Expression] {
  protected def extractLeft(e: Expression): Option[Expression] = e match {
    case BiFunction(I, Sin(_), Product) => None // belongs on the right
    case BiFunction(Sin(_), I, Product) => None // belongs on the right
    case Cos(θ) => Some(θ)
    case _ => None
  }

  protected def extractRight(e: Expression): Option[Expression] = e match {
    case BiFunction(I, Sin(θ), Product) => Some(θ)
    case BiFunction(Sin(θ), I, Product) => Some(θ)
    case _ => None
  }
}

/**
  * An object that extracts and matches expressions based on the commutative property
  * of multiplication with the identity element (unity).
  *
  * This object extends `CommutativeExtractor` and provides the specific implementation
  * for extracting expressions in the form of a multiplicative operation where one operand
  * is the multiplicative identity (unity), and the other is the remaining expression.
  *
  * It defines the following extraction rules:
  * - The `extractLeft` method always extracts and returns the input expression as-is.
  * - The `extractRight` method matches an expression that is the multiplicative identity
  *   (`IsUnity(x)`) and extracts the contained value `x`.
  *
  * The unapply mechanism allows this extractor to match pairs of expressions in a commutative
  * manner, ensuring symmetry in the analysis of multiplicative operations.
  */
object MultiplicativeIdentityCommutative extends CommutativeExtractor[Expression, Expression] {
  protected def extractLeft(e: Expression): Option[Expression] = Some(e)

  protected def extractRight(e: Expression): Option[Expression] = e match {
    case IsUnity(x) => Some(x)
    case _ => None
  }
}

/**
  * Extractor for commutative additive operations with an identity element (zero).
  *
  * This object is a specialized implementation of the `CommutativeExtractor` trait,
  * specifically designed to handle expressions where one side of a commutative addition
  * operation is an additive identity (e.g., zero).
  *
  * It operates under the assumption that addition is commutative and attempts to extract
  * sub-expressions from either side of a binary expression in a manner that accounts for
  * the commutativity of the operation.
  *
  * The left-hand side of the expression is simply returned as-is, while the right-hand
  * side is inspected to check if it represents the additive identity (zero). If the
  * right-hand side is zero, its associated sub-expression is extracted.
  */
object AdditiveIdentityCommutative extends CommutativeExtractor[Expression, Expression] {
  protected def extractLeft(e: Expression) = Some(e)

  protected def extractRight(e: Expression): Option[Expression] = e match {
    case IsZero(x) => Some(x)
    case _ => None
  }
}

/**
  * Extractor object for handling negation expressions in a commutative manner.
  * Matches pairs of expressions where one is an `Expression` and the other is
  * a negated `ValueExpression(-1)`.
  *
  * This object extends the `CommutativeExtractor` to allow the extraction
  * of operands in any order (i.e., it supports both (A, B) and (B, A) configurations).
  */
object ExpressionNegationCommutative extends CommutativeExtractor[Expression, Expression] {
  protected def extractLeft(e: Expression): Option[Expression] = e match {
    case x: Expression => Some(x)
  }

  protected def extractRight(e: Expression): Option[Expression] = e match {
    case IsMinusOne(x) => Some(x)
    case _ => None
  }
}


/**
  * Extractor object for handling negation expressions in a commutative manner.
  * Matches pairs of expressions where one is a plain `Expression` and the other
  * is its negation `UniFunction(x, Negate)`.
  *
  * `extractLeft` excludes negated expressions so that the two roles are mutually
  * exclusive. This prevents the swap path in `CommutativeExtractor` from binding
  * `a` to a negated expression and producing a spurious `a == b` match.
  *
  * With this fix the commented-out shorthand in `structuralMatcher` works correctly:
  * {{{
  *   case ProductExpression(ExpressionComplementaryCommutative(a, b)) if a == b =>
  *     minusXSquared(a)
  * }}}
  */
object ExpressionComplementaryCommutative extends CommutativeExtractor[Expression, Expression] {
  protected def extractLeft(e: Expression): Option[Expression] = e match {
    case UniFunction(_, Negate) => None // negated expressions belong on the right
    case x => Some(x)
  }

  protected def extractRight(e: Expression): Option[Expression] = e match {
    case UniFunction(x, Negate) => Some(x) // return the inner (un-negated) expression
    case _ => None
  }
}

/**
  * Extractor object for commutative operations between an `InversePower` and a
  * value that can be powered, represented by `CanPower[eager.Number]`.
  *
  * This object extends `CommutativeExtractor`, enabling it to automatically
  * handle both `(left, right)` and `(right, left)` orderings in commutative
  * binary operations. Specifically, it extracts:
  * - An `InversePower` from the "left" side of the expression, provided the
  *   base of the inverse power (`n`) is greater than 1.
  * - A `CanPower[eager.Number]` from the "right" side of the expression.
  *
  * The unapply method allows pattern matching to operate on pairs of expressions,
  * extracting valid `(InversePower, CanPower[eager.Number])` pairs regardless of their
  * position in the tuple.
  */
object InversePowerTimesNumberCommutative extends CommutativeExtractor[InversePower, CanPower[eager.Number]] {
  protected def extractLeft(e: Expression): Option[InversePower] = e match {
    // NOTE the radicand's sign is checked here, not in the caller's guard, so that a root that does
    // not qualify (i, as in i · √3) lets the extractor try the other order (#830).
    case ValueExpression(ip@InversePower(n, x), _) if n > 1 && x.signum >= 0 => Some(ip)
    case _ => None
  }

  protected def extractRight(e: Expression): Option[CanPower[eager.Number]] = e match {
    case ValueExpression(b: CanPower[eager.Number] @unchecked, _) => Some(b)
    case _ => None
  }
}

/**
  * Fully symmetric commutative extractor for Sum expressions.
  * Both positions accept any `Expression`; the inner match in
  * `matchBiFunctionIdentitiesSum` applies the specific guards.
  * Used for Pythagorean and related identities where both operands
  * are `CompositeExpression` and no asymmetric role distinction applies.
  */
object SumSymmetricCommutative extends CommutativeExtractor[Expression, Expression] {
  protected def extractLeft(e: Expression): Option[Expression] = Some(e)

  protected def extractRight(e: Expression): Option[Expression] = Some(e)
}