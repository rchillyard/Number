/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager
import com.phasmidsoftware.number.algebra.eager.{Eager, InversePower, IsImaginary, QuadraticSolution, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.expression.algebraic.{Equation, QuadraticEquation}
import scala.reflect.ClassTag

/**
  * Companion object providing an extractor for retrieving the `Eager` value associated with a given `Expression`.
  * The extractor is used to match on `Expression` instances and specifically identify instances
  * that are `ValueExpression` containing an `Eager` component.
  */
object IsEager {
  /**
    * Extractor method to deconstruct an `Expression` and retrieve the associated `Eager` value if applicable.
    * This will match both `Literal` and `NamedConstant` cases.
    *
    * @param expression the `Expression` instance to be analyzed and matched.
    * @return an `Option` containing the `Eager` value if the input is a `ValueExpression` with an `Eager` component; `None` otherwise.
    */
  def unapply(expression: Expression): Option[Eager] = expression match {
    case ValueExpression(e: Eager, _) => Some(e)
    case _ => None
  }
}

/**
  * Companion object for the `IsZero` extractor.
  *
  * This object provides a custom pattern matching mechanism for the `Expression` trait.
  * It matches any `Expression` that evaluates to a zero value, allowing concise and readable
  * extraction of such cases.
  */
object IsZero {
  /**
    * Extractor method to match an `Expression` that evaluates to zero.
    * If the given `Expression` has a zero value, the method returns `Some(expr)`;
    * otherwise, it returns `None`.
    *
    * @param expr the `Expression` to check for a zero value
    * @return an `Option[Expression]` containing the input `expr` if it evaluates to zero, or `None` otherwise
    */
  // NOTE a formula with a cell reference is not zero for an identity rule, whatever its value now:
  // A1 * B2 is not 0 because A1 is 0, since B2 may have no value (#1051, as #1042).
  def unapply(expr: Expression): Option[Expression] =
    Option.when(expr.references.isEmpty && expr.isZero)(expr)
  //    expr match {
  //      case Zero => Some(Zero)
  //      case ValueExpression(z: Zeroable, _) if z.isZero => Some(expr)
  //      case _ => None
  //    }
}

/**
  * Object `IsUnity` is used to identify and extract instances of `Expression` that represent unity.
  * Unity is determined based on the `isUnity` property of the `Expression`.
  */
object IsUnity {
  /**
    * Extracts an `Expression` if it represents unity.
    *
    * This method serves as an extractor that can be used in pattern matching
    * to determine if the provided `Expression` is unity, as defined by its `isUnity` property.
    * If the `Expression` is unity, it is returned wrapped in an `Option`. Otherwise, `None` is returned.
    *
    * @param expr the `Expression` to be checked and potentially extracted
    * @return an `Option` of the `Expression` if it represents unity, or `None` otherwise
    */
  // NOTE nor is it one: A1 ∧ B2 is not 1 because A1 is 1, since B2 may have no value (#1051, as #1042).
  def unapply(expr: Expression): Option[Expression] =
    Option.when(expr.references.isEmpty && expr.isUnity)(expr)
}

/**
  * Object `IsMinusOne` is used to identify and extract instances of `Expression` that represent -1.
  */
object IsMinusOne {
  /**
    * Extractor method to determine if the given `Expression` represents the value -1.
    *
    * @param expr the input `Expression` to be checked and extracted
    * @return an `Option[Expression]` containing the matched expression if it represents -1,
    *         or `None` if it does not match
    */
  def unapply(expr: Expression): Option[Expression] =
    expr match {
      case MinusOne => Some(MinusOne)
      case ValueExpression(WholeNumber(-1), _) => Some(expr)
      case UniFunction(IsUnity(_), Negate) => Some(MinusOne)
      case _ => None
    }
}

/**
  * Provides a mechanism to determine whether an `Expression` can be represented
  * as an integer value and, if so, extracts the corresponding integer value.
  *
  * The `IsIntegral` object acts as an extractor, allowing pattern matching
  * against `Expression` instances to identify those that represent whole
  * numbers. This is particularly useful when working with complex expressions
  * that may or may not simplify to integers.
  */
object IsIntegral {
  /**
    * Extractor method for determining if an `Expression` represents an integer value.
    *
    * This method attempts to match the given `Expression` and identify if it can
    * be reduced to an integer value. If the `Expression` is a `ValueExpression`
    * containing a `WholeNumber`, or a `Rational` that is an integer (i.e., it has
    * no fractional part), the corresponding integer value is returned.
    *
    * @param expr the `Expression` to be analyzed for possible extraction of an integer value
    * @return an `Option[Int]` containing the integer value if the input expression can
    *         be reduced to an integer, or `None` otherwise
    */
  def unapply(expr: Expression): Option[Int] = expr match {
    case v: ValueExpression =>
      v.value match {
        case w: WholeNumber => Option.when(w.x.isValidInt)(w.x.toInt)
        case r: Rational if r.isWhole => Some(r.toInt)
        case _ => None
      }
    case _ => None
  }
}

/** Matches a commutative BiFunction, exposing all three components.
  * Currently Sum and Product are commutative; Power is not.
  */
object IsCommutative {
  def unapply(e: Expression): Option[(Expression, Expression, ExpressionBiFunction)] = e match {
    case BiFunction(x, y, f@(Sum | Product)) =>
      Some((x, y, f))
    case _ =>
      None
  }
}

/**
  * The `QuadraticValue` object provides functionality for extracting components
  * of a quadratic-related `Expression` through pattern matching.
  * It identifies specific cases such as `Root` or `Literal` with a `QuadraticSolution`
  * and produces structured data accordingly.
  */
object QuadraticValue {
  /**
    * Extractor method for deconstructing an `Expression` into an `Equation` and an integer branch index, if applicable.
    * This method matches specific patterns within the `Expression`: either a `Root` case or a `Literal` case
    * containing a `QuadraticSolution`. If such patterns are not found, the method returns `None`.
    *
    * @param expr the `Expression` instance to be deconstructed
    * @return an `Option` containing a tuple of an `Equation` and an integer branch index if the match succeeds,
    *         otherwise `None`
    */
  def unapply(expr: Expression): Option[(Equation, Int)] = expr match {
    case Root(eq, branch) =>
      Some((eq, branch))
    case IsEager(qs: QuadraticSolution) =>
      val r = QuadraticRoot(qs)
      Some((r.equation, r.branch))
    case _ =>
      None
  }
}

/**
  * Matches a principal root of an exact radicand, as an `InversePower`, whether it is a literal (∛2) or the
  * positive root of x² - c, which is what a parsed square root, sqrt(2), simplifies to (#1068).
  * An even root qualifies only with a non-negative radicand, since √−1 · √−1 is not √1.
  */
object PrincipalRoot {
  def unapply(expr: Expression): Option[InversePower] = expr match {
    case ValueExpression(ip: InversePower, _) if ip.n > 1 && (ip.n % 2 == 1 || ip.number.signum >= 0) =>
      Some(ip)
    case NthRoot(r: eager.Number, 2, 0) if r.isExact && r.signum >= 0 =>
      Some(InversePower(2, r))
    case _ =>
      None
  }
}

/**
  * An object that provides utilities for working with nth root expressions.
  * Specifically, it allows for the deconstruction and extraction of components
  * from expressions that match specific root-related patterns.
  */
object NthRoot {
  /**
    * Extracts components of an expression that matches specific root-related patterns.
    *
    * @param expr The expression to be examined for matches.
    * @return An optional tuple containing components of the matched expression:
    *         - The `Eager` operand of the root expression.
    *         - The integer degree of the root.
    *         - The integer branch adjustment factor.
    *         Returns `None` if the expression does not match the expected patterns.
    */
  def unapply(expr: Expression): Option[(Eager, Int, Int)] = expr match {
    case Root(QuadraticEquation(Rational.zero, r), branch) =>
      Some((-r, 2, branch))
    case IsEager(v) => v match {
      case QuadraticSolution(eager.IsZero(_), InversePower(n, radicand), coeff, _) =>
        Some((radicand, n, (1 - coeff) / 2))
      // Add other root types if they exist
      case _ => None
    }
    case _ => None
  }
}

/**
  * Object `SquareRoot` provides a mechanism to extract and match square root operations
  * represented as a specific `Expression`.
  */
object SquareRoot {
  /**
    * Extractor method for matching a square root operation represented as an `NthRoot` with a radicand,
    * index of 2, and a branch.
    *
    * @param expr the `Expression` to be matched and decomposed.
    * @return an `Option` containing a tuple with the radicand and branch of the square root expression
    *         if the input matches; otherwise, `None`.
    */
  def unapply(expr: Expression): Option[(Eager, Int)] = expr match {
    case NthRoot(radicand, 2, branch) => Some(radicand, branch)
    case _ => None
  }
}

/**
  * Object `CubeRoot` provides an extractor method for matching and decomposing
  * expressions that represent cube root operations. This is specifically aimed
  * at identifying instances of `NthRoot` where the root value is 3.
  */
object CubeRoot {
  /**
    * Extractor method used to match an `NthRoot` expression with a radicand and a root
    * value of 3, identifying cube roots specifically. This method also extracts the
    * branch value of the `NthRoot`.
    *
    * @param expr the input `Expression` to be matched and decomposed
    * @return an `Option` containing a tuple of the radicand (of type `Eager`) and the branch (an `Int`)
    *         if the input is a valid `NthRoot` with a root value of 3; otherwise, `None`
    */
  def unapply(expr: Expression): Option[(Eager, Int)] = expr match {
    case NthRoot(radicand, 3, branch) => Some(radicand, branch)
    case _ => None
  }
}

/**
  * An object that provides pattern matching for determining whether a given `Expression`
  * represents an imaginary value.
  *
  * It attempts to evaluate the `Expression` and checks if it can be identified
  * as an imaginary value through the `IsImaginary` extractor.
  */
object IsImaginaryExpression {
  /**
    * Matches an `Expression` and attempts to extract an `Eager` value if it can be
    * determined as imaginary.
    *
    * @param x the `Expression` to be evaluated and checked for being imaginary.
    * @return an `Option` containing the extracted `Eager` value if the `Expression`
    *         is determined to be imaginary, or `None` otherwise.
    */
  def unapply(x: Expression): Option[Eager] =
    x.evaluateAsIs flatMap IsImaginary.unapply
}

/**
  * An extractor object that determines if a pair of expressions is related through
  * an imaginary expression in a commutative manner. This means that the imaginary
  * component can appear on either side of the tuple, and the extractor will match
  * in both cases.
  *
  * The extractor takes a tuple of two `Expression` objects as input and attempts
  * to find one of the expressions being an `IsImaginaryExpression`. If a match is
  * found, it extracts the eager value from the `IsImaginaryExpression` and returns
  * it along with the other expression in the tuple.
  */
object IsImaginaryExpressionCommutative {
  def unapply(e: (Expression, Expression)): Option[(Eager, Expression)] = e match {
    case (IsImaginaryExpression(m), x) =>
      Some((m, x))
    case (x, IsImaginaryExpression(m)) =>
      Some((m, x))
    case _ =>
      None
  }
}
/**
  * Companion object providing an extractor for identifying expressions involving
  * specific patterns with mathematical constants `i` (imaginary unit) and `π` (pi).
  */
object IPi {
  /**
    * Extractor method to determine if a given expression matches specific patterns
    * involving mathematical constants and operations.
    *
    * @param e The input expression to be checked.
    * @return True if the input expression matches predefined patterns, false otherwise.
    */
  def unapply(e: Expression): Boolean = e match {
    // NOTE leave these as Literal.
    case Literal(Eager.iPi, _) | Literal(InversePower(2, WholeNumber(-1)), _) =>
      true
    case BiFunction(I, Pi, Product) | BiFunction(Pi, I, Product) =>
      true
    case UniFunction(BiFunction(I, Pi, Product), Negate) | UniFunction(BiFunction(Pi, I, Product), Negate) =>
      true
    case BiFunction(I, UniFunction(Pi, Negate), Product) | BiFunction(UniFunction(Pi, Negate), I, Product) =>
      true
    case _ =>
      false
  }
}

/**
  * Abstract extractor for commutative binary operations.
  * Handles trying both (left, right) and (right, left) orderings automatically.
  *
  * @tparam A the type extracted from the "left" position
  * @tparam B the type extracted from the "right" position
  */
abstract class CommutativeExtractor[A, B] {
  /**
    * Extract value of type A from an expression.
    */
  protected def extractLeft(e: Expression): Option[A]

  /**
    * Extract value of type B from an expression.
    */
  protected def extractRight(e: Expression): Option[B]

  /**
    * Unapply method that tries both orderings on a tuple.
    * First tries (extractLeft(left), extractRight(right)),
    * then tries (extractLeft(right), extractRight(left)).
    */
  def unapply(pair: (Expression, Expression)): Option[(A, B)] =
    CommutativeExtractor.eitherOrder(pair)(extractLeft, extractRight)
}

object CommutativeExtractor {
  /**
    * Extracts an A and a B from a pair, in that order if it can, otherwise from the pair reversed.
    *
    * @param pair  the two operands of a commutative operation.
    * @param left  the extractor for the A.
    * @param right the extractor for the B.
    * @tparam T the type of the operands.
    * @return the A and the B, if one operand gives an A and the other a B.
    */
  def eitherOrder[T, A, B](pair: (T, T))(left: T => Option[A], right: T => Option[B]): Option[(A, B)] = {
    val (x, y) = pair
    (left(x), right(y)) match {
      case (Some(a), Some(b)) => Some((a, b))
      case _ =>
        (left(y), right(x)) match {
          case (Some(a), Some(b)) => Some((a, b))
          case _ => None
        }
    }
  }
}

/**
  * Commutative extractor by type, for the operands of a commutative operation on values rather than
  * expressions (#804). Given `val SolutionAndNumber = new CommutativeTypes[Solution, Number]`,
  * `case SolutionAndNumber(s, n)` matches a `Solution` and a `Number` in either order, as the two
  * mirrored cases it replaces did, trying the given order first.
  *
  * NOTE the type test is on the erased class, as the `@unchecked` patterns it replaces were. Each
  * operand keeps its own type as well, T & A and T & B, as it would in a typed pattern.
  *
  * @tparam A the type of one operand.
  * @tparam B the type of the other.
  */
class CommutativeTypes[A: ClassTag, B: ClassTag] {
  def unapply[T](pair: (T, T)): Option[(T & A, T & B)] =
    CommutativeExtractor.eitherOrder(pair)(CommutativeTypes.as[T, A], CommutativeTypes.as[T, B])
}

object CommutativeTypes {
  // NOTE the cast is sound: x is t, which is a T, and the type test has shown it is an X.
  private def as[T, X: ClassTag](t: T): Option[T & X] = t match {
    case x: X => Some(x.asInstanceOf[T & X])
    case _ => None
  }
}

object HasEuler {
  def unapply(e: Expression): Boolean = e match {
    case BiFunction(_: Euler, _, _) | BiFunction(_, _: Euler, _) =>
      true
    case _ =>
      false
  }
}

/**
  * Extractor matching `sin²(z)`, i.e. `BiFunction(UniFunction(z, Sine), Two, Power)`.
  * Returns the argument `z`.
  */
object IsSinSquared {
  def unapply(e: Expression): Option[Expression] = e match {
    case BiFunction(UniFunction(z, Sine), Two, Power) =>
      Some(z)
    case _ =>
      None
  }
}

/**
  * Extractor matching `cos²(z)`, i.e. `BiFunction(UniFunction(z, Cosine), Two, Power)`.
  * Returns the argument `z`.
  */
object IsCosSquared {
  def unapply(e: Expression): Option[Expression] = e match {
    case BiFunction(UniFunction(z, Cosine), Two, Power) =>
      Some(z)
    case _ =>
      None
  }
}

/**
  * Extractor matching `sinh²(z)`, i.e. `BiFunction(UniFunction(z, Sinh), Two, Power)`.
  * Returns the argument `z`.
  */
object IsSinhSquared {
  def unapply(e: Expression): Option[Expression] = e match {
    case BiFunction(UniFunction(z, Sinh), Two, Power) =>
      Some(z)
    case _ =>
      None
  }
}

/**
  * Extractor matching `cosh²(z)`, i.e. `BiFunction(UniFunction(z, Cosh), Two, Power)`.
  * Returns the argument `z`.
  */
object IsCoshSquared {
  def unapply(e: Expression): Option[Expression] = e match {
    case BiFunction(UniFunction(z, Cosh), Two, Power) =>
      Some(z)
    case _ =>
      None
  }
}

/**
  * An extractor object that checks if a given expression is hyperbolic by matching
  * it against the hyperbolic sine (sinh) or hyperbolic cosine (cosh) functions.
  *
  * The object provides an unapply method that takes an Expression as input and 
  * attempts to extract the inner expression `z` if the input expression matches 
  * the form of a hyperbolic function.
  *
  * Cases:
  * - Matches expressions of the form UniFunction(z, Sinh) or UniFunction(z, Cosh)
  *   and returns the inner expression `z` in a Some if matched.
  * - Returns None if the input expression does not match the hyperbolic form.
  */
object IsHyperbolic {
  def unapply(e: Expression): Option[Expression] = e match {
    case UniFunction(z, Sinh | Cosh) =>
      Some(z)
    case _ =>
      None
  }
}

/**
  * Concise pattern-match extractors for common `UniFunction` expression shapes.
  *
  * These allow simplification rules (e.g. Euler recognition) to be written
  * in readable, mathematical style:
  *
  * {{{
  *   case BiFunction(Cos(θ), BiFunction(I, Sin(θ2), Product), Sum) => ...
  *   case Exp(BiFunction(I, x, Product))                           => ...
  *   case Exp(BiFunction(a, BiFunction(I, b, Product), Sum))       => ...
  * }}}
  *
  * Each extractor matches `UniFunction(arg, FunctionCaseObject)` and returns
  * the inner argument. No changes to `core` are required.
  */

/** Matches `sin(θ)` → `UniFunction(θ, Sine)`, returns `θ`. */
object Sin {
  def unapply(e: Expression): Option[Expression] = e match {
    case UniFunction(θ, Sine) => Some(θ)
    case _ => None
  }
}

/** Matches `cos(θ)` → `UniFunction(θ, Cosine)`, returns `θ`. */
object Cos {
  def unapply(e: Expression): Option[Expression] = e match {
    case UniFunction(θ, Cosine) => Some(θ)
    case _ => None
  }
}

/**
  * Matches `exp(x)` → `UniFunction(x, Exp)`, returns `x`.
  *
  * NOTE: if the name `Exp` clashes with the `ExpressionFunction` case object
  * of the same name inside the match body, rename this extractor to `ExpX`.
  */
object ExpX {
  def unapply(e: Expression): Option[Expression] = e match {
    case UniFunction(x, Exp) => Some(x)
    case _ => None
  }
}

/** Matches `sinh(x)` → `UniFunction(x, Sinh)`, returns `x`. */
object SinhX {
  def unapply(e: Expression): Option[Expression] = e match {
    case UniFunction(x, Sinh) => Some(x)
    case _ => None
  }
}

/** Matches `cosh(x)` → `UniFunction(x, Cosh)`, returns `x`. */
object CoshX {
  def unapply(e: Expression): Option[Expression] = e match {
    case UniFunction(x, Cosh) => Some(x)
    case _ => None
  }
}
/**
  * Extractor matching a product in which a fuzzy factor appears more than once, however the product
  * is grouped (#971). A product is flattened into its factors, through nested products and product
  * aggregates, and each factor is read as a base and an integral power (`t` is `t`¹, `t ∧ 2` is `t`²).
  * It matches when some base that is not exact occurs more than once, and returns the factors with
  * each such base collected into one power: `g · t · t` gives `g, t ∧ 2`, and `t · t · t` gives `t ∧ 3`.
  *
  * A repeated factor is one quantity, so its uses are perfectly correlated: `t ∧ 2` has twice `t`'s
  * relative fuzz, whereas multiplying `t` by `t` as two values treats them as independent. Only a
  * fuzzy base is collected: for an exact one, independence makes no difference, and the factors are
  * returned as they were.
  */
object RepeatedFactors {
  def unapply(e: Expression): Option[Seq[Expression]] = e match {
    case BiFunction(_, _, Product) | Aggregate(Product, _) =>
      val bases = factors(e).map(baseAndPower)
      val repeated = bases.groupBy(_._1).collect { case (b, ps) if !b.isExact && ps.size > 1 => b }.toSet
      Option.when(repeated.nonEmpty)(
        bases.map(_._1).distinct.flatMap {
          case b if repeated.contains(b) => Seq(collect(b, bases.collect { case (`b`, n) => n }.sum))
          case b => bases.collect { case (`b`, n) => if (n == 1) b else b ∧ Expression(n) }
        })
    case _ =>
      None
  }

  /**
    * The power `b ∧ n`, evaluated at once where `b` is a value: the power is where the fuzz is
    * correlated, and once it is a value it combines with its neighbours as any value does.
    *
    * NOTE a cell reference is not evaluated here: it is not exact, so it is collected, but its value
    * is used only when the formula is evaluated, and A1·A1 stays A1 ∧ 2 (#1042).
    */
  private def collect(b: Expression, n: Int): Expression = {
    val power = b ∧ Expression(n)
    if (b.isAtomic && b.references.isEmpty) power.evaluateAsIs.orElse(power.approximation).map(Expression(_)).getOrElse(power) else power
  }

  private def factors(e: Expression): Seq[Expression] = e match {
    case BiFunction(a, b, Product) => factors(a) ++ factors(b)
    case Aggregate(Product, xs) => xs.flatMap(factors)
    case x => Seq(x)
  }

  private def baseAndPower(x: Expression): (Expression, Int) = x match {
    case BiFunction(b, IsIntegral(n), Power) => (b, n)
    case _ => (x, 1)
  }
}
