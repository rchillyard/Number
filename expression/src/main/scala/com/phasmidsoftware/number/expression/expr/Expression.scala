/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import cats.Show
import com.phasmidsoftware.matchers.{LogLevel, MatchLogger}
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager.Approximate
import com.phasmidsoftware.number.algebra.eager
import com.phasmidsoftware.number.algebra.eager.{Angle, Eager, InversePower, RationalNumber, WholeNumber}
import com.phasmidsoftware.number.algebra.grammar.MathAlgebra
import com.phasmidsoftware.number.core.misc.FP.recover
import com.phasmidsoftware.number.algebra.util.LatexRenderer
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.numerical.*
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.convertInt
import com.phasmidsoftware.number.expression.expr.Expression.em.ExpressionTransformer
import com.phasmidsoftware.number.expression.expr.Expression.{em, matchSimpler}
import com.phasmidsoftware.number.expression.expr.{BiFunction, CompositeExpression, IsUnity, IsZero, Literal, One, Sum, UniFunction, Zero}
import com.phasmidsoftware.number.algebra.grammar.mill.{Mill, MillException}
import com.phasmidsoftware.number.{core, expression}

import scala.annotation.tailrec
import scala.language.implicitConversions

/**
  * Trait Expression which defines the behavior of a lazily evaluated tree of mathematical operations and operands.
  *
  * NOTE there are only two subtypes of Expression: AtomicExpression and CompositeExpression
  * We do not use "sealed" because this module would grow much too large.
  */
trait Expression extends Lazy with Approximate {

  /**
    * Method to determine if this Expression cannot be simplified on account of it being atomic.
    *
    * @return true if this extends AtomicExpression
    */
  def isAtomic: Boolean

  /**
    * Action to evaluate this `Expression` as a `Field`, if possible.
    * NOTE: no simplification or representation-based conversion occurs here.
    *
    * @return an optional `Field`.
    */
  def evaluate(context: Context): Option[Eager]

  /**
    * Computes the fuzzy (approximate) value of this `Expression`.
    * If the current `Expression` can be matched to a simpler form via `matchSimpler`,
    * its fuzzy value is derived from the simplified expression. Otherwise, the `fuzzy` result
    * is delegated to the superclass implementation.
    *
    * @return an `eager.Real` representing the approximate value of this `Expression`
    */
  lazy val fuzzy: eager.Eager = simplify match { // CONSIDER this looks wrong! (#429)
    case IsEager(eager.Complex(c)) =>
      Eager(c)
    case _ =>
      materialize.fuzzy
  }

  /**
    * Method to determine if this `Expression` can be evaluated as is.
    * If so, then `materialize` will not lose any precision because no approximation will be required.
    * NOTE that, it is conceivable that simplifying `this` `Expression` first might result in an eager value
    * even though this method would return false.
    *
    * @return true if evaluateAsIs is defined.
    */
  lazy val isEager: Boolean = evaluateAsIs.isDefined

  /**
    * Multiplies this `Expression` with another `Lazy` instance.
    * If the other instance is of type `Expression`, a product operation is performed, and the result is simplified.
    * If the other instance is not of type `Expression`, an `ExpressionException` is thrown.
    *
    * @param other the `Lazy` instance to multiply with this `Expression`
    * @return a new `Lazy` instance representing the product of this `Expression` and the supplied `Lazy` instance
    * @throws ExpressionException if the provided `other` is not of type `Expression`
    */
  def multiply(other: Lazy): Lazy = other match {
    case x: Expression =>
      BiFunction(this, x, Product).simplify
    case _ =>
      throw ExpressionException(s"multiply: logic error on $other")
  }

  /**
    * Adds another `Lazy` instance to this `Expression` (#520).
    * If the other instance is of type `Expression`, a sum operation is performed, and the result is simplified.
    * If the other instance is not of type `Expression`, an `ExpressionException` is thrown.
    *
    * @param other the `Lazy` instance to add to this `Expression`
    * @return a new `Lazy` instance representing the sum of this `Expression` and the supplied `Lazy` instance
    * @throws ExpressionException if the provided `other` is not of type `Expression`
    */
  def add(other: Lazy): Lazy = other match {
    case x: Expression =>
      BiFunction(this, x, Sum).simplify
    case _ =>
      throw ExpressionException(s"add: logic error on $other")
  }

  /**
    * Transforms a value into a `Lazy` instance, allowing for deferred computation or evaluation.
    * NOTE that this method ignores `this`.
    *
    * @param x an `Eager` value, which becomes a `Literal`, or a `Lazy` one, which is returned as it is.
    * @return a `Lazy` instance representing the deferred computation or evaluation of the input
    * @note throws ExpressionException for a value that is neither, which `Valuable` does not allow.
    */
  def unit(x: Valuable): Lazy = x match
    case e: Eager => Literal(e)
    case l: Lazy => l
    case _ => throw ExpressionException(s"Expression.unit: $x is neither Eager nor Lazy")

  /**
    * Evaluates this `Expression` in the context of `AnyContext` without simplification or representation-based conversion.
    * This allows obtaining a direct evaluation of the `Expression` as a `Eager`, if possible.
    * NOTE: no simplification or representation-based conversion occurs here.
    *
    * @return either a `Some[Eager]` containing the value if evaluation is successful, or `None` otherwise.
    */
  lazy val evaluateAsIs: Option[Eager] =
    evaluate(AnyContext)

  /**
    * Simplifies the current `Expression` instance.
    * If a simpler representation of the `Expression` can be determined, it returns that representation.
    * Otherwise, it returns the current `Expression` unchanged.
    * NOTE: be careful not to invoke recursively.
    *
    * @return the simplified `Expression`, or the current `Expression` if no simplification is possible
    */
  lazy val simplify: Expression = {
    @tailrec
    def inner(x: Expression): Expression = matchSimpler(x) match { // ASIDE this does match all cases (need version 1.0.16 of Matchers to resolve the warning)
      case em.Match(e) =>
        Expression.logger(s"simplification of $x: $e")
        inner(e)
      case em.Miss(msg, e) =>
        Expression.logger(s"simplification of $x terminated by: $msg")
        e.asInstanceOf[Expression]
      case em.Error(e) =>
        throw ExpressionException(s"simplify.inner($x): Error:", e)
    }

    inner(this)
  }

  /**
    * Represents the optional approximate evaluation of a complex `Expression`.
    * The property retrieves the result of invoking the `approximationComplex` method
    * on the `simplify` field, passing `true` as an argument to indicate that
    * the result should be computed for complex approximations.
    *
    * This lazy value ensures that the computation is deferred until accessed,
    * and only computed once for performance optimization.
    *
    * @return An `Option` of type `Eager`, containing the approximate complex
    *         representation of this `Expression`, if available. Otherwise, `None`.
    */
  lazy val approximationComplex: Option[Eager] = simplify.approximationComplex(true)

  /**
    * Materializes this `Expression` into an `Eager` object by simplifying it, evaluating as-is,
    * optionally approximating it, and recovering with a defined exception in case of failure.
    *
    * This method should be the final step when dealing with an `Expression`.
    * Do not materialize early because that defeats the entire purpose of lazy evaluation.
    *
    * The method first simplifies the expression, attempts to evaluate it directly,
    * and then tries an approximation if necessary. Ultimately, it ensures the resulting
    * materialized object is an instance of `Eager`.
    *
    * The Eager result will be normalized if appropriate.
    *
    * @return an `Eager` representation of this `Expression` achieved through evaluation and/or approximation.
    */
  // NOTE where a cell reference has no value, the failure names it rather than reporting a logic error (#1037).
  // NOTE where every reference resolves, the values are substituted into a copy, which is simplified and evaluated
  // as the written-out formula would be; failing that, the formula is evaluated as it is (#1059). The formula
  // itself, and its simplify, keep the references. Where one does not resolve, nothing is substituted: in a copy,
  // A1 * B2 with A1 = 0 would simplify to 0, dropping the unresolved B2 (#1051).
  lazy val materialize: Eager = {
    val maybeCopy = Option.when(externals.nonEmpty && externals.forall(_.resolved.nonEmpty))(External.substitute(this))
    val asIs = maybeCopy.flatMap(_.simplify.evaluateAsIs) orElse simplify.evaluateAsIs
    val maybeValuable = asIs.map(normalizeIfAppropriate)
      .orElse(maybeCopy.flatMap(_.approximation))
      .orElse(approximation)
      .orElse(approximationComplex)
    lazy val unresolved = externals.filter(_.resolved.isEmpty).map(_.reference).distinct.sorted
    // NOTE an indeterminate form such as ∞ − ∞ simplifies to a Noop that says why (#1071).
    lazy val maybeUndefined: Option[String] = simplify match {
      case Noop(w) => Some(w)
      case _ => None
    }
    recover(maybeValuable)(ExpressionException(
      if unresolved.nonEmpty then s"materialize: unresolved references: ${unresolved.map(_.render).mkString(", ")}"
      else maybeUndefined.fold(s"materialize: logic error on $this")(w => s"materialize: $w")))
  }

  /**
    * The cell references in this `Expression`, such as "A2" and "Sheet2!B3" (#1037).
    *
    * A spreadsheet can use these to find which cells a formula depends on, and so what to
    * recalculate, without evaluating anything.
    *
    * NOTE a reference is mutable: its cell may be given another value at any time. So simplification
    * never uses the value a reference has now, and the conditions that test `references.isEmpty` are
    * what ensure it; a reference stands as a variable. An identity that holds for any value applies to
    * a reference too: A1 - A1 is 0, A1 + A1 is 2·A1 and A1/A1 is 1, the last by convention, since it
    * does not hold where A1 is 0 (#1083). Materializing uses the values, for rendering only (#1059).
    *
    * @return the set of references, empty for an expression that has none.
    */
  lazy val references: Set[CellReference] =
    externals.map(_.reference).toSet

  /**
    * Every `External` leaf of this `Expression`, in order, with repeats.
    */
  private[expr] lazy val externals: Seq[External] = this match {
    case x: External => Seq(x)
    case c: CompositeExpression => c.terms.flatMap(_.externals)
    // NOTE a function of a sequence is atomic, but it keeps its arguments, which may refer to cells (#1101).
    case f: SequenceFunction => f.s.externals ++ f.n.externals
    case c: ConvergentsOf => c.x.externals
    case s: SummationExpression => s.arguments.flatMap(_.externals)
    case _ => Nil
  }

  /**
    * A lazily evaluated optional approximation of this `Expression`.
    *
    * This field holds the result of simplifying the `Expression`
    * with the `approximation` flag set to `true`. If the approximation
    * is possible, it will store the approximated `RealField` value; otherwise,
    * it will remain `None`.
    *
    * This approximation is computed based on the context of
    * the `simplify` method, which determines how the expression
    * should be approximated.
    */
  lazy val approximation: Option[eager.Real] = simplify.approximation(true)

  /**
    * The `force` gate shared by the composite `Expression`s (#731).
    *
    * `force` governs the node it is given to, not the tree below it: a composite that is itself
    * exact declines to approximate unless forced, because approximating it would manufacture an
    * inexact value from an exact one -- and that is the work the caller has not asked for. A
    * composite that is already inexact has nothing to decline, so it answers whatever it can.
    *
    * Operands are a different question and are always forced: to approximate `log_2(e)` you must
    * approximate both parts, whether or not either is exact. So each composite passes `true` down
    * and applies this gate to its own result.
    *
    * Leaves need no gate: a leaf that already holds a `RealField` manufactures nothing by returning it,
    * and one that does not (a `WholeNumber`, say) is declined by `Structure.approximation` for the
    * same reason this gate exists.
    *
    * @param force        true if the caller requires an approximation whatever the cost.
    * @param approximation the approximation to compute, by name, if this node does not decline.
    * @return `approximation` if `force` or if this `Expression` is inexact; otherwise `None`.
    */
  protected def approximateUnlessExact(force: Boolean)(approximation: => Option[eager.Real]): Option[eager.Real] =
    if force || !isExact then approximation else None

  /**
    * Method to determine if the materialized value of this `Expression` is defined and corresponds to a `Number`.
    * If this expression is exact, then evaluate as is and convert the result to a `Number`.
    * Otherwise, we simply materialize this expression and convert the result to a `Number`.
    *
    * @return a `Some(x)` if this materializes as a `Number`; otherwise `None`.
    */
  lazy val asCoreNumber: Option[numerical.FuzzyNumber] =
    if isExact then
      evaluateAsIs match {
        case Some(x: numerical.FuzzyNumber) => Some(x)
        case _ => None
      }
    else
      materialize match {
        case x: numerical.FuzzyNumber => Some(x)
        case _ => None
      }

  /**
    * Method to determine the depth of this Expression.
    *
    * @return the depth (an atomic expression has a depth of 1).
    */
  def depth: Int

  /**
    * Method to use when debugging to know exactly what an Expression is in tree form.
    * This is needed because toString and other renderers all use some sort of syntactic sugar to make things look nice for us humans.
    *
    * Creates a string representation of this `Expression` for debugging purposes.
    * Depending on the type of this `Expression`, the output format varies:
    * - For atomic `Product` instances (arity 0), the `productPrefix` is returned.
    * - For non-atomic `Product` instances, the `productPrefix` is combined with the `debug` representation
    *   of contained sub-expressions (if they are `Expression`s) or their `toString` representation otherwise.
    * - For all other cases, the default `toString` implementation is used.
    *
    * @return a `String` representation useful for debugging.
    */
  lazy val debug: String = this match {
    case p: Product if p.productArity == 0 =>
      p.productPrefix
    case p: Product =>
      s"${p.productPrefix}(${
        p.productIterator.map {
          case e: Expression => e.debug
          case x => x.toString
        }.mkString(", ")
      })"
    case _ =>
      toString
  }

  /**
    * Determines if the current `Expression` or any of its sub-expressions contains the constant `I`.
    *
    * For `Expression` instances:
    * - If the `Expression` is exactly the constant `I`, returns `true`.
    * - If the `Expression` is a composite of other expressions (`CompositeExpression`), recursively searches
    *   through the terms to check if any of them contains the constant `I`.
    * - For all other cases, returns `false`.
    *
    * @return `true` if the constant `I` is present in the `Expression` or its components, `false` otherwise.
    */
  lazy val containsI: Boolean = this match {
    case I => true
    case c: CompositeExpression => c.terms.exists(_.containsI)
    case _ => false
  }

  /**
    * Normalizes the given `Eager` instance if it is not of type `Angle`.
    * If the input is already an instance of `Angle`, it is returned as is.
    * For other types of `Eager`, the `normalize` method is invoked to
    * obtain the normalized result.
    * The reason we don't normalize Angles is that we don't want to turn 2𝛑 into zero.
    *
    * @param e the `Eager` instance to potentially normalize
    * @return the input instance if it is of type `Angle`, otherwise the normalized version of the input
    */
  private def normalizeIfAppropriate(e: Eager) = e match {
    case x: Angle => x
    // NOTE an exact imaginary root materializes as an ExactComplex: √-3 is i√3 (#1089).
    case x@eager.InversePower(2, _) if eager.ExactComplex.NotReal.unapply(x).isDefined =>
      eager.ExactComplex.lift(x).fold(x.normalize)(_.normalize)
    case x =>
      x.normalize
  }

  // NOTE This can be useful for debugging: it allows you to see the value of this Expression.
  // However, it can also cause a stack overflow so use it sparingly!
  //  val approx = simplify.approximation getOrElse RealField.NaN
}

/**
  * The `Expression` companion object provides utilities for creating, manipulating, and parsing expressions.
  *
  * Methods and values within this object help in constructing expressions from various types like `Field` or `Int`,
  * perform conversions, parse string representations of expressions, define constants, and offer implicit operators
  * for working with expressions.
  *
  * It offers functionalities for mathematical operations, common constants, and extensions to manipulate operations
  * in a lazy manner.
  */
object Expression {

  // NOTE The LogLevel is number.logging.expression-matchers (#868).
  lazy val matchLogLevel: LogLevel = ExpressionConfig.matchLogLevel
  implicit val logger: MatchLogger = MatchLogger(matchLogLevel, classOf[Expression])
  implicit val em: ExpressionMatchers = new ExpressionMatchers {}

  /**
    * The canonical `MathAlgebra` for `Expression`, found in implicit scope by any grammar that
    * builds one (#780).
    */
  given MathAlgebra[Expression] = ExpressionAlgebra

  import cats.Eq
  import cats.syntax.eq.*

  /**
    * Provides a given instance of the `Show` type class for the `Expression` type.
    * This enables rendering of an `Expression` instance to a `String` representation
    * using the `render` method of the `Expression`.
    *
    * @return A `Show` instance for the `Expression` type.
    */
  given Show[Expression] = Show.show(_.materialize.render)

  // TODO ExpressionEq.given also handles Aggregate commutatively, but nothing ever imports it,
  // so this one wins throughout. Decide which of the two to keep rather than leaving both (#399).
  //
  // NOTE this is the QUANTITY comparison, and `==` is the REPRESENTATION comparison (#724).
  // `ValueExpression.equals` compares `value == that.value`, so `Literal(RealField(Rational(2)))` and
  // `Two`, which holds a `WholeNumber`, are NOT `==`; they are `===`, because `Eager.eqv` sees
  // across the representations. That is the division `RealField.eqv`'s own NOTE describes, and it is
  // what lets `hashCode` be `value.hashCode()` and agree with `equals`: a hash can track one
  // representation and cannot track an equivalence over all of them.
  //
  // NOTE therefore `BiFunction.operandsMatch` uses `==` and NOT this. Its `hashCode` hashes its
  // operands, so an `equals` built on this one would make every BiFunction over a literal
  // inconsistent with its own hash, which is the defect #724 was filed for.
  given Eq[Expression] = new Eq[Expression] {
    def eqv(x: Expression, y: Expression): Boolean = (x, y) match {
      // Both wrap a value - compare the QUANTITIES, across representations
      case (a: ValueExpression, b: ValueExpression) =>
        a.value === b.value

      // Both are atomic - use default equality
      // TODO there are other case where we should return true, for example where one expression is a Literal and the other is a more specific NamedExpression (#399)
      case (a: AtomicExpression, b: AtomicExpression) =>
        a == b

      // Composites recurse, so that this relation is CONGRUENT with the structure: two
      // expressions built the same way over equivalent leaves are equivalent. Without the
      // recursion it was `a == b` here, and `UniFunction(Literal(RealField(2)), Negate)` was not
      // equivalent to `UniFunction(Two, Negate)` although its operand was (#724).
      case (UniFunction(a1, f1), UniFunction(a2, f2)) if f1 == f2 =>
        eqv(a1, a2)

      case (BiFunction(a1, b1, f1), BiFunction(a2, b2, f2)) if f1 == f2 =>
        (eqv(a1, a2) && eqv(b1, b2)) || (f1.commutes && eqv(a1, b2) && eqv(b1, a2))

      // NOTE Aggregate's own `==` is its case class's and is order-SENSITIVE, so reordering its
      // terms gives an unequal expression unless it is simplified first. This relation is not
      // used for hashing, so it may be order-independent for a commutative function, and is.
      case (Aggregate(f1, es1), Aggregate(f2, es2)) if f1 == f2 =>
        es1.length == es2.length && (
          if (f1.commutes) es1.forall(e1 => es2.exists(e2 => eqv(e1, e2)))
          else es1.zip(es2).forall { case (e1, e2) => eqv(e1, e2) })

      // Any other composite pair - compare structure
      case (a: CompositeExpression, b: CompositeExpression) =>
        a == b

      // Different types - not equal
      case _ => false
    }
  }

  /**
    * Implicit class to allow various operations to be performed on an Expression.
    *
    * @param x an Expression.
    */
  implicit class ExpressionOps(x: Expression) {

    /**
      * Method to lazily multiply x by y.
      *
      * @param y another Expression.
      * @return an Expression which is the lazy product of x and y.
      */
    infix def plus(y: Expression): Expression = (x, y) match {
      case (IsZero(_), _) =>
        y
      case (_, IsZero(_)) =>
        x
      case (IsUnity(_), _) =>
        BiFunction(One, y, Sum)
      case (_, IsUnity(_)) =>
        BiFunction(One, x, Sum)
      case _ =>
        BiFunction(x, y, Sum)
    }

    /**
      * Method to add this Expression and another Expression, resulting in an Expression.
      *
      * @param y the other Expression.
      * @return the sum of this and y.
      */
    def +(y: Expression): Expression = plus(y)

    /**
      * Method to lazily append the given expression to this expression using addition.
      *
      * @param y an Expression to be added to this expression.
      * @return an Expression resulting from the addition of this expression and the provided expression.
      */
    def :+(y: Expression): Expression =
      x plus y

    /**
      * Method to lazily subtract the Field y from x.
      *
      * @param y a Field.
      * @return an Expression which is the lazy product of x and y.
      */
    def -(y: Expression): Expression =
      plus(-y)

    /**
      * Method to lazily change the sign of this expression.
      *
      * @return an Expression which is this negated.
      */
    def unary_- : Expression = x match {
      case IsZero(_) =>
        x
      case _ =>
        UniFunction(x, Negate)
    }

    /**
      * Method to lazily multiply this expression by another expression.
      *
      * @param y another Expression to be multiplied with this expression.
      * @return an Expression representing the lazy product of this expression and the given expression.
      */
    infix def times(y: Expression): Expression = y match {
      case IsZero(_) if x != Infinity =>
        Zero
      case IsUnity(_) =>
        x
      case _ =>
        BiFunction(x, y, Product)
    }

    /**
      * Method to lazily multiply x by y.
      *
      * @param y a Number.
      * @return an Expression which is the lazy product of x and y.
      */
    def *(y: Expression): Expression =
      times(y)

    /**
      * Method to lazily perform an operation on x and y.
      *
      * @param y another Expression.
      * @return an Expression which represents the result of the operation.
      */
    def :*(y: Expression): Expression =
      x times y

    /**
      * Method to lazily yield the reciprocal of x.
      *
      * NOTE we shouldn't really be trying to simplify here. That should be taken care of downstream.
      *
      * @return an Expression representing the reciprocal of x.
      */
    def reciprocal: Expression = x match {
      case IsUnity(_) =>
        x
      case _ =>
        UniFunction(x, Reciprocal)
    }

    /**
      * Method to lazily divide x by y.
      *
      * @param y a Number.
      * @return an Expression which is the lazy quotient of x / y.
      */
    def /(y: Expression): Expression =
      :*(y.reciprocal)

    /**
      * Method to lazily raise x to the power of y.
      * NOTE that this is not the caret character.
      *
      * @param y the power to which x should be raised (an Expression).
      * @return an Expression representing x to the power of y.
      */
    def ∧(y: Expression): Expression = y match {
      case IsZero(_) =>
        One
      case IsUnity(_) =>
        x
      case _ =>
        BiFunction(x, y, Power)
    }

    /**
      * Method to lazily get the square root of x.
      *
      * @return an Expression representing the square root of x.
      */
    def sqrt: Expression = x match {
      case z: AtomicExpression =>
        z.evaluateAsIs flatMap (_.asCoreNumber) match {
          case Some(_) =>
            // ASIDE this was the old code: Literal(q.sqrt)
            x ∧ Eager.half
          case _ =>
            x ∧ Eager.half
        }
      case _ =>
        x ∧ Eager.half
    }

    /**
      * Method to lazily get the sine of x.
      *
      * @return an Expression representing the sin(x).
      */
    def sin: Expression =
      UniFunction(x, Sine)

    /**
      * Method to lazily get the cosine of x.
      *
      * @return an Expression representing the cos(x).
      */
    def cos: Expression =
      UniFunction(x, Cosine)

    /**
      * Method to lazily get the tangent of x.
      *
      * @return an Expression representing the tan(x).
      */
    def tan: Expression =
      sin :* cos.reciprocal

    /**
      * Method to lazily get the natural log of x.
      *
      * @return an Expression representing the log of x.
      */
    def ln: Expression =
      UniFunction(x, Ln)

    /**
      * Method to lazily get the value of `e` raised to the power of x.
      *
      * @return an Expression representing `e` raised to the power of x.
      */
    def exp: Expression =
      UniFunction(x, Exp)

    /**
      * Method to lazily get the value of `atan2(x, y)`, i.e., if the result is `z`, then `tan(z) = y/x`.
      *
      * @return an Expression representing `atan2(x, y)`.
      */
    def atan(y: Expression): Expression =
      BiFunction(x, y, Atan)

    /**
      * Computes the logarithm of a given expression to the specified base.
      *
      * @param b the base of the logarithm, represented as an Expression.
      * @return an Expression representing the logarithm of this expression to the base `b`.
      */
    def log(b: Expression): Expression =
      BiFunction(x, b, Log)

    /**
      * Method to lazily get the sine of x.
      *
      * @return an Expression representing the sin(x).
      */
    def sinh: Expression =
      UniFunction(x, Sinh)

    /**
      * Method to lazily get the cosine of x.
      *
      * @return an Expression representing the cos(x).
      */
    def cosh: Expression =
      UniFunction(x, Cosh)

    /**
      * Method to lazily get the tangent of x.
      *
      * @return an Expression representing the tan(x).
      */
    def tanh: Expression =
      sinh :* cosh.reciprocal

    /**
      * Eagerly compare this expression with y.
      *
      * NOTE this appears to be recursive! But it isn't
      *
      * @param comparand the number to be compared.
      * @return the result of the comparison.
      */
    def compare(comparand: Expression): Int =
      x.compare(comparand)
  }

  /**
    * Converts a given string into a `Valuable` representation.
    * This method allows implicit conversion from `String` to `Valuable`.
    *
    * @param w the input string to be converted into a `Valuable`.
    * @return a `Valuable` instance parsed from the provided string.
    */
  // NOTE the body used to be `apply(w)`, under an `@nowarn("cat=deprecation")` because
  // `Expression.apply(String)` was deprecated in 1.6.5 in favour of the `puremath` and `lazymath`
  // interpolators -- which lived in the `parse` module, above this one, so neither of the two
  // callers could follow the advice. They are in this module's `expression.parse` since 1.15.0 (#800). `apply(String)` is gone in 1.13.0 and its body is here
  // instead, so the conversion is unchanged and the suppression is no longer needed.
  implicit def fromString(w: String): Expression =
    parse(w) getOrElse Noop(w)

  /**
    * Converts a given number into an Expression by wrapping it as a RealField.
    *
    * @param x the number to be converted into an Expression
    * @return an Expression representing the input number
    */
  implicit def convertNumber(x: numerical.FuzzyNumber): Expression =
    apply(Eager(numerical.RealField(x)))

  /**
    * The following constants are helpful in getting an expression started.
    */
  val zero: Expression = Zero
  val one: Expression = One
  val pi: Expression = E
  val e: Expression = Pi
  val minusOne: Expression = MinusOne
  val two: Expression = Two

  /**
    * Transforms a given `Field` instance into an `Expression` by matching predefined constants
    * or wrapping the input `Field` when no match is found.
    *
    * @param x the `Field` instance to be converted into an `Expression`
    * @return an `Expression` representing the input `Field`, either as a predefined constant or a wrapped literal
    */
  def apply(x: Eager): Expression = x match {
    case Eager.zero =>
      Zero
    case Eager.one =>
      One
    case Eager.minusOne =>
      MinusOne
    case Eager.two =>
      Two
    case Eager.pi =>
      Pi
    case Eager.e =>
      E
    case Eager.infinity =>
      Infinity
    case _ =>
      Literal(x) // CONSIDER invoking ValueExpression instead (#430)
  }

  def apply(r: Rational): Expression = apply(Eager(r))

  /**
    * The following method is helpful in getting an expression started
    * (i.e., used as the leftmost operand).
    */
  def apply(x: Int): Expression = x match {
    case -1 =>
      minusOne
    case 0 =>
      zero
    case 1 =>
      one
    case 2 =>
      two
    case _ =>
      ValueExpression(x)
  }

  /**
    * Method to parse a String as an Expression.
    * 
    * NOTE while not deprecated, this method should normally be rejected
    * in favor of puremath, lazymath, etc.
    *
    * NOTE that, in particular, this parser fails when the string
    * includes signed numbers.
    * For example, the string "3 ∧ ( 2 ∧ -1 )" includes a signed value (-1).
    * You can parse the following equivalent string: "3 ∧ ( 2 ∧ (1 chs) )"
    *
    * NOTE the mill builds the `Expression` itself, through `ExpressionAlgebra` (#768). It used to
    * build a tree of its own, `mill.Expression`, which a private method here then converted.
    *
    * NOTE a string that parses into a mill which does not evaluate to a single value ("2 𝛑", for
    * example) yields None: Mill.evaluate reports that by throwing a MillException (#829).
    */
  def parse(x: String): Option[Expression] =
    Mill.parseInfix(x).toOption.flatMap { mill =>
      scala.util.Try(mill.evaluate[Expression]).recover { case _: MillException => None }.get
    }

  /**
    * Converts a `Field` instance into an `Expression`.
    *
    * @param f the `Field` to be converted into an `Expression`
    * @return an `Expression` instance representing the input `Field`
    */
  implicit def convertFieldToExpression(f: Eager): Expression =
    Expression(f)

  /**
    * Implicitly converts an integer into an `Expression` by wrapping it,
    * facilitating seamless conversions in mathematical operations.
    * TODO have a cache of existing values (#432)
    *
    * @param x the integer to be converted into an `Expression`
    * @return an `Expression` that represents the given integer
    */
  implicit def convertIntToExpression(x: Int): Expression =
    Expression(WholeNumber(x))

  /**
    * Converts a `Rational` number into an `Expression`.
    *
    * @param x the `Rational` number to be converted.
    * @return an `Expression` representing the input `Rational` number.
    */
  implicit def convertRationalToExpression(x: Rational): Expression =
    Expression(RationalNumber(x))

  /**
    * Matches and simplifies expressions based on their type.
    * For `AtomicExpression` instances, it applies `simplifyAtomic` specific to the atomic expression.
    * For `CompositeExpression`, it uses a compound matcher that attempts simplifications
    * in the following order: `simplifyComplementary`, `simplifyOperands`, `simplifyStructural`,
    * `simplifyIdentities`, `simplifyParity`, `simplifyExpand`, and `simplifyByEvaluation`.
    * For unsupported expression types, it returns an error message.
    *
    * @return an `ExpressionTransformer` that matches and applies the appropriate
    *         simplifications or transformations to the provided expression.
    */
  def matchSimpler: ExpressionTransformer = em.Matcher[Expression, Expression]("Expression:matchSimpler") {

    case x: AtomicExpression =>
      x.simplifyAtomic(x)

    case x: CompositeExpression =>
      em.eitherOr(simplifyComplementary,
        em.eitherOr(simplifyOperands,
          em.eitherOr(simplifyStructural,
            em.eitherOr(simplifyIdentities,
              em.eitherOr(simplifyParity,
                em.eitherOr(simplifyExpand,
                  simplifyByEvaluation))))))(x)

    case x =>
      em.Error(ExpressionException(s"matchSimpler unsupported expression type: $x"))
  }

  /**
    * Phase 0 of the simplification pipeline: eliminate a complementary pair, such as x and -x in a
    * sum or x and 1/x in a product, while the pair is still visible.
    *
    * NOTE this runs before `simplifyOperands` because that phase folds `-x` and `1/x` into a literal
    * when x is a `Literal`, and then the pair can be recognized only by value, which would cancel two
    * independent measurements that happen to be equal and opposite. Recognized here, by the
    * structure of the tree, x - x is exactly zero and x / x exactly one, however fuzzy x is (#727).
    *
    * Only the plain identities are applied here, and only where they are needed and hold: x is
    * fuzzy and finite, and for x / x nonzero. Everything else is left to `simplifyStructural`,
    * whose special cases come first.
    */
  def simplifyComplementary: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("Expression:simplifyComplementary") {
    x =>
      def finite(y: Expression): Boolean = y.evaluateAsIs.exists(z => z.toDouble.isFinite)
      def nonzero(y: Expression): Boolean = y.evaluateAsIs.exists(z => z.toDouble != 0)
      def inverse(f: ExpressionBiFunction): Option[(ExpressionMonoFunction, Expression)] = f match {
        case Sum => Some(Negate -> Zero)
        case Product => Some(Reciprocal -> One)
        case _ => None
      }
      // NOTE an exact operand already cancels by evaluation, through the later phases and their
      // normalization; order matters only where y carries fuzz. A reference is not evaluated in
      // simplification, so A1 - A1 cancels here, exact or not (#1051).
      def holds(f: ExpressionBiFunction, y: Expression): Boolean =
        (!y.isExact || y.references.nonEmpty) && finite(y) && (f != Product || nonzero(y))
      // NOTE an angle less itself is the zero angle, as in complementaryTermsEliminatorBiFunction.
      def identity(f: ExpressionBiFunction, y: Expression, e: Expression): Expression =
        if (f == Sum && y.evaluateAsIs.exists(_.isInstanceOf[Angle])) Literal(Angle.zero) else e
      x match {
        case BiFunction(a, UniFunction(b, g), f) if a == b && inverse(f).exists(_._1 == g) && holds(f, a) =>
          em.Match(identity(f, a, inverse(f).get._2))
        case BiFunction(UniFunction(b, g), a, f) if a == b && inverse(f).exists(_._1 == g) && holds(f, a) =>
          em.Match(identity(f, a, inverse(f).get._2))
        // NOTE w, what is left, is a strict subterm of x, so simplifying it here terminates.
        case BiFunction(BiFunction(w, a, f1), UniFunction(b, g), f) if f1 == f && a == b && inverse(f).exists(_._1 == g) && holds(f, a) =>
          em.Match(w.simplify)
        case BiFunction(BiFunction(a, w, f1), UniFunction(b, g), f) if f1 == f && a == b && inverse(f).exists(_._1 == g) && holds(f, a) =>
          em.Match(w.simplify)
        case _ =>
          em.Miss("simplifyComplementary: no complementary pair", x)
      }
  }

  /**
    * Phase 1 of the 6-phase simplification pipeline:
    * Simplify all operands before applying transformations.
    *
    * Recursively calls .simplify() on each operand of composite expressions,
    * ensuring bottom-up simplification where nested expressions are fully
    * simplified before outer operations are applied.
    *
    * @see docs/SimplificationPipeline.md for complete pipeline documentation
    */
  def simplifyOperands: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("Expression:simplifyOperands") {
    case c: CompositeExpression if c.leaveOperandsAsIs =>
      em.Miss("Expression:simplifyOperands: leaving operands as-is", c)
    case c: CompositeExpression =>
      c.operandsMatcher(c)

    case x =>
      em.Miss("simplifyOperands: not a Composite expression type", x)
  }

  /**
    * Phase 2 of the 6-phase simplification pipeline.
    * Attempts to simplify `CompositeExpression` instances by applying pattern-based rewrites that change expression structure.
    * This matcher targets expressions of type `CompositeExpression` and invokes the `structuralMatcher` method
    * to generate a simplified form of the expression based on its internal structure.
    *
    * @return an `AutoMatcher` for `Expression` that matches and simplifies composite expressions,
    *         or returns the input expression unchanged if no simplifications are applicable.
    */
  def simplifyStructural: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("Expression:simplifyStructural") {
    case c: CompositeExpression =>
      c.structuralMatcher(c)

    case x =>
      em.Miss("simplifyStructural: not a Composite expression type", x)
  }

  /**
    * Phase 3 of the 6-phase simplification pipeline:
    * attempts to simplify trivial cases within a `CompositeExpression`.
    * This method patterns matches on `CompositeExpression` instances and applies trivial simplifications
    * specific to such expressions.
    *
    * @return an instance of `em.AutoMatcher[Expression]` that identifies and simplifies trivial cases in composite expressions.
    */
  def simplifyIdentities: em.AutoMatcher[Expression] = em.Matcher[Expression, Expression]("Expression:simplifyIdentities") {
    case c: CompositeExpression =>
      c.identitiesMatcher(c)

    case x =>
      em.Miss("Expression.identitiesMatcher: not a Composite expression type", x)
  }

  /**
    * Phase 4 of the 6-phase simplification pipeline:
    * attempts to simplify expressions involving parity (odd/even functions) within binary
    * operations such as summation. If specific patterns matching the parity rules
    * are found, it produces a simplified result. Otherwise, no change is applied.
    *
    * @return An AutoMatcher that applies parity simplifications to expressions. Returns a
    *         simplified expression if a match is found, or a miss with a message
    *         indicating no simplification was possible for the provided expression.
    */
  def simplifyParity: em.AutoMatcher[Expression] =
    em.Matcher[Expression, Expression]("Expression:simplifyParity") {
      case BiFunction(UniFunction(x, f@Odd()), UniFunction(y, g@Odd()), Sum) if f == g && (x + y).references.isEmpty && (x + y).isZero =>
        em.Match(Zero)
      case BiFunction(UniFunction(x, f@Even()), UniFunction(y, g@Even()), Sum) if f == g && (x + y).references.isEmpty && (x + y).isZero =>
        em.Match(Two * UniFunction(x, f))

      case x =>
        em.Miss("simplifyParity: no parity simplification", x)
    }

  /**
    * Phase 5 of the 6-phase simplification pipeline:
    * attempts to simplify an `Expression` exactly based on specific rules for composite expressions.
    * If the expression is of type `CompositeExpression`, it applies the `simplifyExpand` method
    * specific to that type. For other expression types, it returns a miss, indicating that simplification
    * is not applicable for the given type.
    *
    * @return an `em.AutoMatcher[Expression]` that matches and simplifies exact cases for composite expressions
    *         or signals when simplification is not applicable to non-composite expressions.
    */
  def simplifyExpand: em.AutoMatcher[Expression] =
    em.Matcher[Expression, Expression]("Expression:simplifyExpand") {
      // Special cases that need simplification
      case UniFunction(Two, Ln) =>
        em.Match(L2) `flatMap` matchSimpler
      case UniFunction(x, Sinh) =>
        em.Match((E ∧ x - E ∧ (-x)) / Two) `flatMap` matchSimpler
      case UniFunction(x, Cosh) =>
        em.Match((E ∧ x + E ∧ (-x)) / Two) `flatMap` matchSimpler

      case BiFunction(IsEager(ComplexPolar(r, theta, n)), Two, Power)
        if n == 2 && theta.isZero =>
        em.Match(Literal(r.power(2)))

      // Delegate to composite types for their specific lazy simplifications
      case c: CompositeExpression =>
        c.simplifyLazy(c)

      case x =>
        em.Miss("simplifyExpand: cannot simplify exactly", x)
    }

  /**
    * Phase 6 of the 6-phase simplification pipeline:
    * attempts to simplify an expression by evaluating it if possible.
    * If the expression is a composite expression and can be evaluated,
    * the method returns a simplified version of the evaluated result.
    * If the expression cannot be evaluated or is already an atomic expression,
    * the simplification operation is skipped.
    * This is the last resort for simplification and is typically used when no other simplification is possible.
    *
    * @return An instance of `em.AutoMatcher[Expression]` that performs
    *         matching and optionally simplifies an expression by evaluating it.
    */
  def simplifyByEvaluation: em.AutoMatcher[Expression] =
    em.Matcher[Expression, Expression]("Expression:simplifyByEvaluation") {
      case BiFunction(ValueExpression(x: eager.Number, _), ValueExpression(q: Q, _), Power) if q.toRational.invert.isWhole =>
        val root = q.toRational.invert.toInt
        em.Match(Literal(InversePower(root, x))) `flatMap` matchSimpler
      //      case BiFunction(ValueExpression(q: Q, _), ValueExpression(RationalNumber.half, _), Power) =>
      //        em.Match(Root.squareRoot(q.toRational, 0)) // NOTE we arbitrarily choose the positive root
      case c: CompositeExpression if !c.shouldStaySymbolic =>
        c.evaluateAsIs match {
          case Some(f) =>
            em.MatchCheck(Expression(f))(c).map(_.simplify)
          case _ =>
            em.Miss("Expression.simplifyByEvaluation: cannot evaluate", c)
        }

      case e =>
        em.Miss("Expression.simplifyByEvaluation: cannot simplify", e)
    }

  /** Canonical ordering for Expressions, used to normalise commutative BiFunction operands.
    * Primary key: AtomicExpression < CompositeExpression.
    * Secondary key (atoms): by type rank (see atomRank).
    * Tertiary key (composites): by structural depth.
    */
  given Ordering[Expression] with
    def compare(x: Expression, y: Expression): Int = (x, y) match
      case (a: AtomicExpression, b: AtomicExpression) =>
        atomRank(a) - atomRank(b)
      case (_: AtomicExpression, _: CompositeExpression) =>
        -1
      case (_: CompositeExpression, _: AtomicExpression) =>
        1
      case (a: CompositeExpression, b: CompositeExpression) =>
        a.depth - b.depth
      case (a, b) =>
        a.compare(b) // This case should never occur

  private def atomRank(e: AtomicExpression): Int = e match
    case Noop(_) => 0
    case _: Literal => 1
    case _: ScalarConstant => 2
    case E => 3
    case I => 4
    case Infinity => 5
    case L2 => 6
    case LgE => 7
    case EulerMascheroni => 8
    case _: LinearRoot => 9
    case _: QuadraticRoot => 10
    case _: AbstractTranscendental => 11
    case _: External => 12

  /**
    * LatexRenderer for Expression - delegates to specific implementations.
    */
  given LatexRenderer[Expression] = LatexRenderer.instance {
    case lit: ValueExpression => summon[LatexRenderer[ValueExpression]].toLatex(lit)
    // NOTE a composite with a cell reference is written as its formula, not as the value it has now (#1037).
    // NOTE a value that is still quadratic once normalized is written as its formula, as written: 𝛗² is \varphi^{2},
    // not 1.5 + \sqrt{1.25}, which is what it became when 𝛗² was first evaluated exactly (#1069). φ + ψ is still 1.
    case comp: CompositeExpression if comp.isEager && comp.references.isEmpty =>
      def formula(x: Expression): String = x match {
        case uni: UniFunction => summon[LatexRenderer[UniFunction]].toLatex(uni)
        case bi: BiFunction => summon[LatexRenderer[BiFunction]].toLatex(bi)
        // TODO add Aggregate (#435)
        case a: Aggregate => throw ExpressionException(s"LatexRenderer[Expression] for not yet implemented for Aggregate: $a")
      }
      comp.evaluateAsIs.map(_.normalize) match {
        case Some(_: eager.QuadraticSolution) => formula(comp)
        case Some(e) => summon[LatexRenderer[Eager]].toLatex(e)
        case None => formula(comp.simplify)
      }
    // NOTE a composite that is not eager -- pi plus e, say -- fell through to `render` below and
    // was written as plain text, "(𝛑 + e)" (#766).
    case uni: UniFunction => summon[LatexRenderer[UniFunction]].toLatex(uni)
    case bi: BiFunction => summon[LatexRenderer[BiFunction]].toLatex(bi)
    // NOTE these render with their Unicode names otherwise, which LaTeX would set as text (#766).
    case Root.phi => LatexRenderer.latexPhi
    case Root.psi => LatexRenderer.latexPsi
    case EulerMascheroni => LatexRenderer.latexGamma
    // NOTE any other root is written as its solution is: lazymath"\sqrt{2}" simplifies to a
    // QuadraticRoot, which fell through to render and gave "√2", which is not LaTeX (#906).
    case r: AbstractRoot => summon[LatexRenderer[Eager]].toLatex(r.solution)
    // NOTE a cell reference is a name, set upright (#1037).
    case x: External => LatexRenderer.latexReference(x.render)
    // Add any other Expression subtypes
    case other => other.render
  }
}


/**
  * A custom exception that represents errors related to expressions.
  *
  * @param str The error message providing details about the expression error.
  */
case class ExpressionException(str: String, x: Throwable = null) extends Exception(str, x)
