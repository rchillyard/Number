/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra
import com.phasmidsoftware.number.algebra.core.Context.{AnyLog, AnyRoot, AnyScalar}
import com.phasmidsoftware.number.algebra.core.{AnyContext, ImpossibleContext, RestrictedContext, *}
import com.phasmidsoftware.number.algebra.eager.{CanPower, CanAdd, CanMultiply, Scalable}
import com.phasmidsoftware.number.algebra.eager
import com.phasmidsoftware.number.algebra.eager.Functional.logger
import com.phasmidsoftware.number.algebra.eager.{Algebraic, Angle, Eager, ExactComplex, RationalNumber, Solution}
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.numerical.{RealField, *}
import com.phasmidsoftware.number.core.{inner, numerical}
import com.phasmidsoftware.number.expression.expr.ExpressionFunction.{lift1, lift2}
import org.slf4j.{Logger, LoggerFactory}

import scala.util.Try

/**
  * Represents a named, generic computation or transformation from an input of type `P`
  * to an output value of type `Valuable`. The `ExpressionFunction` trait defines
  * an abstract function by extending the `(P => Valuable)` function type. It can be
  * used to model mathematical or computational expressions with a specific name.
  * It is the super-type of `ExpressionMonoFunction` and `ExpressionBiFunction`.
  *
  * @tparam P the type of the input parameter to the function
  */
sealed trait ExpressionFunction[P] extends (P => Valuable) {
  /**
    * Returns the name of the expression function.
    *
    * @return a string representing the name of the function
    */
  def name: String

  /**
    * Applies the function exactly to the given input of type `P`, returning an
    * `Option` of type `Valuable` if the application is successful.
    *
    * If defined, the output is guaranteed to be exact.
    *
    * @param p the input parameter of type `P` to which the function is applied
    * @return an `Option` containing a `Valuable` result if the function executes successfully,
    *         or `None` if the operation cannot produce a valid result
    */
  def applyExact(p: P): Option[Eager]
}

/**
  * Object containing utility methods for working with functions in the context of
  * mathematical or computational expressions. The `ExpressionFunction` object provides
  * helpers to lift operations between `Field` types to operations between `Valuable` types.
  */
object ExpressionFunction {
  /**
    * Lifts a function from `Field => Field` to a function that maps
    * `Valuable => Valuable`. The function transforms an input `Valuable` into
    * another `Valuable` by applying the provided `Field => Field` function, handling
    * various types of `Valuable` instances through pattern matching.
    *
    * NOTE this may be temporary, since we should be able to use the `Valuable` without resorting to the old `Field` type.
    *
    * @param f a function that maps a `Field` to a transformed `Field`, which will be
    *          used to derive the resulting `Valuable` from the input.
    *
    * @return a function that takes a `Valuable` as input and returns a transformed
    *         `Valuable` after applying the underlying `Field => Field` transformation.
    */
  def lift1(f: Field => Field): Eager => Eager = {
    v => Eager(f(v.toField))
  }

  def lift2(f: (Field, Field) => Field): (Eager, Eager) => Eager = {
    (v1, v2) => Eager(f(v1.toField, v2.toField))
  }

  val logger: Logger = LoggerFactory.getLogger(getClass)
}

/**
  * Represents the parity of a number.
  *
  * Parity can either be:
  * - `Odd`: Indicates the given `ExpressionMonoFunction` is odd.
  * - `Even`: Indicates the given `ExpressionMonoFunction` is even.
  * - `Neither`: Indicates the given `ExpressionMonoFunction` does not have a defined parity,
  *   such as in the case of certain non-integral or undefined inputs.
  */
enum Parity {
  case Odd, Even, Neither
}

/**
  * An extractor object for identifying whether a given `ExpressionMonoFunction`
  * has an odd parity. This is determined by evaluating the `parity` property of
  * the provided function and checking if it is `Parity.Odd`.
  */
object Odd {
  def unapply(f: ExpressionMonoFunction): Boolean = f.parity == Parity.Odd
}

/**
  * An extractor object used to identify whether a given `ExpressionMonoFunction`
  * has a parity of `Parity.Even`.
  *
  * This is useful in scenarios where the specific parity attribute of an
  * `ExpressionMonoFunction` needs to be matched or validated.
  *
  * The `unapply` method returns `true` if the `parity` field of the provided
  * `ExpressionMonoFunction` is equal to `Parity.Even`; otherwise, it returns `false`.
  */
object Even {
  def unapply(f: ExpressionMonoFunction): Boolean = f.parity == Parity.Even
}

/**
  * A lazy monadic expression function.
  *
  * NOTE exactness is not a property of the function: it is decided per evaluation, from the
  * arguments, as Product does with its `x.isExact && y.isExact` guard (#436, #852).
  *
  * TODO implement also for other Valuables than Numbers. (#437)
  *
  * @param f    the function Number => Number.
  * @param name the name of this function.
  */
sealed abstract class ExpressionMonoFunction(val name: String, val f: Eager => Eager, val parity: Parity) extends ExpressionFunction[Eager] {

  /**
    * Specifies the context in which the parameter of the function `f` must be evaluated.
    *
    * @param context the `Context` in which this `ExpressionMonoFunction` must be evaluated.
    * @return the `Context` to be used when evaluating the parameter.
    */
  def paramContext(context: Context): Context

  /**
    * Determines whether this function and `g` are complementary, that is, applying one after the
    * other is the identity: exponential and logarithm, or either of negation and reciprocal twice.
    *
    * NOTE this was `ExpressionMatchers.complementaryMonadic` until 1.14.0 (#397).
    *
    * @param g the other function.
    * @return true if the functions are complementary, otherwise false.
    */
  def isComplementary(g: ExpressionMonoFunction): Boolean = (this, g) match {
    case (Exp, Ln) | (Ln, Exp) => true
    case (Negate, Negate) => true
    case (Reciprocal, Reciprocal) => true
    case _ => false
  }

  /**
    * Evaluates the given `Expression` in the specified `Context` and attempts to derive an `Eager` result.
    * This method relies on the `Expression` being evaluated as-is and applies this function's
    * exact logic if applicable.
    *
    * @param a       the `Expression` to be evaluated.
    * @param context the `Context` within which the evaluation is performed.
    * @return an `Option[Eager]` containing the result of the evaluation if successful, or `None` otherwise.
    */
  def evaluate(a: Expression)(context: Context): Option[Eager] =
    context.qualifyingEagerValue(a.evaluateAsIs flatMap applyExact)

  /**
    * Attempts to evaluate the given `Valuable` exactly using this `ExpressionMonoFunction`.
    * If the operation can be performed exactly, it returns the resulting `Valuable` wrapped
    * in an `Option`. If the operation cannot be performed exactly, it returns `None`.
    *
    * @param x the input parameter of type `Valuable` to be evaluated.
    * @return an `Option` containing the exact result as a `Valuable` if the evaluation succeeds, or `None` if it does not.
    */
  def applyExact(x: Eager): Option[Eager]

  /**
    * Applies the mathematical operation encapsulated by this `ExpressionMonoFunction` to the given complex number.
    * The operation is determined based on the specific subtype or case of this function instance.
    *
    * @param z the input complex number of type `algebra.eager.Complex` to which the operation will be applied
    * @return an `Option[Eager]` containing the result of applying the operation as an `Eager` instance,
    *         or `None` if the operation is not supported for this function instance
    */
  def applyComplex(z: algebra.eager.Complex): Option[Eager] = {
    val result: Field = this match {
      case Sine => z.complex.sin
      case Cosine => z.complex.cos
      case Sinh => z.complex.sinh
      case Cosh => z.complex.cosh
      case Exp => z.complex.exp
      case Negate => -z.toField
      case Reciprocal => z.toField.invert
      case Ln => z.complex.ln
      case _ => return None
    }
    Some(Eager(result))
  }
  
  /**
    * Evaluate this function on Valuable x.
    *
    * @param x the parameter to the function.
    * @return the result of f(x).
    */
  def apply(x: Eager): Eager =
    if (x.isExact)
      applyExact(x).getOrElse(f(x))
    else
      f(x)

  /**
    * Generate helpful debugging information about this ExpressionMonoFunction.
    *
    * @return a String.
    */
  override def toString: String = name
}

/**
  * The companion object for the ExpressionMonoFunction class.
  * Provides utility methods for working with ExpressionMonoFunction instances.
  */
object ExpressionMonoFunction {
  /**
    * Extractor method for `ExpressionMonoFunction`, enabling pattern matching.
    *
    * @param arg the `ExpressionMonoFunction` instance from which components are extracted.
    * @return an `Option` containing a tuple of the function `Number => Number` and the name `String` of the `ExpressionMonoFunction`, or `None` if the input is null.
    */
  def unapply(arg: ExpressionMonoFunction): Option[(String, Eager => Eager)] =
    Some(arg.name, arg.f)
}

/**
  * Represents a binary function used in expression evaluation. This abstraction encapsulates
  * the logic for applying a binary operation to two `Eager` objects while supporting features such as
  * commutativity and optional identity elements. Whether a result is exact is decided per
  * evaluation, from the arguments, not by the function (#852).
  *
  * @param name           the unique name identifying the binary function.
  * @param f              the underlying binary function to be applied to the `Eager` inputs.
  * @param maybeIdentityL an optional identity element for the left-hand operand; if defined, evaluation recognizes
  *                       and simplifies the operation when this value is encountered.
  *
  * @param maybeIdentityR an optional identity element for the right-hand operand; if defined, evaluation recognizes
  *                       and simplifies the operation when this value is encountered.
  */
sealed abstract class ExpressionBiFunction(
                                            val name: String,
                                            val f: (Eager, Eager) => Eager,
                                            val maybeIdentityL: Option[Eager],
                                            val maybeIdentityR: Option[Eager]
                                          ) extends ExpressionFunction[(Eager, Eager)] {

  /**
    * Indicates whether the binary operation represented by this instance commutes,
    * meaning the result remains unchanged for arbitrary swapping of inputs.
    * This is determined based on the absence of a right-hand identity (`maybeIdentityR`).
    */
  lazy val commutes: Boolean = maybeIdentityL.isDefined && maybeIdentityR.isEmpty

  /**
    * Evaluates `x` and `y` with this function and gives the result if it is this function's identity:
    * a zero for `Sum`, or a unit for `Product` (although, in practice, we shortcut that logic a little).
    *
    * NOTE this was `ExpressionMatchers.complementaryExpressions` until 1.14.0 (#397).
    *
    * @param x the first operand.
    * @param y the second operand.
    * @return an `Option[Expression]` containing the identity if `x` and `y` are complementary, otherwise `None`.
    */
  def complementaryResult(x: Expression, y: Expression): Option[Expression] =
    evaluate(x, y)(AnyContext) match {
      case Some(z: eager.Structure) if z.isZero && this == Sum =>
        Some(Literal(z))
      case Some(z: eager.Number) if z.isUnity && this == Product =>
        Some(Literal(z))
      case _ =>
        None
    }

  /**
    * Determines whether the expression `z` is an identity element for this function: whether it
    * evaluates, as it is, to the left identity. A `Functional` is compared by its number (#434).
    * CONSIDER comparing with maybeIdentityR if this is not true (#399).
    *
    * @param z the expression to be evaluated as a potential identity element.
    * @return true if `z` is an identity element for this function, false otherwise.
    */
  def isIdentity(z: Expression): Boolean = {
    import cats.syntax.eq.*
    val functionalAndNumber = new CommutativeTypes[eager.Functional, eager.Number]
    def equivalent(a: Eager, b: Eager): Boolean = (a, b) match {
      case functionalAndNumber(x, y) =>
        x.number === y
      case _ =>
        a === b
    }
    (for {
      a <- z.evaluateAsIs
      b <- maybeIdentityL
    } yield equivalent(a, b)).getOrElse(false)
  }

  /**
    * Evaluate this function on x.
    *
    * @param a the first parameter to the function.
    * @param b the second parameter to the function.
    * @return the result of f(x).
    */
  def apply(a: Eager, b: Eager): Eager =
    f(a, b).normalize

  /**
    * Alternative apply method which satisfies the type declaration.
    * Applies the binary function `f` to the given tuple of `Eager` elements.
    *
    * @param ff a tuple containing two `Eager` elements, representing the inputs to the binary function.
    * @return a `Eager` that is the result of applying the binary function to the input tuple.
    */
  def apply(ff: (Eager, Eager)): Eager =
    f.tupled(ff).normalize

  /**
    * Defines the `Context` appropriate for evaluating the left-hand parameter of this function.
    *
    * @param context the `Context` typically based on the context for the evaluation of the whole function.
    * @return the left-hand `Context` of the binary function.
    */
  def leftContext(context: Context): Context

  /**
    * Defines the `Context` appropriate for evaluating the right-hand parameter of this function
    * based on the provided `Representation`.
    *
    * NOTE until 1.15.0 the parameter lists were the other way round; the overall context comes first
    * now, so that `rightContext(context)` is the function from the left-hand value's representation to
    * the right-hand context (#450).
    *
    * @param context the overall `Context`, the one passed to `leftContext`.
    * @param rep the `Representation` of the evaluated left-hand parameter.
    * @return the updated right-hand `Context` for use in further evaluations.
    */
  def rightContext(context: Context)(rep: Representation): Context

  /**
    * Applies the function exactly to the given input of type `P`, returning an
    * `Option` of type `Valuable` if the application is successful.
    *
    * If defined, the output is guaranteed to be exact.
    *
    * @param p the input parameter of type `P` to which the function is applied
    * @return an `Option` containing a `Valuable` result if the function executes successfully,
    *         or `None` if the operation cannot produce a valid result
    */
  def applyExact(p: (Eager, Eager)): Option[Eager] = p match {
    case (a, b) =>
      applyExact(a, b)
  }

  /**
    * Applies a binary operation to the provided `Valuable` elements `a` and `b`, with stricter evaluation rules,
    * and returns an optional result.
    * The evaluation succeeds only if the operation satisfies specific conditions
    * (e.g., exact representations or mathematical constraints).
    *
    * @param a the first operand, a `Valuable` instance.
    * @param b the second operand, a `Valuable` instance.
    * @return an `Option[Valuable]` containing the result of the operation if it can be computed exactly,
    *         or `None` if the operation fails to meet exactness requirements.
    */
  def applyExact(a: Eager, b: Eager): Option[Eager]

  /**
    * Evaluates two expressions `x` and `y` in a given context and determines the resulting `Valuable` based on specific identity and evaluation rules.
    * Trivial identities are recognized and evaluated appropriately.
    *
    * @param a       the first expression to be evaluated.
    * @param b       the second expression to be evaluated.
    * @param context the evaluation context providing the necessary environment for resolving expressions.
    * @return an `Option[Valuable]` containing the result of the evaluation if successful, or `None` if evaluation fails.
    */
  def evaluate(a: Expression, b: Expression)(context: Context): Option[Eager] = {
    val cLeft = leftContext(context)
    val cRightFor = rightContext(context) // NOTE the right-hand context, given the left-hand value's representation (#450)
    val eo = for {
      x <- a.evaluate(cLeft)
      cRight <- x.maybeRep(cLeft).map(cRightFor)
      y <- b.evaluate(cRight)
      z <- applyExact((x, y))
    } yield z
    context.qualifyingEagerValue(eo)
  }

  /**
    * Evaluates two expressions as-is (without any simplification or conversion) and applies the function `f`
    * to the results if both evaluations are successful.
    *
    * @param x the first expression to be evaluated.
    * @param y the second expression to be evaluated.
    * @return an `Option[Valuable]` containing the result of applying the binary function to the
    *         evaluated results of `x` and `y`, or `None` if either evaluation fails.
    */
  def evaluateAsIs(x: Expression, y: Expression): Option[Eager] =
    for a <- x.evaluateAsIs; b <- y.evaluateAsIs yield f(a, b)
  
  /**
    * Generate helpful debugging information about this ExpressionMonoFunction.
    *
    * @return a String.
    */
  override def toString: String = name
}

/**
  * The `Commutes` object provides a mechanism to extract instances of `ExpressionBiFunction`
  * that exhibit the property of commutativity. A binary function is considered commutative if
  * the order of operands does not affect the result of the operation.
  */
object Commutes {
  def unapply(f: ExpressionBiFunction): Option[ExpressionBiFunction] =
    if f.commutes then Some(f) else None
}

/**
  * Represents an arctangent operation as a binary function.
  * Calculates the angle (in radians) whose tangent is the quotient of the two provided Valuables.
  * If either input is not a real number, the result will be `NaN` encapsulated in a `RealField`.
  *
  * - Operates on two `Valuable` values as the input.
  * - Uses the `atan` function to compute the angle between the two numbers.
  * - Returns a `RealField` result if both inputs can be interpreted as numbers; otherwise, returns `RealField(Number.NaN)`.
  *
  * Constraints:
  * - This operation is not commutative.
  * - May yield inexact results if the inputs are not exact.
  */
case object Atan extends ExpressionBiFunction(Notation.sAtan, ExpressionFunction.lift2(RealField.atan), None, None) {
  /**
    * Identifies and retrieves a restricted evaluation context suitable for left-hand operations.
    *
    * This method reduces the input `Context` by applying constraints, resulting in a
    * new `RestrictedContext` based on predefined evaluation criteria.
    *
    * @param context the input evaluation `Context` that defines the left-hand context for the operation.
    * @return a `RestrictedContext(PureNumber)` object that represents the constrained left-hand evaluation context.
    */
  def leftContext(context: Context): Context =
    RestrictedContext(PureNumber) `or` AnyRoot

  /**
    * Retrieves the right-hand evaluation context associated with this function.
    *
    * @param context the input evaluation `Context` that specifies the right-hand context for the operation.
    * @return the same `Context` object passed as input, representing the right-hand evaluation context.
    */
  def rightContext(context: Context)(rep: Representation): Context =
    RestrictedContext(PureNumber) `or` AnyRoot

  /**
    * Applies a binary operation to the provided `Valuable` elements `a` and `b`, with stricter evaluation rules,
    * and returns an optional result.
    * The evaluation succeeds only if the operation satisfies specific conditions
    * (e.g., exact representations or mathematical constraints).
    *
    * TODO there are many cases which are unimplemented and will fail. (#441)
    * For example, other angles based pi/3.
    *
    * @param a the first operand, a `Valuable` instance.
    * @param b the second operand, a `Valuable` instance.
    * @return an `Option[Valuable]` containing the result of the operation if it can be computed exactly,
    *         or `None` if the operation fails to meet exactness requirements.
    */
  def applyExact(a: Eager, b: Eager): Option[Eager] =
    (a, b) match {
      case (x: eager.Scalar, Eager.zero) if x.signum > 0 =>
        Some(Angle.zero)
      case (x: eager.Scalar, Eager.zero) if x.signum < 0 =>
        Some(Angle.pi)
      case (Eager.one, Eager.one) =>
        Some(Angle.piBy4)
      case (Eager.one, Eager.root3) =>
        Some(Angle.piBy3)
      case (Eager.zero, Eager.one) =>
        Some(Angle.piBy2)
      // NOTE a case matching a pair of core RealFields was here, marked as never called. It could
      // not be: a and b are Eager, and no RealField is an Eager, so it was removed (#442).
      case _ =>
        None
    }
}

/**
  * The `Log` object represents a mathematical logarithmic operation as a binary function.
  * It extends the `ExpressionBiFunction`, enabling evaluation of logarithmic expressions
  * with specific constraints and rules for exactness.
  *
  * Thus the value is `log` to the base `b` of `a`, where `a` and `b` are the expressions in the `BiFunction`.
  *
  * This class supports restricted evaluation contexts and provides mechanisms
  * for exact computation or fallback to default behavior when exact evaluation is not possible.
  */
case object Log extends ExpressionBiFunction(Notation.sLog, lift2(RealField.log), None, None) {
  /**
    * Identifies and retrieves a restricted evaluation context suitable for left-hand operations.
    *
    * This method reduces the input `Context` by applying constraints, resulting in a
    * new `RestrictedContext` based on predefined evaluation criteria.
    *
    * @param context the input evaluation `Context` that defines the left-hand context for the operation.
    * @return a `RestrictedContext(PureNumber)` object that represents the constrained left-hand evaluation context.
    */
  def leftContext(context: Context): Context =
    RestrictedContext(PureNumber) `or` AnyRoot

  /**
    * Retrieves the right-hand evaluation context associated with this function.
    *
    * @param context the input evaluation `Context` that specifies the right-hand context for the operation.
    * @return the same `Context` object passed as input, representing the right-hand evaluation context.
    */
  def rightContext(context: Context)(rep: Representation): Context =
    RestrictedContext(PureNumber)

  /**
    * Applies a binary operation to the provided `Valuable` elements `a` and `b`, with stricter evaluation rules,
    * and returns an optional result.
    * The evaluation succeeds only if the operation satisfies specific conditions
    * (e.g., exact representations or mathematical constraints).
    *
    * @param a the Valuable whose log we required, a `Valuable` instance.
    * @param b the base, a `Valuable` instance.
    * @return an `Option[Valuable]` containing the result of the operation if it can be computed exactly,
    *         or `None` if the operation fails to meet exactness requirements.
    */
  def applyExact(a: Eager, b: Eager): Option[Eager] =
    (a, b) match {
      // NOTE until #956 this refused any base not above one, so the log of 8 to the base ½ fell back
      // to an approximation, Real(-3), rather than the exact WholeNumber(-3). A base in (0, 1) is valid (#935).
      case (_, base: eager.Number) if base.signum <= 0 || base == eager.Number.one =>
        None // NOTE simplification has already made such a log a Noop that says why (#443)
      case (Eager.one, _) =>
        Some(Eager.zero)
      case (RealField(x@FuzzyNumber(_, Log2, None)), Eager.two) =>
        Some(Eager(RealField(x.make(PureNumber))))
      case (RealField(x@FuzzyNumber(_, Log10, None)), Eager.ten) =>
        Some(Eager(RealField(x.make(PureNumber))))
      case (RealField(x@FuzzyNumber(_, NatLog, None)), Eager.e) => // ASIDE not strictly necessary as this will be handled by the default case
        Some(Eager(RealField(x.make(PureNumber))))
      case (RealField(x@FuzzyNumber(_, Euler, None)), Eager.e) =>
        Some(Eager(ComplexPolar(numerical.FuzzyNumber.one, x.make(Radian).simplify)))
      case _ if a == b =>
        Some(Eager.one)
      case _ =>
        Some(f(a, b).normalize)
    }
}

/**
  * Represents the natural logarithmic function as an ExpressionMonoFunction.
  *
  * Renaming this function as Ln (logarithmus naturalis).
  *
  * This object provides functionality to compute the natural logarithm (ln) of a given Number.
  * The underlying implementation utilizes the `log` method of the Number type.
  */
case object Ln extends ExpressionMonoFunction(Notation.sLn, lift1(x => x.ln), Parity.Neither) {
  /**
    * Regardless of the value of `context`, the required `Context` for the parameter is `PureNumber`.
    *
    * @param context the initial `Context` to be modified or restricted.
    * @return a new `Context` object, which is a restricted version of the provided `context`.
    */
  def paramContext(context: Context): Context =
    AnyScalar `or` AnyLog // CONSIDER should we be allowing Log2 and Log10? (#444)

  /**
    * Applies an exact mapping transformation on the given `Valuable`.
    * The method matches the input `Valuable` to predefined constants
    * and returns the corresponding result wrapped in an `Option`.
    *
    * @param x the input `Valuable` to be evaluated.
    * @return an `Option` containing the resulting `Valuable` if the input matches a predefined constant;
    *         otherwise, `None`.
    */
  def applyExact(x: Eager): Option[Eager] = x match {
    case Eager.e =>
      Some(Eager.one)
    case Eager.one =>
      Some(Eager.zero)
    case Eager.zero =>
      Some(Eager.negInfinity)
    case Eager.infinity =>
      Some(x)
    case Eager.minusOne =>
      Some(Eager(-ComplexPolar(numerical.FuzzyNumber.pi, numerical.FuzzyNumber.piBy2)))
    // NOTE ln of e to an exact power is that power (#906). Since exp(2) became the exact e², ln(exp(2)) reaches
    // here as ln(e²) rather than cancelling as ln(exp(x)).
    case x: eager.NaturalExponential if x.isExact =>
      x.exponent match {
        case q: (eager.WholeNumber | RationalNumber) => Some(q)
        case _ => None
      }
    case _ =>
      None
  }
}

/**
  * Represents a mathematical exponential function, exp(x), where e is the base of natural logarithms.
  * This case object extends ExpressionMonoFunction and applies the exp operation on a given number.
  * It defines the exponential operation for transformation or evaluation within expressions.
  */
case object Exp extends ExpressionMonoFunction(Notation.sExp, lift1(x => x.exp), Parity.Neither) {
  /**
    * Ignores the provided `context` and returns `AnyScalar`.
    *
    * @param context ignored.
    * @return a new or modified `Context` after applying the associated operation
    */
  def paramContext(context: Context): Context =
    AnyScalar

  /**
    * Computes the result of applying the exponential function to a specific `Valuable` value.
    * This method provides predefined results for certain input cases:
    * - Negative infinity maps to zero.
    * - Zero maps to one.
    * - One maps to the mathematical constant `e`.
    * - For all other inputs, no result is computed.
    *
    * @param x the input `Valuable` value on which the exact exponential operation is applied.
    * @return `Some(Valuable)` if the input matches a predefined case, or `None` otherwise.
    */
  def applyExact(x: Eager): Option[Eager] = x match {
    case Eager.negInfinity =>
      Some(Eager.zero)
    case Eager.zero =>
      Some(Eager.one)
    case Eager.one =>
      Some(Eager.e)
    case Eager.i =>
      Some(algebra.eager.Complex(ComplexCartesian(numerical.FuzzyNumber.one.cos, numerical.FuzzyNumber.one.sin)))
    // NOTE e to an exact rational power is exact, as core keeps it (#906): exp(2) is e², not 7.38905609893065≈.
    case q: (eager.WholeNumber | RationalNumber) if q.isExact =>
      Some(eager.NaturalExponential(q))
    case _ =>
      None
  }
}

/**
  * Negate is a specific implementation of the ExpressionMonoFunction that changes the sign of a numeric value.
  *
  * This object represents the mathematical negation operation ("-") applied to a numeric input.
  * It uses the `negate` method, which evaluates the negation of a given Number while handling specific cases
  * like imaginary numbers and converting non-pure representations to PureNumber form as necessary.
  *
  * The function is exact and operates lazily.
  */
case object Negate extends ExpressionMonoFunction("-", lift1(x => -x), Parity.Odd) {
  /**
    * Ignores the specified `context` and returns `AnyScalar`.
    *
    * @param context ignored.
    * @return a `Context` object derived from or related to the provided `context`.
    */
  def paramContext(context: Context): Context = AnyScalar

  /**
    * Applies an exact mathematical operation to negate certain types of exact numeric Valuables.
    * This method specifically handles cases where the input is a `RealField` containing an `ExactNumber`
    * with either a `PureNumber` or `Radian` representation.
    *
    * @param x the input Valuable to which the exact operation is applied.
    *          Only Valuables matching predefined patterns are processed; others return `None`.
    *
    * @return an `Option[Valuable]` containing the negated `Valuable` if the input matches the expected pattern,
    *         otherwise `None`.
    */
  def applyExact(x: Eager): Option[Eager] = x match {
    // NOTE an exact value that is not real negates exactly: -(1 + i√3) is -1 - i√3, where core made it fuzzy (#1089).
    case ExactComplex.NotReal(c) =>
      Some(c.negate.normalize)
    case Eager(RealField(FuzzyNumber(v, f@PureNumber, None))) =>
      Some(Eager(RealField(FuzzyNumber(Value.negate(v), f, None))))
    case Eager(RealField(FuzzyNumber(v, f@Radian, None))) =>
      Some(Eager(RealField(FuzzyNumber(Value.negate(v), f, None))))
    // NOTE an exact real quadratic value negates exactly: -(2 - √5) is -2 + √5 (#1069).
    case s: eager.QuadraticSolution if s.isExact && !s.imaginary =>
      Try(s.negate).toOption
    case _ =>
      None
  }
}

/**
  * `Reciprocal` is an `ExpressionMonoFunction` representing the mathematical reciprocal operation.
  * The function takes a numeric input `x` and computes `1 / x`.
  * It is identified by the name "rec".
  * CONSIDER eliminating this and forcing any reciprocal to be power of negative one. (#445)
  *
  * The operation is performed lazily and adheres to the behavior defined in its parent class.
  */
case object Reciprocal extends ExpressionMonoFunction(Notation.sReciprocal, lift1(x => x.invert), Parity.Odd) {
  /**
    * Attempts to compute the reciprocal (exact inverse) of the given `Valuable`.
    * For specific cases of `RealField` representations, such as `ExactNumber` with pure, logarithmic, or root representations,
    * the method determines the inverse or applies negation as appropriate.
    * Complex or unsupported `Valuable` cases are ignored, and `None` is returned.
    *
    * @param x the input `Valuable` to which the exact reciprocal operation should be applied.
    * @return an `Option[Valuable]` containing the exact reciprocal if it can be computed, otherwise `None`.
    */
  def applyExact(x: Eager): Option[Eager] = x match {
    // NOTE an exact value that is not real has an exact reciprocal, its conjugate over its norm: 1/(1 + i) is ½ - ½i (#1089).
    case ExactComplex.NotReal(c) =>
      c.reciprocal.map(_.normalize)
    case Eager(RealField(FuzzyNumber(v, f@PureNumber, None))) =>
      Value.inverse(v).map(x =>
        // NOTE: experimental code. If it works well, we could use it elsewhere. {
        val real: RealField = Constants.pureConstants.getOrElse(x,
          RealField(FuzzyNumber(x, f, None)))
        Eager(real)
      )
    case Eager(RealField(FuzzyNumber(v, f@inner.Logarithmic(_), None))) =>
      Some(Eager(RealField(FuzzyNumber(Value.negate(v), f, None))))
    case Eager(RealField(FuzzyNumber(v, f@inner.NthRoot(_), None))) =>
      Value.inverse(v).map(x =>
        Eager(RealField(FuzzyNumber(x, f, None))))
    // NOTE the reciprocal of a root of a positive rational is the root of its reciprocal: 1/√5 is √⅕ (#1069).
    case ip: eager.InversePower if ip.isExact && ip.number.signum > 0 =>
      Try(eager.InversePower(ip.n, eager.Number.one / ip.number)).toOption
    // NOTE a quadratic value's reciprocal is its conjugate over its norm: 1/𝛗 is 𝛗 - 1. Written out, a rule on
    // the constant gives that; through a cell reference only this case does (#1091).
    case q: eager.QuadraticSolution =>
      q.reciprocal
    case _ =>
      None
  }

  /**
    * Ignores the provided context and returns contexts that can be exactly inverted.
    *
    * @param context ignored.
    * @return a new context resulting from the combination of the `RestrictedContext` defined with `PureNumber`
    *         and the `AnyLog` condition using the logical "or" operation.
    */
  def paramContext(context: Context): Context =
    RestrictedContext(PureNumber) `or` AnyLog `or` AnyRoot
}

/**
  * Represents a sum operation as a binary function that adds two `Valuable` values.
  *
  * This object extends `ExpressionBiFunction` by defining its operation as addition (`add`)
  * with the corresponding symbol "+".
  */
case object Sum extends ExpressionBiFunction("+", lift2((x, y) => x + y), Some(eager.Number.zero), maybeIdentityR = None) {
  /**
    * Defines the `Context` appropriate for evaluating the left-hand parameter of this function.
    *
    * @param context the `Context` typically based on the context for the evaluation of the whole function.
    * @return the left-hand `Context` of the binary function.
    */
  def leftContext(context: Context): Context =
    context

  /**
    * Retrieves the right-hand evaluation `Context` appropriate for this function.
    *
    * @param context the `Context` typically based on the value of the left-hand parameter.
    * @return the right-hand `Context` of the binary function.
    */
  def rightContext(context: Context)(rep: Representation): Context =
    RestrictedContext(rep)

  /**
    * Evaluates a sum, as any function is evaluated, or, where that fails, as a rational plus a
    * square root, the exact quadratic value that `1 + sqrt(3)` simplifies to.
    *
    * NOTE the right operand is evaluated in the left operand's representation, which keeps a sum of
    * values that cannot be added exactly from being added. A rational and a square root can be: they
    * make a `QuadraticSolution`, which `applyExact` already builds. But √3 is not a pure number, nor
    * 1 a square root, so the pair was refused before `applyExact` was reached. So were two quadratic
    * values, which have no single representation: 𝛗^3 - 𝛙^3 under a product was approximated (#1069).
    *
    * @param a       the first expression.
    * @param b       the second expression.
    * @param context the context of the sum.
    * @return the sum, if it can be evaluated exactly in `context`.
    */
  // NOTE this fallback was for a sum with a cell reference only (#1053), because evaluating a written-out
  // 1 + √3 first pre-empted the Root forms that made (√3 + 1)·(√3 - 1) simplify to 2. Since #1069 a product of
  // two quadratic values is exact too, so it applies to every sum: whether an operand is a reference is not
  // something evaluation should ask.
  override def evaluate(a: Expression, b: Expression)(context: Context): Option[Eager] =
    super.evaluate(a, b)(context) orElse {
      // A rational, or an exact quadratic value, with a square root of a rational as one.
      def quadratic(x: Eager): Option[Eager] = x match {
        case q: (eager.WholeNumber | RationalNumber) => Some(q)
        case s: eager.QuadraticSolution if s.isExact => Some(s)
        case ip@eager.InversePower(2, _: (eager.WholeNumber | RationalNumber)) =>
          Some(eager.QuadraticSolution(eager.WholeNumber(0), ip, 1)())
        case _ => None
      }
      // NOTE -√3 has no exact value as an `InversePower`, so a negation is looked through, and its
      // operand's quadratic value negated: 1 - A4 is 1 + (0 - √3).
      def quadraticOf(e: Expression): Option[Eager] = e match {
        case UniFunction(y, Negate) =>
          quadraticOf(y) flatMap {
            case s: eager.QuadraticSolution => Some(s.negate)
            case w: eager.WholeNumber => Some(w.negate)
            case r: RationalNumber => Some(r.negate)
            case _ => None
          }
        case _ =>
          e.evaluate(AnyContext).flatMap(quadratic)
      }
      val eo = for {
        x <- quadraticOf(a)
        y <- quadraticOf(b)
        if x.isInstanceOf[eager.QuadraticSolution] || y.isInstanceOf[eager.QuadraticSolution]
        z <- applyExact(x, y)
      } yield z.normalize // NOTE so that (1 + √3) + (0 - √3) is 1, not 1 + 0·√3
      context.qualifyingEagerValue(eo)
    } orElse {
      // NOTE an exact operand that is not real, evaluated as it is, as in 1 + i√3 (#1089).
      val eo = for {
        x <- a.evaluate(AnyContext)
        y <- b.evaluate(AnyContext)
        case ExactComplex.Operands(p, q) <- Some((x, y))
        z <- p.plus(q)
      } yield z.normalize
      context.qualifyingEagerValue(eo)
    }

  /**
    * Applies a binary operation to the provided `Valuable` elements `a` and `b`, with stricter evaluation rules,
    * and returns an optional result.
    * The evaluation succeeds only if the operation satisfies specific conditions
    * (e.g., exact representations or mathematical constraints).
    * In this case, the evaluation succeeds only if the representations of each parameter are compatible.
    * Otherwise, the result is `None`. TODO CHECK (#446)
    *
    * @param a the first operand, an exact `Valuable` instance.
    * @param b the second operand, an exact `Valuable` instance.
    * @return an `Option[Valuable]` containing the result of the operation if it can be computed exactly,
    *         or `None` if the operation fails to meet exactness requirements.
    */
  private val AngleAndNumber = new CommutativeTypes[Angle, eager.Number]
  private val SolutionAndNumber = new CommutativeTypes[Solution, eager.Number]

  def applyExact(a: Eager, b: Eager): Option[Eager] = (a, b) match {
    case (x: Expression, y: Expression) =>
      for (p <- x.evaluateAsIs; q <- y.evaluateAsIs; r <- applyExact(p, q)) yield r
    case (x: Angle, y: Angle) =>
      // NOTE the sum is deliberately not modulated here (#670): an angle-valued result is
      // modulated when it is rendered or compared, and an angle on its way to a number of some
      // other sort must keep its whole turns, or `r × (𝛑 + 𝛑)` would come out as zero.
      val g = Angle.angleIsCommutativeGroup
      Some(g.additive.combine(x, y))
    // NOTE an angle and a number, in either order (#447, #804).
    case AngleAndNumber(x, y) =>
      val q: Option[eager.Real] = for {
        r <- x.convert(eager.Real.zero)
        z <- y.convert(eager.Real.zero)
      } yield r + z
      q.asInstanceOf[Option[Eager]]
    // NOTE an exact complex operand makes an exact complex sum: 1 + i√3 (#1089).
    case ExactComplex.Operands(x, y) =>
      x.plus(y).map(_.normalize)
    case (x: Algebraic, y: Algebraic) =>
      x.add(y).toOption
    case (x: CanAdd[eager.Number] @unchecked, y: eager.Number) =>
      import com.phasmidsoftware.number.algebra.eager.Number.NumberIsAdditiveCommutativeMonoid
      Some((x + y).normalize)
    case SolutionAndNumber(x, y) => // CONSIDER having Solution extend CanAdd (#449)
      x.add(y).toOption
    case _ =>
      None
  }
}

/**
  * Represents a specific implementation of the `ExpressionBiFunction` that performs multiplication between two `Valuable` values.
  *
  * This object embodies a binary operation where the function takes two inputs and computes their product using the `multiply` method
  * defined on `Valuable`. The operation is represented by the symbol "*".
  *
  * - The operation is marked as exact, ensuring the result is always precise when the inputs are exact.
  * - It inherits the commutative property from `ExpressionBiFunction`, as multiplication is commutative.
  */
case object Product extends ExpressionBiFunction("*", lift2((x, y) => x `multiply` y), Some(Eager.one), maybeIdentityR = None) {

  /**
    * Retrieves the left-hand evaluation context associated with this function.
    *
    * @return None.
    */
  def leftContext(context: Context): Context = context

  /**
    * Determines the right-hand evaluation context for a given `Context`.
    *
    * The method evaluates the provided context and returns a new `Context` that is derived
    * based on the specific rules for different types of contexts.
    *
    *
    * @param context the initial `Context` to be evaluated and transformed.
    * @return the resulting `Context` after applying the transformation logic.
    */
  def rightContext(context: Context)(rep: Representation): Context = context match {
    case AnyScalar | AnyContext =>
      context `or` RestrictedContext(PureNumber)
    case AnyLog =>
      context
    case AnyRoot =>
      context `or` RestrictedContext(PureNumber)
    case r@RestrictedContext(SquareRoot) =>
      r `or` RestrictedContext(PureNumber)
    case r@RestrictedContext(Radian) =>
      r `or` RestrictedContext(PureNumber)
    case r@RestrictedContext(_) =>
      r
    case _ =>
      ImpossibleContext
  }

  /**
    * Applies a binary operation to the provided `Valuable` elements `a` and `b`, with stricter evaluation rules,
    * and returns an optional result.
    * The evaluation succeeds only if the operation satisfies specific conditions
    * (e.g., exact representations or mathematical constraints).
    *
    * @param a the first operand, a `Valuable` instance.
    * @param b the second operand, a `Valuable` instance.
    * @return an `Option[Valuable]` containing the result of the operation if it can be computed exactly,
    *         or `None` if the operation fails to meet exactness requirements.
    */
  def applyExact(a: Eager, b: Eager): Option[Eager] =
    FP.toOptionWithLog(e => logger.warn(s"Failure: Product.applyExact: $e"))(matchExact(a, b)).flatten

  /**
    * Evaluates a product, as any function is evaluated, or, where that fails, as a product of exact quadratic values.
    *
    * NOTE a `QuadraticSolution` such as 1 + 𝛗 has no single representation, a rational base with a surd, so the right
    * operand's context cannot be derived from it and the product was never tried: 𝛗^10, which simplifies to a
    * product of powers of 1 + 𝛗, was approximated (#1069). The fallback takes only exact real quadratic values and
    * rationals, at least one of them quadratic, whose product `applyExact` computes in ℚ(√p).
    *
    * @param a       the first expression.
    * @param b       the second expression.
    * @param context the context of the product.
    * @return the product, if it can be evaluated exactly in `context`.
    */
  override def evaluate(a: Expression, b: Expression)(context: Context): Option[Eager] =
    super.evaluate(a, b)(context) orElse {
      def quadratic(x: Eager): Boolean = x match {
        case s: eager.QuadraticSolution => s.isExact && !s.imaginary
        case ip: eager.InversePower => ip.isExact && ip.number.signum > 0
        case _: (eager.WholeNumber | RationalNumber) => true
        case _ => false
      }
      // NOTE Reciprocal evaluates only a pure number or a log, so 1/√5 is read here as the root of 1/5:
      // (𝛗^3 - 𝛙^3)/√5 is √20 times it, which is 2.
      def operand(e: Expression): Option[Eager] = e match {
        case UniFunction(y, Reciprocal) =>
          y.evaluate(AnyContext).collect {
            case ip: eager.InversePower if ip.isExact && ip.number.signum > 0 => eager.InversePower(ip.n, eager.Number.one / ip.number)
          }
        case _ =>
          e.evaluate(AnyContext)
      }
      def irrational(x: Eager): Boolean = x.isInstanceOf[eager.QuadraticSolution] || x.isInstanceOf[eager.InversePower]
      val eo = for {
        x <- operand(a) if quadratic(x)
        y <- operand(b) if quadratic(y)
        if irrational(x) || irrational(y)
        z <- applyExact(x, y)
      } yield z
      context.qualifyingEagerValue(eo)
    } orElse {
      // NOTE an exact operand that is not real, evaluated as it is, as in i·√3 (#1089).
      val eo = for {
        x <- a.evaluate(AnyContext)
        y <- b.evaluate(AnyContext)
        case ExactComplex.Operands(p, q) <- Some((x, y))
        z <- p.times(q)
      } yield z.normalize
      context.qualifyingEagerValue(eo)
    }

  /**
    * Recursive method matchExact (co-recursive with applyExact).
    *
    * Attempts to match two `Eager` elements exactly under specific conditions and returns the result encapsulated
    * within a `Try` and `Option`. This method evaluates various cases, including specific numeric relationships,
    * scalable types, rational numbers, and mathematical operations to determine if an exact match is possible.
    *
    * CONSIDER using Matchers (#451)
    *
    * @param a the first `Eager` operand to be matched.
    * @param b the second `Eager` operand to be matched.
    * @return a `Try[Option[Eager]]` containing `Some(Eager)` if an exact match is found, `None` if no match is found,
    *         or a failure if the computation encounters an issue.
    */
  // NOTE each of these replaces a pair of mirrored cases (#804).
  private val CanMultiplyAndNumber = new CommutativeTypes[CanMultiply[eager.Number, eager.Number], eager.Number]
  private val ValueExpressionAndNumber = new CommutativeTypes[ValueExpression, eager.Number]

  private def matchExact(a: Eager, b: Eager): Try[Option[Eager]] = Try {
    // NOTE a root times a rational r, exact only for a non-negative r and radicand (#1060, #1063).
    // `InversePower * r` puts r^n under the root: for an even root a negative r loses its sign, and
    // -½·√3 came out as √¾. A negative radicand, such as i = √-1, is left to the complex path.
    // CONSIDER an exact negative product: QuadraticSolution(0, √12, -1) has no toField, and ∛-16 fails too.
    def scaledRoot(x: eager.InversePower, r: Rational): Option[Eager] =
      Option.when(x.isExact && r.signum >= 0 && x.number.signum >= 0)((x * r).normalize)

    (a, b) match {
      case (Eager.one, _) =>
        Some(b)
      case (_, Eager.one) =>
        Some(a)
      case (Eager.zero, _) | (_, Eager.zero) =>
        Some(Eager.zero)
      // NOTE an exact complex operand makes an exact complex product: i·√3 is i√3, not 1.732…i (#1089).
      case ExactComplex.Operands(x, y) =>
        x.times(y).map(_.normalize)
      // NOTE this replaces (InversePower, Number) with doScale, which raises its argument to the root
      // of its own radicand: it made √9·2 equal 8, and gave no exact value for 2·√3 (#1060).
      case (x: eager.InversePower, y: (RationalNumber | eager.WholeNumber)) =>
        scaledRoot(x, y.toRational)
      case (x: (RationalNumber | eager.WholeNumber), y: eager.InversePower) =>
        scaledRoot(y, x.toRational)
      // NOTE do not try to replace RationalNumber with Q. It matches too freely.
      // NOTE these pairs stay as two cases: Scalable is F-bounded, so Scalable[Eager] cannot be a
      // type argument of CommutativeTypes; the pattern passes only because patterns skip the bound (#804).
      case (x: Scalable[Eager] @unchecked, y: RationalNumber) =>
        Some(x * y.toRational)
      case (x: RationalNumber, y: Scalable[Eager] @unchecked) =>
        Some(y * x.toRational)
      // NOTE a WholeNumber is a rational too, and it must be matched here, in either order: otherwise
      // CanMultiplyAndNumber takes (2, 𝛑), and 2·𝛑 is approximated though 𝛑·2 is exact (#1061).
      // Unlike the RationalNumber pair, these keep only an exact result, as CanMultiplyAndNumber did:
      // a fuzzy Real is Scalable too.
      case (x: Scalable[Eager] @unchecked, y: eager.WholeNumber) =>
        Some(x * y.toRational).filter(_.isExact)
      case (x: eager.WholeNumber, y: Scalable[Eager] @unchecked) =>
        Some(y * x.toRational).filter(_.isExact)
      // NOTE two roots of the same degree and non-negative radicands multiply into one, as in simplification (#1068):
      // a numerator that evaluates to √20, over √5, is 2 (#1069).
      case (x: eager.InversePower, y: eager.InversePower) if x.n == y.n && x.isExact && y.isExact && x.number.signum >= 0 && y.number.signum >= 0 =>
        Some(eager.InversePower(x.n, x.number * y.number).normalize)
      // NOTE two exact quadratic values with the same surd multiply exactly, in ℚ(√p): 𝛗·𝛗 is 1 + 𝛗, and
      // (1 + 𝛗)·𝛗 is 2 + √5 (#1069). QuadraticSolution.* throws for the pairs it does not support.
      case (x: eager.QuadraticSolution, y: eager.QuadraticSolution) if x.isExact && y.isExact =>
        x.multiply(y).filter(_.isExact)
      // NOTE a square root is the quadratic value 0 + √r, so it multiplies a quadratic value too: (0 + √20)·√⅕ is 2.
      case (x: eager.QuadraticSolution, y@eager.InversePower(2, _)) if x.isExact && y.isExact && y.number.signum >= 0 =>
        x.multiply(eager.QuadraticSolution(eager.WholeNumber(0), y, 1)()).filter(_.isExact)
      case (x@eager.InversePower(2, _), y: eager.QuadraticSolution) if x.isExact && y.isExact && x.number.signum >= 0 =>
        y.multiply(eager.QuadraticSolution(eager.WholeNumber(0), x, 1)()).filter(_.isExact)
      case CanMultiplyAndNumber(x, y) =>
        Option.when(x.isExact && y.isExact)((x * y).materialize).filter(_.isExact)
      case ValueExpressionAndNumber(ValueExpression(x, _), y) =>
        applyExact(x, y)
      case (ValueExpression(x, _), ValueExpression(y, _)) =>
        applyExact(x, y)
      case (x: Scalable[Eager] @unchecked, y: Q) =>
        Some(x * y.toRational)
      case _ =>
        None
    }
  }
}

/**
  * Represents the power operation as a binary function within expressions.
  * This operation raises the first operand to the power of the second operand.
  * It is not exact for all inputs and does not commute.
  *
  * Extends `ExpressionBiFunction` where the specific function is implemented
  * using the `power` method from the `Valuable` class.
  */
case object Power extends ExpressionBiFunction(Notation.sPower, lift2((x, y) => x.power(y)), None, Some(Eager.one)) {

  /**
    * Determines the left-hand evaluation context for a given input context.
    * This method evaluates the provided context to compute the appropriate left
    * evaluation context based on specific rules or conditions.
    *
    * NOTE the context is for the power, not its base: √3 is not a pure number, but √3 ∧ 2 is. This
    * was `context`, so -1 + A4 ∧ 2 with A4 = √3, where the sum asks a pure number of its right
    * operand, could not be evaluated, though A4 ∧ 2 - 1 could (#1047). `evaluate` checks that the
    * power qualifies for `context`.
    *
    * @param context the input `Context` to evaluate.
    * @return AnyContext.
    */
  def leftContext(context: Context): Context = AnyContext

  /**
    * Determines the right-hand evaluation context for a given input context.
    * This method ignores the provided context and determines whether the `PureNumber` context
    * should be included or excluded based on the evaluation conditions.
    *
    * @param context the input context to evaluate.
    * @return the updated `Context` after applying the evaluation logic. Returns `None` if the input
    *         context matches `Some(PureNumber)`, otherwise returns `Some(PureNumber)`.
    */
  def rightContext(context: Context)(rep: Representation): Context =
    AnyScalar // ignore both parameters

  /**
    * Applies a binary operation to the provided `Valuable` elements `a` and `b`, with stricter evaluation rules,
    * and returns an optional result.
    * The evaluation succeeds only if the operation satisfies specific conditions
    * (e.g., exact representations or mathematical constraints).
    *
    * @param a the first operand, a `Valuable` instance.
    * @param b the second operand, a `Valuable` instance.
    * @return an `Option[Valuable]` containing the result of the operation if it can be computed exactly,
    *         or `None` if the operation fails to meet exactness requirements.
    */
  def applyExact(a: Eager, b: Eager): Option[Eager] = (a, b) match {
    case (Eager.one, _) =>
      Some(Eager.one)
    // TODO restore this when we have a better understanding of the behavior of the power function. (#453)
    //    case (_, eager.Real.infinity | RationalNumber.infinity) =>
    //      Some(b)
    case (x: eager.InversePower, y: eager.ExactNumber) =>
      x.pow(y).asInstanceOf[Option[Eager]]
    // NOTE an exact value that is not real, to a whole power, by repeated multiplication: (1 + i)² is 2i, and
    // (1 + i)^-1 is ½ - ½i. Until 1.16.0 core computed these (#1089). The bound is the one below.
    case (ExactComplex.NotReal(x), eager.WholeNumber(n)) if n.abs <= 64 =>
      if n == 0 then Some(Eager.one)
      else (if n < 0 then x.reciprocal else Some(x)).flatMap { b =>
        (2 to n.abs.toInt).foldLeft(Option(b))((acc, _) => acc.flatMap(_.times(b)))
      }.map(_.normalize)
    // NOTE an exact real quadratic value to a small whole power is exact, by repeated multiplication in ℚ(√p):
    // (1 + 𝛗)² is (7 + 3√5)/2 (#1069). The bound keeps the radicand's digits from growing without limit.
    case (x: eager.QuadraticSolution, eager.WholeNumber(n)) if x.isExact && !x.imaginary && n >= 1 && n <= 64 =>
      (2 to n.toInt).foldLeft(Option[Eager](x)) {
        case (Some(p: eager.QuadraticSolution), _) => p.multiply(x)
        // NOTE a product that has become rational, such as 𝛗·𝛙 = -1, multiplies x as a rational.
        case (Some(r: (eager.WholeNumber | RationalNumber)), _) => Try(x * r.toRational).toOption
        case _ => None
      }.filter(_.isExact)
    // NOTE e to an exact rational power is exact, as core keeps it (#906): (e^r)^y is e^(ry).
    case (x: eager.NaturalExponential, y: (eager.WholeNumber | RationalNumber)) if x.isExact && y.isExact =>
      x.exponent match {
        case r: Q if r.isExact =>
          val q = r.toRational * y.toRational
          // NOTE a whole exponent is a WholeNumber, as exp(2) makes it, so that the two are equal.
          Some(eager.NaturalExponential(if (q.isWhole) eager.WholeNumber(q.toBigInt) else RationalNumber(q)))
        case _ =>
          None
      }
    case (x: eager.Number, RationalNumber(Inverse(n), _)) =>
      Some(eager.InversePower(n, x))
    case (x: CanPower[eager.Structure] @unchecked, y: Q) if x.isExact && y.isExact =>
      for {
        f <- y.maybeRep(AnyContext) if f == PureNumber
        result <- x.pow(RationalNumber(y.toRational))
      } yield result
    case (x: eager.Number, RationalNumber(y, _)) if y.invert.isWhole =>
      Some(eager.InversePower(y.invert.toInt, x))
    case _ =>
      None
  }
}

/**
  * Represents a trigonometric function, either sine or cosine, that is derived from the abstract `ExpressionMonoFunction`.
  *
  * The `SineCos` class applies a specified trigonometric function (`sin` or `cos`) to an `Expression`.
  * The function to be applied is determined by the given `sine` boolean parameter.
  *
  * If `sine` is true, the sine (`sin`) function is applied, otherwise, the cosine (`cos`) function is applied.
  *
  * @param sine a boolean indicating whether the sine function should be used (`true` for sine, `false` for cosine).
  */
abstract class SineCos(sine: Boolean, parity: Parity) extends ExpressionMonoFunction(if sine then Notation.sSine else Notation.sCosine, lift1(SineCos.evaluate(sine)), parity) {
  /**
    * Regardless of the value of `context`, the required `Context` for the parameter is `Radian`.
    *
    * @param context ignored.
    * @return a new `RestrictedContext` instance configured with the `Radian` representation.
    */
  def paramContext(context: Context): Context =
    RestrictedContext(Radian)

  /**
    * Applies the sine or cosine function to a given `Valuable` value if the value matches specific constants.
    * Returns an exact result for known trigonometric values of zero, π/2, π, and 3π/2.
    *
    * @param x the input `Valuable` value to be evaluated.
    * @return an `Option[Valuable]` containing the result of the sine or cosine function if the input matches a known constant,
    *         or `None` if the input does not match any predefined constants.
    */
  def applyExact(x: Eager): Option[Eager] = (x match {
    // NOTE the angle is modulated HERE, at the point of use (#670), because the cases below are
    // stable identifiers and so compare with `==`, which is structural. Since 1.12.0 angle
    // arithmetic keeps whole turns, so `𝛑 + 𝛑` arrives as `Angle(2)` rather than `Angle(0)`;
    // without this it would miss `case Angle.zero` and `sin` would stop folding exactly. That
    // is the whole design in miniature: the value keeps its turns, and each point of use that
    // cares about the circle asks for the normal form. As a bonus `Angle.degrees(180)` now
    // folds too, which it never did.
    case a: Angle =>
      a.normalize
    case _ =>
      x
  }) match {
    case Angle.zero =>
      Some(if sine then Eager.zero else Eager.one)
    case Angle.piBy2 =>
      Some(if sine then Eager.one else Eager.zero)
    // NOTE the other multiples of 𝛑/4 and 𝛑/6 (#1070). Only 𝛑/4 itself used to be exact.
    case a@Angle(eager.WholeNumber(_) | RationalNumber(_, _), _) if SineCos.exactMultiple(a).nonEmpty =>
      SineCos.exactMultiple(a).flatMap(r => SineCos.exactSine(if sine then r else SineCos.complement(r)))
    case Angle.pi =>
      Some(if sine then Eager.zero else Eager.minusOne)
    case Angle.negPi =>
      Some(if sine then Eager.zero else Eager.minusOne)
    case Angle.piBy2Times3 =>
      Some(if sine then Eager.minusOne else Eager.zero)
    case Angle.negPiBy2 =>
      Some(if sine then Eager.minusOne else Eager.zero)
    case _ =>
      None
  }
}

object SineCos {
  def evaluate(sine: Boolean)(x: Field): Field = if sine then x.sin else x.cos

  /**
    * The multiple of 𝛑, in (-1, 1], of a normalized exact angle that is a multiple of 𝛑/4 or 𝛑/6 (#1070).
    */
  private[expr] def exactMultiple(a: Angle): Option[Rational] = {
    val maybeR: Option[Rational] = a.number match {
      case eager.WholeNumber(x) => Some(Rational(x))
      case RationalNumber(r, _) => Some(r)
      case _ => None
    }
    maybeR.filter(r => (r * 4).isWhole || (r * 6).isWhole)
  }

  /**
    * cos(r𝛑) is sin((½ - r)𝛑): the multiple of 𝛑 whose sine is the cosine of r𝛑, in (-1, 1].
    */
  private[expr] def complement(r: Rational): Rational = {
    val c = Rational.half - r
    if c.compare(Rational.one) > 0 then c - Rational.two else c
  }

  /**
    * The exact sine of r𝛑, for r in (-1, 1] a multiple of ¼ or ⅙ (#1070).
    * A negative root has no exact form that materializes (see #1063), so it is left to approximation.
    */
  private[expr] def exactSine(r: Rational): Option[Eager] =
    if r.signum < 0 then exactSine(-r).collect {
      case x: eager.Number => x.negate
      case ip: eager.InversePower => eager.QuadraticSolution(eager.WholeNumber(0), ip, -1)()
    }
    else {
      val reference = if r.compare(Rational.half) > 0 then Rational.one - r else r
      if reference == Rational.zero then Some(Eager.zero)
      else if reference == Rational(1, 6) then Some(Eager.half)
      else if reference == Rational(1, 4) then Some(Eager.rootHalf)
      else if reference == Rational(1, 3) then Some(RationalNumber(Rational(3, 4)).squareRoot)
      else if reference == Rational.half then Some(Eager.one)
      else None
    }
}

/**
  * Represents the sine trigonometric function.
  *
  * `Sine` is a case object of the `SineCos` abstract class with the `sine` parameter set to `true`,
  * which designates that the sine (`sin`) function is to be applied to expressions.
  *
  * It applies the sine function to a given mathematical expression and inherits all behavior
  * defined in the `SineCos` abstract class.
  */
case object Sine extends SineCos(true, Parity.Odd)

/**
  * Represents the cosine trigonometric function.
  *
  * `Cosine` is a specific instance of the `SineCos` class with `sine` set to `false`,
  * meaning it applies the cosine (`cos`) function to an `Expression`.
  */
case object Cosine extends SineCos(false, Parity.Even)

/**
  * Represents a hyperbolic trigonometric function (`sinh` or `cosh`) as a specialized
  * monadic expression. This abstract class extends the `ExpressionMonoFunction` and
  * defines behavior specific to hyperbolic sine (`sinh`) or hyperbolic cosine (`cosh`)
  * operations. The choice between `sinh` and `cosh` is determined by the `sinh` parameter.
  *
  * @constructor Creates a new instance of the `Hyperbolic` class.
  * @param sinh   A boolean value indicating whether the function represents `sinh` (`true`)
  *               or `cosh` (`false`).
  *
  * @param parity The parity of the function, which can be odd, even, or neither.
  *               For example, `sinh` has odd parity, while `cosh` has even parity.
  */
abstract class Hyperbolic(sinh: Boolean, parity: Parity) extends ExpressionMonoFunction(if sinh then Notation.sSinh else Notation.sCosh, Hyperbolic.evaluate(sinh), parity) {
  /**
    * Regardless of the value of `context`, the required `Context` for the parameter is `Radian`.
    *
    * @param context ignored.
    * @return a new `RestrictedContext` instance configured with the `Radian` representation.
    */
  def paramContext(context: Context): Context =
    RestrictedContext(Radian)

  /**
    * Applies the sine or cosine function to a given `Valuable` value if the value matches specific constants.
    * Returns an exact result for known trigonometric values of zero, π/2, π, and 3π/2.
    *
    * @param x the input `Valuable` value to be evaluated.
    * @return an `Option[Valuable]` containing the result of the sine or cosine function if the input matches a known constant,
    *         or `None` if the input does not match any predefined constants.
    */
  def applyExact(x: Eager): Option[Eager] = x match {
    case IsZero(_) =>
      Some(if sinh then Eager.zero else Eager.one)
    case _ =>
      None
  }
}

object Hyperbolic {
  /**
    * Evaluates sinh or cosh of `x` numerically, as `SineCos.evaluate` does for sin and cos.
    *
    * NOTE this used to build (e^x ± e^-x)/2 from two `NaturalExponential`s, which threw for every
    * argument but zero: two exponentials with different exponents do not add, and
    * `NaturalExponential.negate` is not supported (#814). Zero is still answered exactly by
    * `applyExact`.
    *
    * @param sinh true for sinh, false for cosh.
    * @param x    the argument.
    * @return sinh(x) or cosh(x).
    */
  def evaluate(sinh: Boolean)(x: Eager): Eager =
    lift1(f => if sinh then f.sinh else f.cosh)(x)
}

/**
  * Represents the sine trigonometric function.
  *
  * `Sine` is a case object of the `SineCos` abstract class with the `sine` parameter set to `true`,
  * which designates that the sine (`sin`) function is to be applied to expressions.
  *
  * It applies the sine function to a given mathematical expression and inherits all behavior
  * defined in the `SineCos` abstract class.
  */
case object Sinh extends Hyperbolic(true, Parity.Odd)

/**
  * Represents the cosine trigonometric function.
  *
  * `Cosine` is a specific instance of the `SineCos` class with `sine` set to `false`,
  * meaning it applies the cosine (`cos`) function to an `Expression`.
  */
case object Cosh extends Hyperbolic(false, Parity.Even)

