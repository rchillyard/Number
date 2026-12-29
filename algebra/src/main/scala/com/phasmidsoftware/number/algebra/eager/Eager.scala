/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import cats.implicits.catsSyntaxEq
import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps
import com.phasmidsoftware.number.algebra.util.{AlgebraException, LatexRenderer}
import com.phasmidsoftware.number.core.misc.CoreExceptionWithCause
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core.inner.{Fuzziness, PureNumber, Rational, Representation, Value}
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, Field, FuzzyNumber}
import com.phasmidsoftware.number.core.numerical.NumberParser
import com.phasmidsoftware.number.{algebra, core}

import scala.Option.when
import scala.annotation.tailrec
import scala.language.implicitConversions
import scala.util.{Failure, Success, Try}

/**
  * Represents a trait for performing dyadic operations on instances of the `Eager` type.
  *
  * This trait provides methods for equality checks, fuzzy comparisons, ordering, and arithmetic operations.
  *
  * NOTE until 1.16.0 this was in `algebra.core` (#1026).
  *
  * NOTE that compare, fuzzyCompare, and sum are not defined in this trait, have two parameters where one would be sufficient (and probably better).
  */
trait DyadicOps:
  /**
    * Compares this `Eager` instance with another `Eager` instance for equality.
    *
    * @param that the `Eager` instance to be compared against.
    * @return a `Try[Boolean]` indicating whether the two `Eager` instances are equal.
    *         A successful result contains `true` if they are equal, or `false` if not.
    *         If the comparison cannot be performed, a failure with an appropriate exception is returned.
    */
  def eqv(that: Eager): Try[Boolean]

  /**
    * Determines if the current `Eager` instance is approximately equal to another `Eager` instance 
    * within a specified tolerance.
    *
    * @param confidence the tolerance level as a `Double`. A smaller value indicates stricter equality requirements.
    * @param that the `Eager` instance to compare against.
    * @return a `Try[Boolean]` indicating the result of the fuzzy equality comparison:
    *         - `true` if the two instances are approximately equal within the tolerance `p`.
    *         - `false` otherwise.
    *         If the comparison cannot be performed, the `Try` contains a failure with an appropriate exception.
    */
  def fuzzyEqv(confidence: Double)(that: Eager): Try[Boolean]

  /**
    * Compares two instances of the `Eager` type and returns the result of the comparison.
    *
    * @param x the first `Eager` instance to compare
    * @param y the second `Eager` instance to compare
    * @return a `Try[Int]` containing the result of the comparison, where a negative value indicates that `x` is less than `y`, zero indicates equality, and a positive value indicates
    *         that `x` is greater than `y`
    */
  def compare(x: Eager, y: Eager): Try[Int]

  /**
    * Compares two instances of `Eager` using a fuzzy comparison approach with a specified tolerance.
    * The comparison determines their relative ordering.
    *
    * @param p the tolerance level as a `Double`; smaller values indicate stricter thresholds for comparison.
    * @param x the first `Eager` instance to compare.
    * @param y the second `Eager` instance to compare.
    * @return a `Try[Int]` indicating the result of the comparison:
    *         - A negative integer if `x` is less than `y`.
    *         - Zero if `x` is approximately equal to `y` within the specified tolerance `p`.
    *         - A positive integer if `x` is greater than `y`.
    *         - A `Failure` containing an exception if the comparison cannot be performed.
    */
  def fuzzyCompare(p: Double)(x: Eager, y: Eager): Try[Int]

/**
  * A trait representing `Eager` computations or values, which are eagerly 
  * evaluated and have a canonical form. The `Eager` trait provides mechanisms 
  * for operations such as normalization, comparisons, and arithmetic operations 
  * on values. It also includes methods to handle approximate values 
  * (`fuzzy` operations) and exact ones.
  */
trait Eager extends Valuable with Approximate with DyadicOps:

  override def category: String = "Eager"

  /**
    * Retrieves an optional name associated with this instance.
    *
    * @return an `Option[String]` containing the name if present, otherwise `None`
    */
  def maybeName: Option[String]

  /**
    * Normalizes the current instance of `Eager`.
    * This operation ensures that the instance is in its standard or canonical form.
    * Be very wary of changing the way normalization works!
    * One place that we don't routinely normalize (maybe we should) is in the Eq and FuzzyEq comparisons.
    *
    * @return the normalized instance of `Eager` as `Self`
    */
  def normalize: Eager

  /**
    * Converts the current `Lazy` instance into an `Eager` instance by forcing
    * the resolution or evaluation of its underlying value.
    *
    * The `materialize` method ensures that the computation of the value represented
    * by this `Lazy` instance is completed and encapsulated within an appropriate
    * `Eager` representation. This is particularly useful in scenarios where
    * deferred computation needs to be explicitly resolved prior to further processing.
    *
    * @return the materialized `Eager` instance representing the resolved value
    */
  lazy val materialize: Eager = this

  /**
    * The product of this and another value: eager where both are, lazy where either is (#1026).
    *
    * @param other the other value.
    * @return the product.
    */
  override def product(other: Valuable): Valuable = other match
    case e: Eager => multiply(e).get // NOTE this should never fail. Famous last words!
    case _ => super.product(other)

  /**
    * The sum of this and another value: eager where both are, lazy where either is (#1026).
    *
    * @param other the other value.
    * @return the sum.
    * @note throws AlgebraException if two `Eager` instances cannot be added, such as two Euler numbers
    */
  override def sum(other: Valuable): Valuable = other match
    case e: Eager => add(e).get
    case _ => super.sum(other)

  /**
    * This `Valuable` instance as a `Structure`, if it is one.
    *
    * NOTE until 1.14.0 this was `asMonotone: Structure`, which threw where this is `None` (#519). Until 1.16.0 it was
    * declared on `Valuable` (#1026); a `Lazy` value has no `Structure` until it is materialized.
    *
    * @return `Some` of the current instance if it is a `Structure`, otherwise `None`.
    */
  lazy val maybeStructure: Option[Structure] = this match
    case m: Structure => Some(m)
    case _ => None

  /**
    * Attempts to cast this instance to a `Number`.
    * If the instance is of type `Number`, it is wrapped in an `Option` and returned.
    * Otherwise, returns `None`.
    *
    * @return an `Option` containing the instance as a `Number` if applicable, or `None` if not.
    */
  // NOTE until 1.16.0 declared on `Valuable` (#1026).
  lazy val asNumber: Option[Number] = this match
    case n: Number => Some(n)
    case _ => None

  /**
    * Attempts to convert the current object to an instance of `Eager` using an approximation method.
    * If the conversion fails, it recovers by throwing an `AlgebraException` with a descriptive error message.
    *
    * @return An instance of `Eager` if the approximation is successful.
    */
  def fuzzy: Eager = approximate

  /**
    * If this `Valuable` is exact, it returns the exact value as a `Double`.
    * Otherwise, it returns `None`.
    * NOTE: do NOT implement this method to return a Double for a fuzzy Real--only for exact numbers.
    *
    * @return Some(x) where x is a Double if this is exact, else None.
    */
  def maybeDouble: Option[Double] = when(isExact)(toDouble)

  /**
    * Compares this `Eager` instance with another `Eager` instance for equality.
    * This method is unimplemented and currently returns a failure with an `AlgebraException`.
    *
    * @param that the `Eager` instance to compare against
    * @return a `Try[Boolean]` indicating whether the two instances are equal.
    *         As the method is unimplemented, it always returns a failure containing an `AlgebraException`.
    */
  def eqv(that: Eager): Try[Boolean] =
    Failure(AlgebraException(s"Eager.eqv: unimplemented compare $this and $that"))

  /**
    * Performs a fuzzy equality comparison between the current `Eager` instance and another `Eager` instance.
    * The comparison is based on a specified tolerance level.
    * This method is unimplemented and currently returns a failure containing an `AlgebraException`.
    *
    * @param confidence the tolerance level (as a `Double`) to be used for the fuzzy equality comparison
    * @param that the `Eager` instance to compare against this instance
    * @return a `Try[Boolean]` indicating whether the two instances are fuzzy equal.
    *         As the method is unimplemented, it always returns a failure containing an `AlgebraException`.
    */
  def fuzzyEqv(confidence: Double)(that: Eager): Try[Boolean] =
    Failure(AlgebraException(s"Eager.fuzzyEqv: unimplemented compare $this and $that"))

  /**
    * Compares two instances of `Eager` and determines their relative ordering.
    * This method is not yet implemented and will raise an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if called.
    *
    * @param x the first `Eager` instance to compare
    * @param y the second `Eager` instance to compare
    * @return a `Try[Int]` that contains the comparison result:
    *         - `0` if `x` and `y` are equal,
    *         - a negative result if `x` is less than `y`,
    *         - and a positive result if `x` is greater than `y`.
    *         As the method is unimplemented, it will always return a failure with an `AlgebraException`.
    */
  def compare(x: Eager, y: Eager): Try[Int] =
    Failure(AlgebraException(s"Eager.compare: unimplemented compare $x and $y"))

  /**
    * Performs a fuzzy comparison between two `Eager` instances.
    * The comparison is based on a specified tolerance and determines their relative ordering.
    * If the comparison cannot be performed, an `AlgebraException` is returned as a failure.
    *
    * @param p the tolerance (as a `Double`) to be used for the comparison
    * @param x the first `Eager` instance to be compared
    * @param y the second `Eager` instance to be compared
    * @return a `Try[Int]` representing the result of the comparison:
    *         - A negative integer if `x` is less than `y`
    *         - Zero if `x` is approximately equal to `y` within the tolerance `p`
    *         - A positive integer if `x` is greater than `y`
    *         - A `Failure(AlgebraException)` if the comparison cannot be performed
    */
  def fuzzyCompare(p: Double)(x: Eager, y: Eager): Try[Int] =
    Failure(AlgebraException(s"Eager.fuzzyCompare: unimplemented compare $x and $y"))

  /**
    * Adds the current `Eager` instance to another `Eager` instance using the `DyadicOperator` mechanism.
    * The addition operation is implemented by delegating to the `addEagers` function for specific behavior,
    * ensuring proper handling of various subtypes of `Eager`.
    *
    * @param y the `Eager` instance to be added to this `Eager` instance
    * @return a `Try[Eager]` containing the result of the addition if successful, or a failure if the operation fails
    */
  infix def add(y: Eager): Try[Eager] =
    Try(summon[DyadicOperator[Eager]].op[Eager, Eager](addEagers)(this, y)).flatten // a throw in any case becomes a Failure (#921)

  /**
    * Multiplies the current `Eager` instance with another `Eager` instance.
    * The multiplication operation is carried out using the `DyadicOperator` mechanism,
    * which delegates to the `multiplyEagers` function for specific behavior.
    * This ensures proper handling of various subtypes of `Eager`.
    *
    * @param y the `Eager` instance to multiply with this `Eager` instance
    * @return a `Try[Eager]` containing the result of the multiplication if successful,
    *         or a failure if the operation cannot be performed
    */
  infix def multiply(y: Eager): Try[Eager] =
    Try(summon[DyadicOperator[Eager]].op[Eager, Eager](multiplyEagers)(this, y)).flatten // a throw in any case becomes a Failure (#921)

  /**
    * Subtracts the given `Eager` instance `y` from the current `Eager` instance.
    * This operation is performed using the `DyadicOperator` mechanism, which delegates
    * to the `subtractEagers` function to handle the specific subtraction behavior.
    *
    * @param y the `Eager` instance to be subtracted from this `Eager` instance
    * @return a `Try[Eager]` containing the result of the subtraction if successful,
    *         or a failure if the operation fails
    */
  infix def subtract(y: Eager): Try[Eager] =
    Try(summon[DyadicOperator[Eager]].op[Eager, Eager](subtractEagers)(this, y)).flatten // a throw in any case becomes a Failure (#921)

  /**
    * Performs division of the current `Eager` instance by another `Eager` instance.
    * This operation is implemented using the `DyadicOperator` mechanism, delegating
    * the actual division logic to the `divideEagers` function.
    *
    * @param y the `Eager` instance to divide the current instance by
    * @return a `Try[Eager]` containing the result of the division if successful,
    *         or a failure if the operation cannot be performed
    */
  infix def divide(y: Eager): Try[Eager] =
    Try(summon[DyadicOperator[Eager]].op[Eager, Eager](divideEagers)(this, y)).flatten // a throw in any case becomes a Failure (#921)

  /**
    * Converts this `Eager` into a core `Field`.
    *
    * NOTE until 1.14.0 this was the companion object's `eagerToField(eager)` (#541).
    *
    * @return the `Field` representation of this value.
    * @note Throws [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the conversion is not possible.
    */
  def toField: Field =
    FP.recover(Eager.valuableToMaybeField(this))(AlgebraException(s"Eager.toField: Cannot convert $this to a Field"))

  /**
    * Attempts to add two Eager instances, returning the result wrapped in a Try.
    * The addition is performed based on the concrete types of the input arguments.
    *
    * @param x The first Eager instance to be added.
    * @param y The second Eager instance to be added.
    * @return A Try[Eager] containing the result of the addition if successful, 
    *         or a Failure if the addition cannot be performed.
    */
  // NOTE an exact complex operand is added, multiplied, subtracted or divided as an ExactComplex, so that i·√3 stays
  // exact; until 1.16.0 these failed, and the expression was approximated through core's Complex (#1089).
  private def addEagers(x: Eager, y: Eager): Try[Eager] = (x, y) match
    case ExactComplex.Operands(a, b)  => FP.toTry(a.plus(b).map(_.normalize))(Failure(AlgebraException(s"Cannot add $x and $y exactly")))
    case (a: Structure, b: Structure) => a.add(b)
    case (a: Solution, b: Solution)   => Success(a + b)
    case _                            => Failure(AlgebraException(s"Cannot add $x and $y"))

  /**
    * Attempts to multiply two Eager values and returns the result wrapped in a Try.
    *
    * @param x the first Eager value to be multiplied
    * @param y the second Eager value to be multiplied
    * @return a Try containing the resulting Eager if the multiplication is valid, 
    *         or a Failure with an AlgebraException if the multiplication cannot be performed
    */
  private def multiplyEagers(x: Eager, y: Eager): Try[Eager] = (x, y) match
    case ExactComplex.Operands(a, b)      => FP.toTry(a.times(b).map(_.normalize))(Failure(AlgebraException(s"Cannot multiply $x and $y exactly")))
    case (a: Structure, b: Structure)     => a.multiply(b)
    case (a: Nat, b: Nat)                 => Success(Nat.natIsSemiring.times(a, b))
    case (a: Algebraic, b: Algebraic)     => Success(a * b)
    case (a: Solution, b: RationalNumber) => Success(a * b.r)
    case (a: RationalNumber, b: Solution) => Success(b * a.r)
    case _                                => Failure(AlgebraException(s"Cannot multiply $x and $y"))

  /**
    * Subtracts the `Eager` instance `y` from the `Eager` instance `x`.
    * This method supports the subtraction operation only for instances of subtype `Structure`.
    * If either `x` or `y` is not of type `Structure`, the method returns a failure containing an `AlgebraException`.
    *
    * @param x the minuend, an instance of `Eager`
    * @param y the subtrahend, an instance of `Eager` to subtract from `x`
    * @return a `Try[Eager]` containing the result of the subtraction if both `x` and `y` are of type `Structure`,
    *         or a failure with an `AlgebraException` if the operation is not supported for the provided inputs
    */
  private def subtractEagers(x: Eager, y: Eager): Try[Eager] = (x, y) match
    case ExactComplex.Operands(a, b)  => FP.toTry(a.plus(b.negate).map(_.normalize))(Failure(AlgebraException(s"Cannot subtract $y from $x exactly")))
    case (a: Structure, b: Structure) => a.subtract(b)
    case _                            => Failure(AlgebraException(s"Cannot subtract $y from $x"))

  /**
    * Divides two `Eager` instances and returns the result as a `Try[Eager]`.
    * The division is only supported for instances of the subtype `Structure`. 
    * If the provided `Eager` instances cannot be divided (e.g., if one or both are not `Structure`), 
    * the method returns a failure containing an `AlgebraException`.
    *
    * @param x the first `Eager` instance, representing the dividend
    * @param y the second `Eager` instance, representing the divisor
    * @return a `Try[Eager]` containing the result of the division if successful, or a failure with an `AlgebraException`
    *         if the operation is not supported for the provided inputs
    */
  private def divideEagers(x: Eager, y: Eager): Try[Eager] = (x, y) match
    case ExactComplex.Operands(a, b)  => FP.toTry(b.reciprocal.flatMap(a.times).map(_.normalize))(Failure(AlgebraException(s"Cannot divide $x by $y exactly")))
    case (a: Structure, b: Structure) => a.divide(b)
    case _                            => Failure(AlgebraException(s"Cannot divide $x by $y"))

/**
  * The `Eager` object provides factory methods to create instances of `Valuable` entities
  * that are evaluated eagerly. These entities can represent numerical values parsed from
  * strings, long integers, or specific types of mathematical fields.
  */
object Eager:

  /**
    * The value `v` materializes to, as an `Eager`.
    *
    * NOTE `Valuable.materialize` gives a `Valuable` since 1.16.0, because `algebra.core` does not know `Eager` (#1026).
    * `Eager` and `Expression` narrow it; this is for a value whose static type is only `Valuable`.
    *
    * @param v any value.
    * @return its materialized value.
    * @note throws AlgebraException if it does not materialize to an `Eager`, which no value in this library does.
    */
  def materialize(v: Valuable): Eager = v.materialize match
    case e: Eager => e
    case x => throw AlgebraException(s"Eager.materialize: $v materialized to $x, which is not Eager")
  /**
    * Attempts to convert a given eager `Valuable` instance into an `Option[Field]`.
    * NOTE until 1.16.0 this, and the extractor `unapply`, were in object `Valuable` (#1026).
    * This method performs pattern matching on the input `Valuable` object to map
    * it to a corresponding `Field` representation if possible. If no valid mapping
    * exists, it returns `None`.
    *
    * @param v the `Valuable` instance that is to be converted into an `Option[Field]`.
    * @return `Some(Field)` if the conversion is successful, or `None` if the
    *         `Valuable` cannot be converted.
    */
  def valuableToMaybeField(v: Valuable): Option[Field] = v match
    case Complex(complex) =>
      Some(complex)
    case Real(x, fo) =>
      Some(numerical.RealField(realToNumber(x, fo)))
    case q: Q =>
      Some(rationalToField(q.toRational, PureNumber))
    case Angle(radians, _) =>
      Some(numerical.RealField(numberToField(radians).x.make(core.inner.Radian)))
    case NaturalExponential(x) =>
      Some(numerical.RealField(numberToField(x).x.make(core.inner.NatLog)))
    case i@InversePower(2, x) if x.signum == -1 =>
      i.asComplex.map(_.complex)
    case InversePower(n, x) =>
      Some(numberToField(x).power(FuzzyNumber(Value.fromRational(Rational(n).invert), PureNumber, None)))
    case _ =>
      None // NOTE v should be an Expression in this case (but expressions are not known in this package).

  /**
    * Extractor method to convert a `Valuable` instance into an `Option` containing its corresponding `Field` representation.
    * This allows for safe pattern matching and handling of `Valuable` objects that may or may not be convertible to a `Field`.
    *
    * @param v the `Valuable` instance to be converted into an `Option[Field]`
    * @return `Some(Field)` if the conversion is successful, or `None` if it fails
    */
  def unapply(v: Valuable): Option[numerical.Field] = valuableToMaybeField(v)

  /**
    * Converts a `Number` into a corresponding `Field` representation.
    * The input number is matched against various cases to determine its specific type
    * (e.g., RationalNumber, Real, WholeNumber) and is subsequently converted.
    * If the conversion is not supported for the given `Number` type, a `AlgebraException` is thrown.
    *
    * @param number the `Number` to be converted into a `Field`. It can represent different
    *               numerical types such as RationalNumber, algebra.Real, or WholeNumber.
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the input `Number` cannot be converted into a `Field`.
    */
  private def numberToField(number: Number) = number match
    case RationalNumber(r, _) =>
      rationalToField(r, PureNumber)
    case Real(x, fo) =>
      numerical.RealField(realToNumber(x, fo))
    case WholeNumber(x) =>
      numerical.RealField(FuzzyNumber(Value.fromRational(Rational(x)), PureNumber, None))
    case _ =>
      throw AlgebraException(s"Valuable.numberToField: Cannot convert $number to a Field")

  /**
    * Converts a `Rational` value into a `Field` representation, taking into account a specific `Representation`.
    *
    * @param rational the `Rational` number to be converted into a `Field`.
    * @param rep      the scaling `Representation` to be applied to the conversion.
    * @return a `Real` representation of the `Rational` number scaled by the given `Representation`.
    */
  private def rationalToField(rational: Rational, rep: Representation) = numerical.RealField(FuzzyNumber(Value.fromRational(rational), rep, None))

  /**
    * Convert an algebra `Real`'s value and fuzz into a `numerical.Number`.
    *
    * NOTE the two cases are not symmetrical, and that is #682's invariant showing through. An
    * EXACT Real keeps its Rational, because an `ExactNumber` may hold one. A FUZZY Real cannot:
    * a fuzzy `numerical.Number` always carries a Double, so any precision beyond that is dropped
    * here. This is the boundary at which a high-precision constant loses its digits (#689).
    *
    * @param x  the value, as a Rational.
    * @param fo the optional fuzziness.
    * @return an ExactNumber if fo is None, otherwise a FuzzyNumber.
    */
  private def realToNumber(x: Rational, fo: Option[Fuzziness[Double]]): numerical.FuzzyNumber = fo match
    case Some(_) =>
      FuzzyNumber(Value.fromDouble(Some(x.toDouble)), PureNumber, fo)
    case None =>
      FuzzyNumber(Value.fromRational(x), PureNumber, None)

  /**
    * A lazily initialized constant representing the number zero, encapsulated in an `Eager` object.
    * This value is pre-defined and serves as the canonical representation of zero within the `Eager` type.
    *
    * Delegates its value to `Number.zero`, a predefined numerical constant.
    */
  lazy val zero: Eager = Number.zero

  /**
    * Represents the zero value for an angle, lazily evaluated.
    *
    * This lazy value provides an `Eager` instance corresponding to the `Angle.zero` constant.
    * It is part of the predefined constants within the `Eager` type for convenient mathematical operations.
    */
  lazy val zeroAngle: Eager = Angle.zero

  /**
    * A lazily initialized constant value `one` within the `Eager` class.
    * This value corresponds to the numerical representation of one.
    *
    * @return an `Eager` instance representing the value `1`.
    */
  lazy val one: Eager = Number.one
  /**
    * A lazily initialized constant -1 as a lazily evaluated `Eager` instance.
    *
    * This value is initialized by accessing a pre-defined `minusOne` instance from 
    * the `Number` class and is shared across all uses of the containing class.
    *
    * The value is immutable and can be used wherever an `Eager` representation of 
    * the constant -1 is required.
    */
  lazy val minusOne: Eager = Number.minusOne
  /**
    * A lazily initialized constant value of 2 within the `Eager` type system.
    *
    * This value is instantiated as a `Structure(2)`, which is a specific subtype of `Eager`.
    * It signifies the literal value `2` and can be used in computations or comparisons
    * involving `Eager` instances.
    */
  lazy val two: Eager = Structure(2)
  /**
    * A lazily initialized constant one-half, wrapped as a `RationalNumber` instance
    * constructed from `Rational.half`.
    *
    * This value is of type `Eager` and is calculated lazily, meaning it is
    * initialized only when accessed. The `half` constant provides a convenient
    * representation of the fractional value 1/2 in the `Eager` context.
    */
  lazy val half: Number = RationalNumber(Rational.half)
  /**
    * A lazily initialized constant value of `10` within the `Eager` context.
    *
    * This value is encapsulated as an instance of the `Scalar` type in the `Eager` framework.
    * The `ten` lazy value is pre-computed and serves as a reusable numeric constant
    * within operations or evaluations involving the `Eager` type.
    *
    * The lazy evaluation ensures that the value is computed only when accessed,
    * thus optimizing performance and memory usage in contexts where `ten` is unused.
    */
  lazy val ten: Eager = Structure(10)
  /**
    * A lazily initialized constant π (pi) as an `Eager` instance.
    *
    * This value is precomputed and corresponds to the mathematical 
    * constant π, providing precise representation through the `Eager` type.
    */
  lazy val pi: Eager = Angle.pi
  /**
    * A lazily initialized constant π/2 (pi divided by 2),
    * expressed as an instance of `Eager`. This value corresponds to half of the
    * constant π, which is commonly used in trigonometry and other mathematical
    * computations involving angles.
    */
  lazy val piBy2: Eager = Angle.piBy2
  /**
    * A lazily initialized constant π/4 (pi divided by 4) as an instance of the `Eager` type.
    *
    * This value is predefined and corresponds to a quarter of π,
    * commonly used in trigonometric calculations and other mathematical contexts.
    *
    * It is lazily initialized using the `Angle.piBy4` definition
    * and provides an efficient representation of this angle.
    *
    * @return A constant `Eager` representation of π/4.
    */
  lazy val piBy4: Eager = Angle.piBy4

  /**
    * Represents an eagerly evaluated lazy value corresponding to the negative half of π (-π/2).
    *
    * This value is initialized using the `Angle.negPiBy2` constant from the `Angle` object,
    * conveniently making it available within the `Eager` type system.
    */
  lazy val negPiBy2: Eager = Angle.negPiBy2

  /**
    * A lazily initialized constant `e` in an `Eager` representation.
    *
    * The value of `e` is imported from the `NaturalExponential` object,
    * which defines the mathematical constant `e` (approximately 2.71828...) to arbitrary precision.
    *
    * As a lazy value, the computation or retrieval of `e` is deferred until it is accessed for the first time.
    */
  lazy val e: Eager = NaturalExponential.e

  import com.phasmidsoftware.number.algebra.eager.WholeNumber.convIntWholeNumber

  /**
    * Represents the imaginary unit `i` as an `Eager` instance.
    *
    * This specific value corresponds to the mathematical constant √(-1), which is
    * represented internally as the result of applying the `InversePower` constructor
    * with a base of 2 and an exponent of -1.
    *
    * The value is lazily initialized, meaning it is computed only when accessed.
    */
  lazy val i: InversePower = Eager.imaginary(1)

  /**
    * Exact value of iPi.
    */
  lazy val iPi: Eager = FuzzyComplex(ComplexCartesian(0, numerical.FuzzyNumber.pi))

  /**
    * A lazily initialized constant for infinity: an `Eager` instance that encapsulates
    * a `RationalNumber` with an infinite value.
    *
    * This property is provided as a convenient representation of positive infinity
    * in the context of `Eager` computations. It utilizes the `Rational.infinity`
    * to initialize the encapsulated value.
    */
  lazy val infinity: Eager = RationalNumber(Rational.infinity)
  
  /**
    * Represents the mathematical concept of negative infinity as an `Eager` instance.
    *
    * This value is constructed using the `Rational.negInfinity`, which signifies negative
    * infinity in the rational number system, wrapped within the `RationalNumber` representation.
    *
    * It can be used in computations where negative infinity needs to be explicitly modeled.
    */
  lazy val negInfinity: Eager = RationalNumber(Rational.negInfinity)
  /**
    * Represents the square root of 2 (√2) as an instance of `Eager`.
    *
    * `root2` is lazily initialized as an `InversePower` instance with a numerator of 2
    * and a denominator of 2. It includes an optional descriptive label "√2".
    *
    * The `Eager` type supports numerical representations and operations,
    * enabling mathematical expressions and computations involving this constant.
    */
  lazy val root2: Eager = WholeNumber(2).squareRoot
  /**
    * Represents the square root of 1/2, lazily initialized.
    *
    * This value is an instance of `Eager`, constructed using the `InversePower`
    * class with a base of 2 and an exponent of `Eager.half`. It models the 
    * mathematical constant √½ and is labeled with its LaTeX representation for 
    * display purposes.
    *
    * The creation of this value demonstrates the use of lazy initialization
    * to defer computation until it is first accessed.
    */
  lazy val rootHalf: Eager = Eager.half.squareRoot
  /**
    * Represents the square root of 3 as a lazy initialization of an `Eager` type.
    *
    * Internally implemented as an `InversePower` instance with base 2 and exponent 3,
    * providing an efficient representation of √3. Optionally tagged with a string
    * descriptor `"√3"` for identification.
    */
  lazy val root3: Eager = WholeNumber(3).squareRoot
  /**
    * Represents the golden ratio, commonly denoted as φ (phi), in the `Eager` context.
    *
    * The golden ratio is a mathematical constant approximately equal to 1.6180339887, 
    * and is defined as the positive solution to the quadratic equation x^2 - x - 1 = 0.
    *
    * This lazy value retrieves its definition from the `QuadraticSolution.phi`.
    */
  lazy val phi: Eager = QuadraticSolution.phi
  /**
    * A lazily initialized constant of type `Eager` representing one of the roots of the quadratic equation.
    * The value is initialized based on the definition provided by `QuadraticSolution.psi`.
    *
    * This property is part of the `Eager` class, which represents mathematical expressions and constants.
    *
    * The lazy initialization ensures that the computation is deferred until the first access,
    * optimizing resource usage and preventing unnecessary calculations during object instantiation.
    */
  lazy val psi: Eager = QuadraticSolution.psi

  /**
    * Parses the given string into a `Valuable` representation. If the string cannot be parsed
    * into a valid `Number`, an exception is thrown.
    *
    * NOTE this deprecation is OK--there is no alternative NumberParser
    *
    *
    * @param str the input string representing a numerical value.
    * @return a `Valuable` representation of the parsed `Number`.
    * @note Throws CoreExceptionWithCause if parsing the string fails: `parse` is the form that returns
    *       a `Failure` instead.
    */
  def apply(str: String): Eager =
    parse(str) match {
      case Success(eager) =>
        eager
      case Failure(exception) =>
        throw CoreExceptionWithCause(s"Eager.apply: cannot parse $str", exception)
    }

  /**
    * Parses the given string into an `Eager`, as `apply` does, but without throwing: the one level
    * that had no such sibling, where `Real` has `parseString` and `FuzzyNumber` has `parse` (#945).
    *
    * @param str the input string representing a numerical value.
    * @return a `Success` of the parsed value, or a `Failure` if the string is not a number.
    */
  def parse(str: String): Try[Eager] =
    NumberParser.parseNumber(str).map(Structure(_))

  /**
    * Creates an `Eager` instance representing the given double value.
    *
    * @param x the input value of type `Double` to be wrapped in an `Eager` representation.
    * @return an `Eager` instance corresponding to the input value.
    */
  def apply(x: Double): Eager = Real(x)

  /**
    * Creates a `Valuable` instance representing the given long value.
    *
    * @param x the input value of type `Long` to be wrapped in a `Valuable` representation.
    * @return a `Valuable` object corresponding to the input value.
    */
  def apply(x: Long): Eager = WholeNumber(x)

  /**
    * Creates a `Valuable` instance based on the given `Field`.
    * If the `Field` is a `Real` object, it converts it into a `Scalar` representation.
    * Otherwise, it throws an `IllegalArgumentException`.
    *
    * @param field the input field to be converted into a `Valuable`. It is expected
    *              to be of type `com.phasmidsoftware.number.core.Real`.
    * @return a `Valuable` representation of the input `Field` as a `Scalar`.
    * @note Throws [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if the provided `Field` is not of type `Real`.
    */
  def apply(field: numerical.Field): Eager =
    field match {
      case numerical.RealField(n) => Structure(n)
      case c: numerical.Complex   => FuzzyComplex(c)
      case _                      => throw AlgebraException(s"Valuable.apply: Algebraic not yet implemented: $field")
    }

  /**
    * Computes the imaginary representation of the given number by squaring it, negating the result,
    * and attempting to convert it into a valid imaginary number.
    * It cannot be used for negative imaginary numbers or any multiple of i𝛑.
    *
    * The purpose of this method is to provide a convenient way to construct a simple imaginary number.
    *
    * @param x the input value of type `Number` to be transformed into an imaginary representation.
    *          It is expected to be a valid numerical value.
    * @return an `Eager` instance representing the imaginary conversion of the input number.
    * @throws com.phasmidsoftware.number.algebra.util.AlgebraException if the conversion fails or the resulting value cannot be represented as an imaginary number.
    */
  def imaginary(x: Scalar): InversePower =
    tryImaginary(x).getOrElse(throw AlgebraException(s"Eager.imaginary: Cannot convert $x to an imaginary number"))


  /**
    * Provides an implicit conversion from an `Int` to an imaginary number representation.
    *
    * This class allows integers to be interpreted as imaginary numbers by appending `.i`
    * to an integer. The imaginary number is constructed using the square of the integer
    * negated, combined with the square root notation.
    *
    * @param x the integer to be converted into an imaginary number
    */
  implicit class IntToImaginary(x: Int) {
    /**
      * Converts an integer to its imaginary number representation.
      *
      * This method creates an imaginary number by negating the square of the integer
      * and associating it with the square root operator.
      *
      * @return a `Number` instance representing the imaginary number constructed
      *         from the integer.
      */
    lazy val i: Eager = imaginary(WholeNumber(x))
  }

  /**
    * Renders an `Eager` value, choosing the style of a rational per call rather than from the settings
    * (#1024). An extension, so that `e.renderInStyle(RationalStyle.Fraction)` works on any `Eager`
    * without unwrapping it to core's `Rational`, and so that no trait gains a member.
    *
    * The style applies where the value is a rational: a `RationalNumber`, or a `Real` with no fuzz.
    * Everything else renders as `render` does, because the style says nothing about it: a
    * `WholeNumber` reads the same in every style, a fuzzy value is not a rational, and a named value
    * or a percentage keeps the rendering it has.
    *
    * NOTE the settings themselves (`Notation.rationalStyle` and the rest) are read from config once,
    * and `render` caches its first result on each value, so this is the way to vary the style at run
    * time.
    */
  extension (e: Eager)
    /**
      * The rendering of this value with an explicit rational style. See `Rational.renderLossless`
      * for the styles and the other settings.
      *
      * @param style         the style for a rational that is not whole.
      * @param vulgar        whether to use a vulgar-fraction glyph where there is one.
      * @param longestPeriod the longest period written as a repeating decimal.
      * @param fractionWidth the widest `n/d` that the `Auto` style writes in place of a repeating decimal.
      * @return the plain rendering.
      */
    def renderInStyle(style: core.inner.RationalStyle, vulgar: Boolean = core.inner.Notation.useVulgarFractions, longestPeriod: Int = core.inner.Notation.longestPeriod, fractionWidth: Int = core.inner.Notation.fractionWidth): String =
      styledRational(e) match {
        case Some(r) => r.renderLossless(style, vulgar, longestPeriod, fractionWidth)
        case None => e.render
      }

    /**
      * The LaTeX for this value with an explicit rational style, as `renderInStyle` chooses it: 22/7
      * is `\\tfrac{22}{7}` in the `Auto` or `Fraction` style and `3.\\overline{142857}` in the `Decimal` one.
      *
      * @param style         the style for a rational that is not whole.
      * @param vulgar        whether to use a vulgar-fraction glyph where there is one.
      * @param longestPeriod the longest period written as a repeating decimal.
      * @param fractionWidth the widest `n/d` that the `Auto` style writes in place of a repeating decimal.
      * @return the LaTeX.
      */
    def toLatexInStyle(style: core.inner.RationalStyle, vulgar: Boolean = core.inner.Notation.useVulgarFractions, longestPeriod: Int = core.inner.Notation.longestPeriod, fractionWidth: Int = core.inner.Notation.fractionWidth): String =
      styledRational(e) match {
        case Some(r) => RationalNumber.rationalToLatex(r, r.renderLossless(style, vulgar, longestPeriod, fractionWidth))
        case None => e.toLatex
      }

  /**
    * The rational that a style applies to, if `e` is one: an unnamed, non-percentage `RationalNumber`,
    * or an unnamed `Real` with no fuzz.
    */
  private[algebra] def styledRational(e: Eager): Option[Rational] = e match {
    case q@RationalNumber(r, false) if q.maybeName.isEmpty => Some(r)
    case x@Real(r, None) if x.maybeName.isEmpty => Some(r)
    case _ => None
  }

  /**
    * LatexRenderer for Eager (general case).
    *
    * Attempts to render based on the concrete type.
    */
  implicit val eagerLatexRenderer: LatexRenderer[Eager] = LatexRenderer.instance {
    case s: Solution  => s.toLatex
    case s: Structure => s.toLatex
    case n: Nat       => n.render
    case m            => throw new IllegalArgumentException(s"No LaTeX renderer for Eager type: ${m.getClass.getName}")
  }

  /**
    * Implicitly converts an integer value into an `Eager` representation.
    * This conversion wraps the integer as a `WholeNumber` within the `Eager` type.
    *
    * @param x the integer value to be converted into an `Eager` instance.
    * @return an `Eager` instance representing the input integer as a `WholeNumber`.
    */
  implicit def convIntEager(x: Int): Eager = WholeNumber(x)

  /**
    * Implicitly converts a `Rational` value into an `Eager` representation.
    * This conversion wraps the `Rational` as a `RationalNumber` within the `Eager` type.
    *
    * @param x the `Rational` value to be converted into an `Eager` instance.
    * @return an `Eager` instance representing the input `Rational` as a `RationalNumber`.
    */
  implicit def convRationalEager(x: Rational): Eager = RationalNumber(x)

  import scala.util.Try

  /**
    * Provides an implementation of the `DyadicOperator` trait for the `Eager` type,
    * enabling dyadic operations to be performed on `Eager` operands or their subtypes.
    *
    * The implementation supports both same-type and cross-type operations.
    * It delegates processing to specialized `DyadicOperator` instances where applicable,
    * or falls back to a more generic operation using the given function `f`.
    *
    * NOTE currently, this is not used because the `Eq` and `FuzzyEq` instances go directly to the instance methods of `Eager`.
    *
    * @return An instance of `DyadicOperator[Eager]` that defines the behavior
    *         for performing dyadic operations on `Eager` values.
    */
  given DyadicOperator[Eager] = new DyadicOperator[Eager] {
    @tailrec
    def op[B <: Eager, Z](f: (Eager, B) => Try[Z])(x: Eager, y: B): Try[Z] = (x, y) match {
      // Same-type operations:
      case (a: Structure, b: Structure) =>
        summon[DyadicOperator[Structure]].op(f)(a, b)
      case (a: Complex, b: Complex) =>
        summon[DyadicOperator[Complex]].op(f)(a, b)
      case (a: Algebraic, b: Algebraic) =>
        summon[DyadicOperator[Algebraic]].op(f)(a, b)
      case (a: Nat, b: Nat) =>
        summon[DyadicOperator[Nat]].op(f)(a, b)

      // Cross-type operations:
      // NOTE a real Complex is converted, and one that is not is passed on as it is, for f to handle (#1089).
      // Until 1.16.0 the operands of (Complex, Structure) were swapped, wrong for subtract and divide, and a Complex
      // that was not real failed here, before f could see it.
      case (a: Structure, b: Complex) =>
        complexToEager(b) match {
          case Some(e) => op(f)(a, e.asInstanceOf[B])
          case None => f(a, b)
        }
      case (a: Complex, b: Structure) =>
        complexToEager(a) match {
          case Some(e) => op(f)(e, b)
          case None => f(a, b)
        }
      case (a: Structure, b: Nat) =>
        tryConvertAndOp(f)(a, b)
      case (a: Nat, b: Structure) =>
        op(f)(b, a.asInstanceOf[B])

      case _ =>
        f(x, y)
    }
  }

  /**
    * Provides an instance of `Eq` for the `Eager` type, which defines equality comparison behavior
    * for `Eager` values. The comparison is performed using the `eqv` method of `Eager`.
    * If the `eqv` method returns `Some(true)`, the values are considered equal.
    * Otherwise, they are considered not equal, defaulting to `false` if no result is specified.
    *
    * @return An instance of `Eq[Eager]` for equality comparison.
    */
  given Eq[Eager] = Eq.instance {
    (x, y) => x.eqv(y).getOrElse(false)
  }

  /**
    * Provides an instance of the `FuzzyEq` type class for the `Eager` type.
    *
    * This implementation determines whether two `Eager` instances are approximately
    * equal based on one of the following conditions:
    * 1. The two instances are strictly equal (`===`).
    * 2. They are approximately equal according to the fuzzy equality comparison defined
    *    by the `fuzzyEqv` method of the `Eager` type, using the specified probability `p`.
    *
    * @return An instance of `FuzzyEq[Eager]` that evaluates fuzzy equality between two `Eager` values.
    */
  given FuzzyEq[Eager] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || x.fuzzyEqv(p)(y).getOrElse(false)
  }

  private def tryConvertAndOp[T <: Eager, Z](f: (Eager, T) => Try[Z])(s: Structure, e: T): Try[Z] = e match {
    case n: Nat =>
      f(WholeNumber(n.toBigInt), s.asInstanceOf[T])
    case _ =>
      Failure(AlgebraException(s"Unexpected tryConvertAndCompare: ${s.getClass.getSimpleName} === ${e.getClass.getSimpleName}"))
  }

  private def tryImaginary(x: Scalar): Try[InversePower] =
    if (x.signum > 0)
      for {
        square <- (x `multiply` x)
      } yield InversePower.create(2, square.negate)
    else
      Failure(AlgebraException(s"Eager.tryImaginary: $x is not negative"))

  private def complexToEager(c: Complex): Option[Eager] = c match
    case e: ExactComplex => Option.when(!e.isComplex)(e.normalize)
    case _ => FP.whenever(c.complex.isReal && c.complex.isExact)(c.complex.asReal.map(Eager(_)))

