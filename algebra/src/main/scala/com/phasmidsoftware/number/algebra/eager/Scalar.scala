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
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core.inner.{Rational, Representation}

import scala.annotation.unused
import scala.reflect.ClassTag
import scala.util.{Failure, Try}

/**
  * Represents a `Scalar`, which is a `Structure` that is linear with other scalar quantities and
  * thus has a scale factor defined.
  * Supports various mathematical operations and properties. Scalars include both
  * exact and approximate numerical entities.
  *
  * Scalar does not support ordering because not all scalars are comparable.
  *
  * Multidimensional mathematical quantities such as Complex cannot be represented by a `Scalar` object.
  */
trait Scalar extends Structure {

  /**
    * Represents the scaleFactor of a scalar value as a `Double`.
    * This value indicates the magnitude by which a scalar is scaled,
    * and the conversion factor to yield a `PureNumber`.
    */
  def scaleFactor: Double

  /**
    * Multiplies this `Scalar` by a pure number, which is the scalar action: the result is a
    * quantity of the same kind, scaled.
    *
    * NOTE: this is deliberately spelled `*` and not `scale` (#569). The distinction that matters
    * is the one between multiplying by a pure number and multiplying two members of an algebra
    * together, and the codebase already draws it by the ARGUMENT type rather than by the method
    * name: `Scalable[T]` declares `*(Rational)` for the scalar action, while `CanMultiply[T, U]`
    * declares `*(that: T)(using MultiplicativeMonoid[T])` for the algebra multiplication. Angle
    * is the clearest case: it is `Scalable` and `CanAdd` but NOT `CanMultiply`, because an angle
    * may be scaled by a pure number and added to another angle, but two angles cannot be
    * multiplied. `scale` was a third spelling of the first of those, which existed only because
    * `Scalar` itself was not declared `Scalable`.
    *
    * @param factor the `Rational` factor by which to scale this `Scalar`
    * @return a new `Scalar` representing the scaled value
    */
  infix def *(factor: Rational): Scalar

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
  override def compare(x: Eager, y: Eager): Try[Int] = (x, y) match {
    case (s: Scalar, t: Scalar) =>
      FP.toTry(s.compareExact(t))(Failure(AlgebraException(s"compare: unsupported comparison of $this and $y")))
    case _ =>
      Failure(AlgebraException(s"compare: unsupported comparison of $this and $y"))
  }

  /**
    * Returns a new instance of `Structure` that is the negation of the current instance.
    * CONSIDER sorting out the use of CanNegate so that we can extend that for Structure. (#497)
    *
    * @return a `Structure` representing the negation of this instance
    */
  def negate: Structure = this * Rational.negOne

  /**
    * Adds the specified `Scalar` instance to this `Scalar` and returns the result.
    * The addition operation is performed for compatible scalar types.
    * If the types are incompatible or the operation fails, a `Failure` is returned.
    *
    * @param y the `Scalar` instance to add to this instance
    * @return a `Try[Scalar]` containing the resulting `Scalar` if the addition
    *         is successful, or a `Failure` if the operation cannot be performed
    */
  infix def add[B <: Scalar](y: B): Try[Scalar] =
    summon[DyadicOperator[Scalar]].op[B, Scalar](addScalars)(this, y)

  /**
    * Multiplies this `Scalar` instance by another `Scalar` of type `B`.
    * The operation uses a dyadic operator to compute the product of the two scalars.
    * The result is wrapped in a `Try` to handle any potential failures during the operation.
    *
    * @param y the `Scalar` instance to multiply with this instance. Must be a subtype of `Scalar`.
    * @return a `Try[Scalar]` representing the product of the multiplication, or a failure if the operation is not possible.
    */
  def multiply[B <: Scalar](y: B): Try[Scalar] =
    summon[DyadicOperator[Scalar]].op[B, Scalar](multiplyScalars)(this, y)

  /**
    * Subtracts the given scalar from this scalar and returns the result wrapped in a `Try`.
    * The operation is performed using the dyadic operator logic powered by `DyadicOperator`,
    * with the subtraction behavior provided by `subtractScalars`.
    *
    * @param y The scalar value to subtract, which must be a subtype of `Scalar`.
    * @return A `Try[Scalar]` containing the result of the subtraction if successful,
    *         or a failure if the operation cannot be completed (e.g., type mismatch or invalid operation).
    */
  def subtract[B <: Scalar](y: B): Try[Scalar] =
    summon[DyadicOperator[Scalar]].op[B, Scalar](subtractScalars)(this, y)

  /**
    * Divides this `Scalar` instance by another `Scalar` instance of type `B`.
    * The result of the division is wrapped in a `Try` to safely handle potential failures.
    *
    * @param y The `Scalar` instance to divide by. Must be a subtype of `Scalar`.
    * @return A `Try` containing the result of the division as a `Scalar`,
    *         or a failure if the division cannot be performed.
    */
  def divide[B <: Scalar](y: B): Try[Scalar] =
    summon[DyadicOperator[Scalar]].op[B, Scalar](divideScalars)(this, y)

  private def addScalars[B <: Scalar](x: Scalar, y: B): Try[Scalar] = (x, y) match
    case (a: Number, b: Number) => a.add(b)
    case (a: Angle, b: Angle) => a.add(b)

    // Cross-type operations - convert Angle to dimensionless Number
    case (n: Number, a: Angle) =>
      FP.toTry(a.convert(Real.zero))(Failure(AlgebraException(s"unable to convert $a to Real"))).flatMap(n.add)
    case (a: Angle, n: Number) =>
      FP.toTry(a.convert(Real.zero))(Failure(AlgebraException(s"unable to convert $a to Real"))).flatMap(_.add(n))

    case _ =>
      Failure(Exception(s"Cannot add $x and $y"))

  private def multiplyScalars[B <: Scalar](x: Scalar, y: B): Try[Scalar] = (x, y) match
    case (a: Number, b: Number) =>
      a.multiply(b)
    case (a: Angle, b: Angle) =>
      FP.recover(for (p <- a.convert(Real.zero); q <- b.convert(Real.zero)) yield p.multiply(q))(AlgebraException(s"multiplyScalars: unable to convert Angles $a and $b to Real"))
    // NOTE an Angle and a Number used to have two cases here that called Angle.multiply, which
    // only ever returns a Failure; they now fail in the case below, like any other pair (#505).
    case _ =>
      Failure(Exception(s"Cannot multiply $x and $y"))

  private def subtractScalars[B <: Scalar](x: Scalar, y: B): Try[Scalar] = (x, y) match
    case (a: Number, b: Number) => a.subtract(b)
    case (a: Angle, b: Angle) => a.subtract(b)

    // Cross-type operations
    case (n: Number, a: Angle) =>
      FP.toTry(a.convert(Real.zero))(Failure(AlgebraException(s"unable to convert $a to Real"))).flatMap(an => n.subtract(an))
    case (a: Angle, n: Number) =>
      FP.toTry(a.convert(Real.zero))(Failure(AlgebraException(s"unable to convert $a to Real"))).flatMap(_.subtract(n))

    case _ =>
      Failure(Exception(s"Cannot subtract $y from $x"))

  private def divideScalars[B <: Scalar](x: Scalar, y: B): Try[Scalar] = (x, y) match
    case (a: Number, b: Number) =>
      a.divide(b)
    case (a: Angle, b: Angle) =>
      a.divide(b) // Angle / Angle => Number (dimensionless)
    case (a: Angle, n: Number) =>
      a.divide(n) // Angle / Number => Angle (scaling)
    case (n: Number, a: Angle) =>
      FP.toTry(a.convert(Real.zero))(Failure(AlgebraException(s"unable to convert $a to Real"))).flatMap(an => n.divide(an))
    case _ =>
      Failure(Exception(s"Cannot divide $x by $y"))
}

/**
  * The `Scalar` object is a utility for creating and representing scalar values
  * with dimensional representations, exact or approximate numerical precision,
  * and optional fuzziness (uncertainty or imprecision).
  */
object Scalar {
  // NOTE apply and createScalar, which give a Structure that need not be a Scalar, are Structure.apply
  // and Structure.createStructure since 1.14.0 (#504, #570).

  val zero: Scalar = WholeNumber.zero

  import org.slf4j.{Logger, LoggerFactory}

  import scala.util.Try

  val logger: Logger = LoggerFactory.getLogger(getClass)

  given DyadicOperator[Scalar] = new DyadicOperator[Scalar] {
    def op[B <: Scalar, Z](f: (Scalar, B) => Try[Z])(x: Scalar, y: B): Try[Z] = (x, y) match {
      case (a: Number, b: Number) =>
        summon[DyadicOperator[Number]].op(f)(a, b)
      case (a: Angle, b: Angle) =>
        summon[DyadicOperator[Angle]].op(f)(a, b)

      // Cross-type operations:
      case (x: Number, y: Angle) =>
        tryConvertAndCompareScalar(f)(x, y.asInstanceOf[B])
      case (x: Angle, y: Number) =>
        tryConvertAndCompareScalar(f)(y, x.asInstanceOf[B])
      case (a, b) =>
        f(a, b)
    }
  }

  given Eq[Scalar] = Eq.instance {
    (x, y) => x.eqv(y).getOrElse(false)
  }

  given FuzzyEq[Scalar] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || x.fuzzyEqv(p)(y).getOrElse(false)
  }

  /**
    * LatexRenderer for Scalar (general case).
    *
    * Attempts to render based on the concrete type.
    */
  implicit val scalarLatexRenderer: LatexRenderer[Scalar] = LatexRenderer.instance {
    case rn: RationalNumber => rn.toLatex
    case ip: InversePower => InversePower.inversePowerLatexRenderer.toLatex(ip)
    case s => s.render // Fallback to render method
  }

  private def tryConvertAndCompareScalar[B <: Scalar, Z](@unused f: (Scalar, B) => Try[Z])(s: Scalar, e: B): Try[Z] =
    FP.fail(s"Scalar: unsupported cross-type operation: ${s.getClass.getSimpleName} op ${e.getClass.getSimpleName}")
}

/**
  * `NoScalar` is a singleton object representing a special case of a `Scalar` that does not
  * conform to standard scalar operations. It serves as a placeholder or non-standard entity
  * in the scalar hierarchy, and most of its operations are unsupported or return default values.
  *
  * This object extends both the `Scalar` and `Exact` traits, adhering to their respective contracts
  * while providing specific overrides and limitations.
  *
  * NOTE: nothing in the library uses `NoScalar`, and three of its members can only throw (#929).
  * The absence of a scalar is better written `Option[Scalar]`.
  */
@deprecated("unused, and three of its members can only throw: use Option[Scalar]; removed in 1.15.0 (#929)", "1.14.1")
case object NoScalar extends Scalar with Exact {
  /**
    * Retrieves an optional name associated with this instance.
    *
    * @return an `Option[String]` containing the name if present, otherwise `None`
    */
  def maybeName: Option[String] = None

  /**
    * Normalizes this `NoScalar` instance to its simplest equivalent form.
    *
    * This operation ensures that the `NoScalar` object is in its most reduced or canonical representation.
    * If no changes are required to achieve normalization, the instance itself is returned.
    *
    * @return the normalized `Valuable` representation of this instance
    */
  lazy val normalize: Scalar = this

  /**
    * Compares this `Scalar` with another `Scalar` for exact equivalence.
    * This method checks if both instances can be compared exactly.
    *
    * @param that the `Structure` to compare against
    * @return an `Option[Int]` value:
    *         - `Some(-1)` if this `Scalar` is less than `that`
    *         - `Some(0)` if this `Scalar` is equal to `that`
    *         - `Some(1)` if this `Scalar` is greater than `that`
    *         - `None` if the exact comparison is not possible, which for `NoScalar` is always (#929)
    */
  def compareExact(that: Structure): Option[Int] = None

  /**
    * Represents the scaleFactor of a scalar value as a `Double`.
    * This value indicates the magnitude by which a scalar is scaled,
    * and the conversion factor to yield a `PureNumber`.
    */
  def scaleFactor: Double = Double.NaN

  /**
    * Determines if the current number is equal to zero.
    *
    * @return true if the number is zero, false otherwise
    */
  def isZero: Boolean = false

  /**
    * Determines whether this object represents unity.
    *
    * @return true if the object represents unity, false otherwise
    */
  def isUnity: Boolean = false

  /**
    * Determines the sign of the scalar value represented by this instance.
    * Returns an integer indicating whether the value is positive, negative, or zero.
    *
    * @return 1 if the value is positive, -1 if the value is negative, and 0 if the value is zero
    *         @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if called
    */
  def signum: Int = throw AlgebraException(s"NoScalar.signum: unsupported operation")

  /**
    * Attempts to yield a representation for the instance, if available.
    *
    * A `Representation` is a representation of the underlying numerical domain, for example, `PureNumber`, `Radian`, etc.
    *
    * @return an `Option[Representation]` containing the representation of this object,
    *         or `None` if factorization is not applicable or unavailable.
    */
  def maybeRep(context: Context): Option[Representation] = None

  /**
    * Converts the given `Structure` object to an optional instance of the same type.
    *
    * @param t the input object of type `T` which is a subtype of `Structure`.
    * @return an `Option` containing a transformed instance of type `T` if the conversion is successful, or `None` otherwise.
    */
  def convert[T <: Structure : ClassTag](t: T): Option[T] = None

  /**
    * If this is exact, it returns the exact value as a `Double`.
    * Otherwise, it returns `None`.
    * NOTE: do NOT implement this method to return a Double for a fuzzy Real--only for exact numbers.
    *
    * @return Some(x) where x is a Double if this is exact, else None.
    */
  override def maybeDouble: Option[Double] = None

  /**
    * Scales the current scalar instance by the specified rational factor.
    *
    * NOTE: NoScalar stands for the absence of a scalar, so there is nothing to scale. It is not
    * `Scalable`, which is why it must spell this out rather than inherit it.
    *
    * @param factor the `Rational` factor by which to scale the scalar
    * @return never returns normally
    *         @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if called
    */
  infix def *(factor: Rational): Scalar = throw AlgebraException(s"NoScalar.*: unsupported operation")

  /**
    * Method to render this `Valuable` for presentation to the user.
    *
    * @return a String
    */
  lazy val render: String = "Not a Scalar"

  /**
    * Determines whether this object is exact. See `Exactitude.isExact` for what that means.
    *
    * NoScalar stands for the absence of a scalar, so there is no context in which it renders at
    * all, let alone exactly (#615).
    *
    * @return false, always.
    */
  def isExact: Boolean = false
}
