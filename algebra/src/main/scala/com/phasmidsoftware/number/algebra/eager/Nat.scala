/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import algebra.ring.Semiring
import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.*
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.eager.Nat.natIsSemiring
import com.phasmidsoftware.number.core.inner.{PureNumber, Rational, Representation}

import scala.annotation.tailrec
import scala.util.{Success, Try}

/**
  * Represents natural numbers using Peano arithmetic.
  *
  * The `Nat` trait has two possible subtypes:
  * - `NatZero`, representing the number 0.
  * - `Succ`, representing the successor of another `Nat` (e.g., `Succ(NatZero)` represents 1, `Succ(Succ(NatZero))` represents 2, and so on).
  *
  * This encoding provides a type-level representation of natural numbers
  * that can be used in functional programming constructs.
  *
  * Operations on natural numbers, such as addition and multiplication,
  * can be defined recursively via pattern matching.
  *
  * CONSIDER increasing the use of the `asInt` value for better performance. (#554)
  * But note that doing that destroys the Peano aspect of this class (keep in mind that we also have WholeNumber).
  */
sealed trait Nat extends Eager with N {

  override def category: String = "Nat"
  /**
    * Retrieves an optional name associated with this instance.
    *
    * @return an `Option[String]` containing the name if present, otherwise `None`
    */
  def maybeName: Option[String] = None

  /**
    * Adds the specified natural number to this natural number.
    *
    * @param that the natural number to be added to this instance
    * @return a new natural number representing the sum of this instance and the specified natural number
    */
  def +(that: Nat): Nat

  /**
    * Normalizes this `Nat` instance to its simplest equivalent form.
    * This operation does not modify the original instance but may return 
    * an adjusted `Valuable` representation that is equivalent to the original value but simpler.
    *
    * For instance, the normalization process might reduce complex expressions
    * or structures to their minimal form where possible.
    * In this specific implementation, it directly returns the current instance.
    *
    * @return the simplest `Valuable` representation of this `Nat` instance, which 
    *         in this case is `this`.
    */
  lazy val normalize: Nat = this

  /**
    * Attempts to obtain a `Representation` representation in a specific `Context`.
    *
    * A `Representation` could represent entities like `PureNumber`, `Radian`, etc., that
    * provide numerical or dimensional meaning to a value. This method evaluates
    * the current instance within the given `Context` to determine if a valid
    * representation can be generated.
    *
    * @param context the evaluation context in which to determine the representation. The `Context`
    *                specifies the criteria under which the factorization is valid.
    * @return an `Option[Representation]` containing the representation if it can be determined,
    *         or `None` if no suitable representation exists within the provided `Context`.
    */
  def maybeRep(context: Context): Option[Representation] = Some(PureNumber)

  /**
    * Attempts to compute an approximate representation of the current value.
    *
    * This method provides an optional approximation of the value represented by
    * the implementing class. The approximation may account for uncertainties or
    * computational limitations. By default, this method does not force computation
    * of the approximation unless explicitly requested.
    *
    * @param force a boolean flag indicating whether to force computation of
    *              the approximation. If `true`, the method will attempt to
    *              generate an approximation even if such computation
    *              is resource-intensive or not strictly necessary.
    * @return an `Option` containing the approximate value as a `Real` if available,
    *         or `None` if no approximation can be computed.
    */
  def approximation(force: Boolean): Option[Real] =
//    summon[Convertible[Real,Nat]].convert()
    Some(Real(Rational(toBigInt)))

  override def eqv(that: Eager): Try[Boolean] = (this, that) match {
    case (a: Nat, b: Nat) =>
      Success(a == b)  // Uses Nat's equals method
    case _ =>
      super.eqv(that)
  }

  /**
    * Increments this natural number by one.
    *
    * @return a new natural number representing the successor of the current instance.
    */
  lazy val inc: Nat = Succ(this)

  /**
    * Method to render this `Renderable` for presentation to the user.
    *
    * @return a String
    */
  lazy val render: String = toBigInt.toString

  /**
    * Determines whether this `Valuable` is exact, i.e., has no approximation.
    *
    * CONSIDER it may be possible that there are non-approximatable entities that are not exact either. (#498)
    *
    * The method returns `true` if there is no approximate representation
    * available (i.e., `approximation` is `None`), indicating that the
    * entity is exact. Otherwise, it returns `false`.
    *
    * @return a `Boolean` indicating whether the entity is exact (`true`)
    *         or has an approximation (`false`).
    */
  lazy val isExact: Boolean = true

  /**
    * Converts this instance of `Q` to its corresponding rational representation.
    *
    * @return a Rational instance representing the current value
    */
  lazy val toRational: Rational = Rational(toBigInt)

  /**
    * Computes a potential representation of this `Nat` instance as `Z`.
    *
    * @return an `Option[Z]` containing a corresponding instance of `Z` if available; otherwise, `None`.
    */
  lazy val maybeZ: Option[Z] = Some(WholeNumber(toBigInt))

  /**
    * Converts the current instance to a Double representation.
    *
    * NOTE: this is the one `asDouble` that can fail, and not because a `Double` cannot hold the
    * value -- it can, approximately, for any `Nat` reachable by unary recursion -- but because it
    * routes through `toInt`, which promises an `Int` it cannot always deliver. That is #555; the
    * fix belongs there and not here (#499).
    *
    * @return the Double value corresponding to the current instance
    */
  lazy val asDouble: Double = toBigInt.toDouble

  /**
    * Constructs an optional instance of `Q` for this `Nat`.
    * The `Q` instance is derived from the rational representation of the `Nat` itself.
    *
    * @return an `Option[Q]` that contains the `Q` instance built from the rational value
    *         of the current `Nat`, or `None` if the representation cannot be determined.
    */
  lazy val maybeQ: Option[Q] = Some(RationalNumber(toRational))
}

/**
  * Represents the natural number 0 in Peano arithmetic.
  *
  * `NatZero` is the base case of the `Nat` type, signifying the absence of any successors.
  * It serves as the foundation for constructing all other natural numbers through
  * the `Succ` type.
  */
case object NatZero extends Nat {
  /**
    * Adds the specified natural number to this instance.
    *
    * @param that a natural number to be added to this
    * @return that, since NatZero is the additive identity.
    */
  def +(that: Nat): Nat = that

  /**
    * Converts this natural number to its integer representation.
    *
    * @return 0
    */
  val toBigInt: BigInt = BigInt(0)

  /**
    * Determines if the current number is equal to zero.
    *
    * @return true if the number is zero, false otherwise
    */
  def isZero: Boolean = true

  /**
    * Determines whether this object represents unity.
    *
    * @return true if the object represents unity, false otherwise
    */
  def isUnity: Boolean = false

  /**
    * Determines the sign of the Structure value represented by this instance.
    * Returns an integer indicating whether the value is positive, negative, or zero.
    *
    * @return 1 if the value is positive, -1 if the value is negative, and 0 if the value is zero
    */
  def signum: Int = 0
}

/**
  * Represents the successor of a natural number in Peano arithmetic.
  *
  * The `Succ` class is a case class that extends the `Nat` trait
  * and signifies the successor of another natural number.
  *
  * @param pred The predecessor of this natural number, which is also a `Nat`.
  */
case class Succ(pred: Nat) extends Nat {
  /**
    * Determines if the current number is equal to zero.
    *
    * @return true if the number is zero, false otherwise
    */
  def isZero: Boolean = false

  /**
    * Determines if the current number is equal to one.
    *
    * This method establishes whether the numerical value of the current instance
    * represents the first natural number (unity) based on its predecessor.
    *
    * @return true if the current number is one, false otherwise
    */
  override def isUnity: Boolean = pred.isZero

  /**
    * Determines the sign of the Structure value represented by this instance.
    * Returns an integer indicating whether the value is positive, negative, or zero.
    *
    * @return 1 if the value is positive, -1 if the value is negative, and 0 if the value is zero
    */
  def signum: Int = 1

  /**
    * Compares this `Succ` instance for equality with another object.
    *
    * This method determines whether the current `Succ` instance represents
    * the same natural number as another object, based on their predecessors.
    * Only instances of type `Succ` are eligible for comparison.
    *
    * @param obj the object to compare to this instance
    * @return true if the specified object is a `Succ` instance and represents the same natural number as this instance; false otherwise
    */
  override def equals(obj: Any): Boolean = obj match {
    case that: Succ =>
      @tailrec
      def inner(x: Nat, y: Nat): Boolean = (x, y) match {
        case (NatZero, NatZero) => true
        case (NatZero, _) => false
        case (_, NatZero) => false
        case (Succ(xPred), Succ(yPred)) => inner(xPred, yPred)
      }

      inner(this.pred, that.pred)
    case _ =>
      false
  }

  /**
    * Adds the specified natural number to this natural number.
    *
    * This method leverages the `natIsSemiring.plus` implementation, which defines
    * addition for natural numbers recursively using Peano arithmetic.
    *
    * @param that the natural number to be added to this instance
    * @return a new natural number representing the sum of this instance and the specified natural number
    */
  def +(that: Nat): Nat =
    natIsSemiring.plus(this, that)

  /**
    * Converts this natural number into an integer.
    *
    * @return the integer value corresponding to this natural number
    */
  lazy val toBigInt: BigInt = {
    @tailrec
    def inner(r: BigInt)(n: Nat): BigInt = n match {
      case NatZero => r
      case Succ(nPred) => inner(r + 1)(nPred)
    }

    inner(BigInt(0))(this)
  }
}

/**
  * Provides a companion object for the sealed trait `Nat`, incorporating utility methods
  * and type class instances for handling natural numbers defined via Peano arithmetic.
  *
  * The object includes an implicit implementation of the `Semiring` type class,
  * which introduces algebraic operations such as addition and multiplication
  * specifically tailored for natural numbers (`Nat`).
  */
object Nat {
  /**
    * Converts a given non-negative integer into its corresponding `Nat` representation.
    *
    * The method uses Peano arithmetic to construct the natural number representation.
    * It begins with the base case `NatZero` and iteratively applies `Succ` to build
    * the representation of the integer.
    *
    * @param x A non-negative integer to be converted into a `Nat` representation.
    *          Must be greater than or equal to 0.
    *
    * @return The `Nat` representation of the given integer. The result is `NatZero`
    *         if `x` is 0, or a `Succ` chain equivalent to `x` if `x` is greater than 0.
    */
  def apply(x: Int): Nat = {
    require(x >= 0, s"Nat.apply: x ($x) must be >= 0")

    @tailrec
    def inner(r: Nat)(z: Int): Nat = z match {
      case 0 => r
      case _ => inner(Succ(r))(z - 1)
    }

    inner(NatZero)(x)
  }

  given DyadicOperator[Nat] = new DyadicOperator[Nat] {
    def op[B <: Nat, Z](f: (Nat, B) => Try[Z])(x: Nat, y: B): Try[Z] =
      f(x, y)
  }

  given Eq[Nat] = Eq.instance {
    (x, y) =>
      summon[DyadicOperator[Nat]].op((x: Eager, y: Eager) => x.eqv(y))(x, y).getOrElse(false)
  }

  // Nat
  given FuzzyEq[Nat] = FuzzyEq.instance {
    (x, y, _) =>
      x == y
  }

  /**
    * Provides an implementation of the `Semiring` type class for natural numbers (`Nat`),
    * enabling operations such as addition and multiplication following the rules of Peano arithmetic.
    *
    * This instance defines the behavior for:
    * - `zero`: The base natural number `NatZero`, representing the additive identity.
    * - `one`: The smallest positive natural number, represented as the successor of `NatZero`.
    * - `plus`: Addition of two natural numbers, defined recursively.
    * - `times`: Multiplication of two natural numbers, defined recursively using addition.
    * - `compare`: Comparison of two natural numbers, defined recursively.
    */
  implicit object natIsSemiring extends Semiring[Nat] with Ordering[Nat] {
    /**
      * Represents the zero value of a natural number.
      *
      * @return the NatZero instance of the Nat type, representing the starting point of natural numbers.
      */
    val zero: Nat = NatZero

    /**
      * Represents the natural number one in Peano arithmetic.
      *
      * @return A value of type `Nat` representing the successor of zero.
      */
    val one: Nat = Succ(NatZero)

    /**
      * Computes the sum of two natural numbers represented using Peano arithmetic.
      *
      * The addition operation is implemented iteratively with tail recursion:
      * - If both numbers are `NatZero`, the result is `NatZero`.
      * - If at least one of the numbers has a successor (`Succ`), the result
      *   is recursively incremented by adding the predecessors of the numbers.
      *
      * @param x the first natural number to be added
      * @param y the second natural number to be added
      * @return the sum of the two natural numbers `x` and `y`
      */
    def plus(x: Nat, y: Nat): Nat = {
      @tailrec
      def inner(r: Nat)(w: Nat, z: Nat): Nat =
        (w, z) match {
          case (NatZero, NatZero) => r
          case (Succ(wPred), _) => inner(r.inc)(wPred, z)
          case (_, Succ(zPred)) => inner(r.inc)(w, zPred)
        }

      inner(NatZero)(x, y)
    }

    /**
      * Computes the product of two natural numbers represented using Peano arithmetic.
      *
      * The multiplication operation is implemented iteratively with tail recursion:
      * - If either number is `NatZero`, the result is `NatZero`.
      * - Otherwise, the result is computed by recursively adding one number to itself
      *   based on the value of the other number.
      *
      * @param x the first natural number to be multiplied
      * @param y the second natural number to be multiplied
      * @return the product of the two natural numbers `x` and `y`
      */
    def times(x: Nat, y: Nat): Nat = {
      @tailrec
      def inner(r: Nat)(w: Nat, z: Nat): Nat = (w, z) match {
        case (NatZero, _) | (_, NatZero) | (`one`, `one`) => r
        case (`one`, _)                                   => plus(r, y)
        case (_, `one`)                                   => plus(r, x)
        case (Succ(wPred), _)                             => inner(plus(r, z))(wPred, z)
      }

      val ten = Nat(10)
      // NOTE if either `Nat` object is greater than ten (arbitrary),
      //  then we use `Int` multiplication instead (for performance reasons)
      // NOTE a product beyond Int is an ArithmeticException: a Nat is a chain of Succ, so it cannot
      // hold one in any case. Until #937 toInt wrapped it, and Nat.apply's require then reported a
      // negative Nat (50000 * 50000 was -1794967296).
      if compare(x, ten) > 0 || compare(y, ten) > 0
      then Nat((x.toBigInt * y.toBigInt).bigInteger.intValueExact)
      else inner(zero)(x, y)
    }

    /**
      * Compares two natural numbers represented using Peano arithmetic.
      *
      * The comparison is performed as follows:
      * - If both numbers are `NatZero`, they are considered equal, and the result is 0.
      * - If one number is `NatZero` and the other is not, the result is -1 or 1 depending on the order.
      * - If both numbers are successors, the comparison is performed recursively on their predecessors.
      *
      * @param x the first natural number to be compared
      * @param y the second natural number to be compared
      * @return an integer representing the result of the comparison:
      *         - 0 if `x` and `y` are equal
      *         - -1 if `x` is less than `y`
      *         - 1 if `x` is greater than `y`
      */
    def compare(x: Nat, y: Nat): Int = {
      @tailrec
      def inner(x: Nat, y: Nat): Int = (x, y) match {
        case (NatZero, NatZero)         => 0
        case (NatZero, _)               => -1
        case (_, NatZero)               => 1
        case (Succ(xPred), Succ(yPred)) => inner(xPred, yPred)
      }

      inner(x, y)
    }
  }
}
