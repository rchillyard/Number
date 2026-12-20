/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.core

import com.phasmidsoftware.number.algebra.eager.{Complex, Eager, Real}
import com.phasmidsoftware.number.algebra.util.AlgebraException
import com.phasmidsoftware.number.core.inner.IEEE754
import com.phasmidsoftware.number.core.misc.FP.recover

/**
  * Trait representing a structure that supports approximation.
  *
  * The `Approximate` trait provides a contract for classes that need
  * to define how their numerical representation can be approximated
  * in some way, typically to account for uncertainty, imprecision,
  * or computational limitations.
  */
trait Approximate:
  /**
    * Attempts to yield an `Eager` value from the current `Approximate`.
    *
    * This method leverages the `approximation` mechanism to compute an eager evaluation
    * of the value represented by the instance. It handles potential errors during the
    * conversion process by raising an `AlgebraException` if the approximation fails.
    *
    * @return an `Eager` representation of the approximated value if recovery is successful;
    *         otherwise, an `AlgebraException` is thrown indicating the failure to convert to `Real`.
    */
  def fuzzy: Eager
  /**
    * Attempts to compute an approximate representation of the current value.
    *
    * This method provides an optional approximation of the value represented by
    * the implementing class. The approximation may account for uncertainties or
    * computational limitations. By default, this method does not force computation
    * of the approximation unless explicitly requested.
    *
    * `force` governs the value it is given to, not the values that value is built from (#731).
    * Only an exact value needs approximating, because an inexact value already is one: so an
    * exact implementor declines and returns `None` unless `force` is true, while an inexact one
    * answers whatever it can either way. A composite forces its own operands regardless -- to
    * approximate `log_2(e)` you must approximate both parts whether or not either is exact -- and
    * applies the rule to its own result.
    *
    * The rule holds for leaves too, with no exception (#735). #731 exempted a leaf already holding
    * a `Real` on the grounds that returning it manufactures nothing, but that is an argument about
    * cost where the rule is about exactness, and it did not cover `Functional`: an exact `Angle` or
    * `NaturalExponential` was handing back an invented fuzzy decimal unforced.
    *
    * NOTE this is the computational kind of approximation: the value as a `Real`, exact wherever a
    * `Real` can hold it exactly, because comparison (`Number.eqv`, `Number.compare`) and the
    * composites (`BiFunction`, `UniFunction`, `Aggregate`) force their operands through it, and a
    * rational given fuzz here would carry an error that no calculation made (#581). The rendering
    * kind -- the best decimal that fits, with the rounding as its fuzz -- is `approximate(digits)` (#925).
    *
    * @param force a boolean flag indicating whether to force computation of
    *              the approximation. If `true`, the method will attempt to
    *              generate an approximation even if such computation
    *              is resource-intensive or not strictly necessary.
    *
    * @return an `Option` containing the approximate value as a `Real` if available,
    *         or `None` if no approximation can be computed.
    */
  def approximation(force: Boolean = false): Option[Real]

  /**
    * Computes an approximate representation of the current value.
    *
    * This method utilizes the `approximation` mechanism to derive the most
    * likely value in the form of a `Real`. Should the approximation fail,
    * an `AlgebraException` will be raised to indicate the error.
    *
    * An exact value is written as the nearest decimal a `Double` can carry, with the rounding as its
    * fuzz (#925): so ⅓ is 0.33333333333333333 ± 5.0E-18 (`Box`), as π/3 and √2 already were,
    * while ½ stays exact because its decimal terminates. An inexact value is an approximation
    * already, and is returned as it is. For a narrower space, use `approximate(digits)`.
    *
    * @return the approximate value as a `Real` if successful;
    *         throws an `AlgebraException` otherwise.
    */
  def approximate: Real =
    recover(approximation(true) map (r => if r.isExact then r.toDecimal(IEEE754.SignificantDecimalDigits) else r))(AlgebraException(s"Error approximating $this"))

  /**
    * The best decimal approximation of this value with at most `digits` significant digits,
    * carrying the rounding as its fuzz: the rendering kind of approximation (#925).
    *
    * For a table of values, where every entry must fit the same space: ⅓ to six digits is
    * 0.333333 ± 5.0E-7 (`Box`), and a value that is fuzzy already has the rounding added to its fuzz.
    * A value whose decimal terminates within `digits` stays exact.
    *
    * @param digits the most significant digits the result may have; at least one.
    * @return the approximation, as `Real.toDecimal` gives it.
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if no approximation can be obtained.
    */
  def approximate(digits: Int): Real =
    approximation(true).fold(throw AlgebraException(s"Error approximating $this to $digits digits"))(_.toDecimal(digits))

  /**
    * Attempts to compute an approximate complex representation of the current value.
    *
    * This method provides an optional approximation in the form of an `Eager` type.
    * By default, it does not perform the computation unless explicitly requested
    * through the `force` flag. The method may return `None` if no approximation
    * can be computed or if the operation fails.
    *
    * @param force a boolean flag indicating whether to force computation of the 
    *              approximation. If `true`, the method will attempt to perform
    *              a complex approximation even if it is resource-intensive or
    *              otherwise unwarranted.
    *
    * @return an `Option` containing the approximate value as an `Eager` if successful, 
    *         or `None` if no approximation is available.
    */
  def approximationComplex(force: Boolean = false): Option[Eager] = None

  /**
    * Converts the approximate representation of this number into a `Double`.
    *
    * This method attempts to approximate the value of this number by invoking 
    * the `approximation` method with `force = true`. If the approximation exists, 
    * it is converted to a `Double`. If no approximation can be obtained, an 
    * `AlgebraException` is thrown to indicate a logic error.
    *
    * @return the approximate value as a `Double`.
    * @note Throws an [[com.phasmidsoftware.number.algebra.util.AlgebraException]] if no approximation can be obtained.
    */
  lazy val toDouble: Double = this match {
    case x: Complex =>
      x.complex.modulus.toNominalDouble.getOrElse(throw AlgebraException(s"Complex.toDouble: no approximation: $x"))
    case _ =>
      // NOTE: it is possible for this to recurse infinitely if approximation(true) returns `Some(this)`.
      approximate.toDouble
  }
