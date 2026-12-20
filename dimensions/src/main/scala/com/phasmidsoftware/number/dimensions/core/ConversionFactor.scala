package com.phasmidsoftware.number.dimensions.core

import com.phasmidsoftware.number.algebra.eager.{Eager, InversePower, RationalNumber}
import com.phasmidsoftware.number.core.inner.Rational

/**
  * The exact factor that converts a unit to SI base units, in the form `radicand^(1/root)` (#942).
  *
  * A unit's `toSI` is an `ExactNumber`, which is rational, so it cannot hold the factor of a
  * unit such as `Foot.sqrt`, which is the square root of 381/1250.
  * This form holds every factor that products, quotients and rational powers of rational
  * scales can give, and it stays exact through each of those operations.
  *
  * Instances are created only by the companion's `apply`, which reduces the root as far as it
  * can: no `d > 1` that divides `root` leaves `radicand` a perfect `d`th power.
  * That reduced form is unique for each value, so two factors are equal if and only if their
  * values are, and equality and hashing can use the case-class members.
  *
  * @param radicand a positive `Rational`.
  * @param root     the root taken of the radicand, at least 1.
  */
case class ConversionFactor private(radicand: Rational, root: Int):

  /**
    * Multiplies this factor by another.
    *
    * @param that the other factor.
    * @return the exact product.
    */
  def *(that: ConversionFactor): ConversionFactor =
    val k = lcm(root, that.root)
    ConversionFactor(radicand.power(k / root) * that.radicand.power(k / that.root), k)

  /**
    * Divides this factor by another.
    *
    * @param that the other factor.
    * @return the exact quotient.
    */
  def /(that: ConversionFactor): ConversionFactor =
    this * that.invert

  /**
    * The reciprocal of this factor.
    */
  def invert: ConversionFactor =
    ConversionFactor(radicand.invert, root)

  /**
    * Raises this factor to a rational power.
    *
    * @param p the power, which may be negative.
    * @return the exact result, `radicand^(p.n / (root * p.d))`.
    */
  def power(p: Rational): ConversionFactor =
    ConversionFactor(radicand.power(p.n.toInt), Math.multiplyExact(root, p.d.toInt))

  /**
    * The factor as a rational, if it is one.
    */
  def maybeRational: Option[Rational] =
    Option.when(root == 1)(radicand)

  /**
    * The factor as an `Eager`: a `RationalNumber` when it is rational, otherwise an `InversePower`.
    */
  def toEager: Eager =
    if root == 1 then RationalNumber(radicand) else InversePower(root, RationalNumber(radicand))

  /**
    * The least common multiple of two positive Ints.
    */
  private def lcm(a: Int, b: Int): Int =
    Math.multiplyExact(a / BigInt(a).gcd(BigInt(b)).toInt, b)

object ConversionFactor:

  /**
    * Creates a `ConversionFactor` in its reduced form.
    *
    * @param radicand a positive `Rational`.
    * @param root     the root taken of the radicand, at least 1.
    * @return the reduced `ConversionFactor` with the value `radicand^(1/root)`.
    */
  def apply(radicand: Rational, root: Int): ConversionFactor =
    require(radicand.signum > 0, s"ConversionFactor: the radicand must be positive: $radicand")
    require(root >= 1, s"ConversionFactor: the root must be at least 1: $root")
    // Take out each prime divisor of the root while the radicand stays a perfect power of it.
    def reduce(r: Rational, k: Int, d: Int): (Rational, Int) =
      if d > k then (r, k)
      else if k % d == 0 then
        r.root(d) match
          case Some(s) => reduce(s, k / d, d)
          case None => reduce(r, k, d + 1)
      else reduce(r, k, d + 1)
    val (r, k) = reduce(radicand, root, 2)
    new ConversionFactor(r, k)

  /**
    * Creates a rational `ConversionFactor`.
    *
    * @param r a positive `Rational`.
    */
  def apply(r: Rational): ConversionFactor =
    apply(r, 1)

  /**
    * The factor of an SI unit, which is one.
    */
  val one: ConversionFactor = apply(Rational.one)
