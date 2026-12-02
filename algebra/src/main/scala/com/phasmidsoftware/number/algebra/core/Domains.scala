/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.core

import com.phasmidsoftware.number.core.inner.Rational

/**
  * Trait `R` extends `Q` and represents all Real numbers.
  *
  * It inherits the capability to be represented as a `Rational` from `Q` and adds functionality for conversion to a `Double`.
  */
trait R {
  /**
    * Converts the current instance to a Double representation.
    *
    * NOTE: this is total, and deliberately not an `Option` (#499). An `R` has a `Double`
    * representation by definition, which is why this differs from `maybeQ` below and from
    * `Q.maybeZ`: those NARROW, down towards the rationals and the integers, and narrowing can
    * fail. `asDouble` widens, and widening cannot. Every implementation returns a value.
    *
    * @return the Double value corresponding to the current instance
    */
  def asDouble: Double

  /**
    * Returns an optional instance of `Q` from this `R` value.
    *
    * @return an optional instance of `Q` representing this specified `R` value
    */
  def maybeQ: Option[Q]
}

/**
  * Trait `Q` serves as a marker for entities that can be represented as a rational number.
  *
  * It provides a method to convert the implementing instance into a `Rational` representation.
  */
trait Q extends R {

  /**
    * Converts this instance of `Q` to its corresponding rational representation.
    *
    * @return a Rational instance representing the current value
    */
  def toRational: Rational

  /**
    * Retrieves an optional instance of `Z` if it exists.
    *
    * @return an `Option[Z]` that contains a `Z` instance if it's available, or `None` if not.
    */
  def maybeZ: Option[Z]
}

/**
  * Trait `Z` represents a structure that can potentially be converted to an integer representation.
  * This abstraction can be used in scenarios where values may or may not fit within the bounds of
  * a 32-bit signed integer.
  */
trait Z extends Q {
  /**
    * Converts this instance into its integer representation.
    *
    * @return the integer value corresponding to this instance
    */
  def toInt: Int
}

/**
  * Domain C includes the set of complex numbers.
  */
trait C

/**
  * Trait `N` represents the Natural numbers, that's to say the integers from 0 to infinity.
  */
trait N extends Z {
  /**
    * Increments the current value by one and returns the resulting natural number.
    *
    * @return the incremented natural number of type N
    */
  def inc: N
}

/**
  * Trait `Circle` extends the `R` trait and represents the "circle group."
  * Values are limited to the range of -pi to pi, inclusive.
  */
trait Circle extends R
