/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.core

/**
  * Represents an entity that can be negated, producing a new instance that
  * is considered to be the logical or mathematical negation of the current instance.
  * `Scalar` and `Solution` extend it; `Structure` does not, because `Exponential` and `InversePower`
  * have no negation of their own kind (#497).
  */
trait Negatable[T]:

  /**
    * Returns a new instance of `T` that is the negation of the current instance.
    *
    * @return a `Structure` representing the negation of this instance
    */
  def negate: T

