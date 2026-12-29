/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.core

import com.phasmidsoftware.number.algebra.util.AlgebraException
import com.phasmidsoftware.number.core.inner.Representation

import scala.language.implicitConversions

/**
  * A trait representing an object that is in some sense numerical and can be evaluated mathematically.
  * `Valuable` objects are either `Eager`, in which case they are concrete mathematical values, or
  * `Lazy` in which case they are symbolic expressions that require further evaluation (through the `materialize` method).
  *
  * The `Valuable` trait extends multiple traits, enabling it to support rendering,
  * numeric operations, normalization, exactitude, and type safety. Instances of `Valuable`
  * can be either eager or lazy in computation and can represent various structures
  * or numbers.
  */
trait Valuable extends Renderable with Numeric with Zeroable with Unitary with Exactitude with Normalizable[Valuable] with TypeSafe:

  /**
    * Renders and returns a string representation of the object.
    * By default, this is the same as `render` but it can be overridden in subclasses.
    *
    * @return a string representing the object
    */
  def show: String = render

  /**
    * Converts the current `Lazy` instance into an `Eager` instance by forcing
    * the resolution or evaluation of its underlying value.
    *
    * The `materialize` method ensures that the computation of the value represented
    * by this `Lazy` instance is completed and encapsulated within an appropriate
    * `Eager` representation. This is particularly useful in scenarios where
    * deferred computation needs to be explicitly resolved prior to further processing.
    *
    * NOTE the type here is `Valuable`, so that this package need not know the eager types (#1026). `Eager`
    * narrows it to `Eager`, as does every `Lazy` that can say so, such as `Expression`.
    *
    * @return the materialized value.
    */
  def materialize: Valuable

  /**
    * Obtains the product of this `Valuable` instance and another `Valuable` instance.
    * The behavior of the method is determined by whether the instances are of type `Lazy` or `Eager`.
    * If the provided instances do not conform to the expected types, an `AlgebraException` is thrown.
    *
    * CONSIDER using lazify (#518)
    *
    * @param other the other `Valuable` instance to compute the product with
    * @return a `Valuable` instance representing the product of this and the other instance
    * @note throws AlgebraException if the computation involves unsupported `Valuable` types
    */
  def product(other: Valuable): Valuable = (this, other) match {
    case (a: Lazy, b: Lazy) =>
      a.multiply(b)
    case (a: Lazy, b) =>
      a.multiply(a.unit(b))
    case (b, a: Lazy) =>
      a.multiply(a.unit(b))
    case _ => // NOTE `Eager` overrides this for two eager values (#1026).
      throw AlgebraException(s"product: expected Lazy/Eager values but got $this and $other")
  }

  /**
    * Obtains the sum of this `Valuable` instance and another `Valuable` instance (#517).
    * As for `product`, if either is `Lazy` the sum is `Lazy`; two `Eager` instances are added eagerly.
    *
    * @param other the other `Valuable` instance to add to this one
    * @return a `Valuable` instance representing the sum of this and the other instance
    * @note throws AlgebraException if two `Eager` instances cannot be added, such as two Euler numbers
    */
  def sum(other: Valuable): Valuable = (this, other) match {
    case (a: Lazy, b: Lazy) =>
      a.add(b)
    case (a: Lazy, b) =>
      a.add(a.unit(b))
    case (b, a: Lazy) =>
      a.unit(b).add(a)
    case _ => // NOTE `Eager` overrides this for two eager values (#1026).
      throw AlgebraException(s"sum: expected Lazy/Eager values but got $this and $other")
  }

  /**
    * Attempts to retrieve a representation based on the provided context.
    * This method evaluates whether there is an applicable representation within the given context.
    *
    * @param context the context in which the representation is evaluated.
    * @return an optional `Representation` if one qualifies under the provided context; otherwise, `None`.
    */
  def maybeRep(context: Context): Option[Representation]

/**
  * The `Lazy` trait extends the `Valuable` interface and represents an abstraction
  * for objects that are lazy in their evaluation or resolution. This trait provides
  * methods for simplification, materialization, and normalization of the underlying value.
  *
  * The key distinction of `Lazy` implementations is their support for deferred computation,
  * whereby full resolution or evaluation may not be required unless explicitly invoked.
  */
trait Lazy extends Valuable:

  override def category: String = "Lazy"

  /**
    * Simplifies the given expression or computation and returns a lazy evaluation result.
    *
    * @return a lazy evaluation result representing the simplified expression or computation
    */
  def simplify: Lazy

  /**
    * Normalizes the current `Lazy` instance to its simplest `Valuable` equivalent.
    * The method first attempts to simplify the instance using the `simplify` method.
    * If the simplified result is exact, the method materializes it and normalizes the resulting value.
    * Otherwise, the simplified value is returned as is.
    *
    * @return the simplest `Valuable` representation of this value after normalization
    */
  lazy val normalize: Valuable = {
    val simplified = simplify
    if simplified.isExact
    then simplified.materialize.normalize
    else simplified
  }

  /**
    * Multiplies this `Lazy` instance with another `Lazy` instance, producing
    * a new `Lazy` result that represents the product of the two inputs.
    *
    * @param other the `Lazy` instance to multiply with this instance
    * @return a new `Lazy` instance representing the product of the two inputs
    */
  def multiply(other: Lazy): Lazy

  /**
    * Adds another `Lazy` instance to this one, producing a new `Lazy` result
    * that represents the sum of the two inputs (#520).
    *
    * @param other the `Lazy` instance to add to this instance
    * @return a new `Lazy` instance representing the sum of the two inputs
    */
  def add(other: Lazy): Lazy

  /**
    * Transforms a value into a `Lazy` instance, allowing for deferred computation or evaluation.
    * NOTE that this method ignores `this`.
    *
    * NOTE until 1.16.0 the parameter was an `Eager` (#1026): this package no longer knows the eager types.
    *
    * @param x the value, typically an `Eager`, that is to be converted into a `Lazy` representation
    * @return a `Lazy` instance representing the deferred computation or evaluation of the input
    */
  def unit(x: Valuable): Lazy

/**
  * Object `Valuable` provides utility methods and implicit conversions related to the `Valuable` trait,
  * enabling parsing and conversion of strings to `Valuable` representations.
  */
object Valuable {

  /**
    * Implicitly converts a `Valuable` instance into its string representation.
    * This is achieved by invoking the `render` method of the `Valuable` object.
    *
    * @param v the `Valuable` instance to be converted into a `String`.
    * @return the string representation of the provided `Valuable` object, as rendered by its `render` method.
    */
  implicit def toString(v: Valuable): String = v.render

}
