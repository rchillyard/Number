/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

/**
  * Continued fractions that only the specs use. They were members of the ConFrac companion until 1.14.0 (#292).
  */
object ConFracConstants {

  /**
    * A LazyList of Long values representing an infinite sequence where each value is `1L`.
    * This sequence is continually repeated and is lazily evaluated.
    */
  val lPhi: LazyList[Long] =
    LazyList.continually(1L)

  /**
    * A lazy list that generates Euler's number continued fraction representation.
    *
    * The sequence starts with 2L and continues by iterating over nested sequences
    * of Long values, which are flattened into a single LazyList of Long.
    * Each iteration generates a sequence of three values: x, y + 2, and z,
    * where x, y, and z are elements from the previous sequence.
    */
  val lE: LazyList[Long] =
    2L #:: LazyList.iterate(Seq(1L, 2, 1)) { case Seq(x, y, z) => Seq(x, y + 2, z) }.flatten

  /**
    * A LazyList representing the continued fraction coefficients for the square root of 19.
    * The sequence is constructed with an initial term of 4 followed by a repeating cycle of [2, 1, 3, 1, 2, 8].
    */
  val lRoot19: LazyList[Long] =
    4L #:: LazyList.continually(Seq(2L, 1, 3, 1, 2, 8)).flatten

  /**
    * A LazyList of Long values starting with 1 and followed by a repeating pattern of values 1 and 2.
    *
    * This structure is formed by prepending the value 1 (`1L`) to a continuously generated LazyList
    * of alternating values 1 (`1L`) and 2 (`2`). The `LazyList.continually` creates an infinite sequence
    * of a given pattern, and the `.flatten` ensures the sequence elements are expanded into the resulting LazyList.
    *
    * The sequence is intended for generating elements of a continued fraction or a related numerical sequence.
    */
  val lRoot3: LazyList[Long] =
    1L #:: LazyList.continually(Seq(1L, 2)).flatten

  /**
    * A LazyList representing the continued fraction coefficients for the square root of 2.
    * The first element is 1, followed by a repeated sequence of 2.
    */
  val lRoot2: LazyList[Long] =
    1L #:: LazyList.continually(2L)

  /**
    * Represents the continued fraction expansion of the square root of 19 as a simple continued fraction.
    * It is constructed using the `ConFrac.simple` method with a predefined lazy list of coefficients (`lRoot19`).
    */
  val root19: ConFrac = ConFrac.simple(lRoot19)

  /**
    * A constant Continued Fraction representation of the square root of 2.
    *
    * Constructs a simple Continued Fraction (ConFrac) using a predefined
    * lazy list `lRoot2` representing the sequence of coefficients providing
    * the continued fraction expansion for the square root of 2.
    */
  val root2: ConFrac = ConFrac.simple(lRoot2)

  /**
    * A constant `ConFrac` representing the continued fraction approximation for the square root of 3.
    * Constructed as a simple continued fraction using a lazy list of integers.
    */
  val root3: ConFrac = ConFrac.simple(lRoot3)

  /**
    * Represents the golden ratio (φ) as a continued fraction.
    * This value is constructed using the `ConFrac.simple` method applied
    * to the predefined lazy list `lPhi`.
    */
  val phi: ConFrac = ConFrac.simple(lPhi)

  /**
    * A constant value representing the continued fraction for the mathematical constant *e*.
    * Defined using the `simple` construction method of the `ConFrac` class,
    * which produces a continued fraction with all "a" coefficients set to 1.
    */
  val E: ConFrac = ConFrac.simple(lE)
}
