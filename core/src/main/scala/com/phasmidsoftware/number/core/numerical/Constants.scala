/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{Rational, Value}

/**
  * Definitions of constant fields.
  */
object Constants {
  /**
    * Represents the constant value of one as a `RealField` number.
    * This is equivalent to the numerical value 1 in mathematical terms.
    */
  lazy val one: RealField = RealField(FuzzyNumber.one)
  
  /**
    * Represents the negative of the `one` field element.
    *
    * This value is computed by applying the unary `-` operation on the `one` element,
    * resulting in the additive inverse of the `one` field.
    *
    * Provides a convenient symbolic representation for the value `-1` within the context
    * of the `Field` trait.
    */
  lazy val minusOne: Field = -one
  
  /**
    * A constant representing the value 2 as a `RealField`.
    *
    * The `RealField` instance is created using the `Number.two` value. This
    * is part of the mathematical constants defined in `Constants`.
    */
  lazy val two: RealField = RealField(FuzzyNumber.two)
  
  /**
    * Represents the mathematical constant three as a `RealField` number.
    */
  lazy val three: RealField = RealField(FuzzyNumber.three)
  
  /**
    * Represents the mathematical constant 10 as a `RealField` number.
    */
  lazy val ten: RealField = RealField(FuzzyNumber.ten)
  
  /**
    * Represents the constant value of one-half (0.5) as a `RealField`.
    *
    * This value is derived from `Number.half`.
    * It is a predefined value within the `Constants` class and can be used
    * in mathematical computations requiring the value of 1/2.
    */
  lazy val half: RealField = RealField(FuzzyNumber.half)
  
  /**
    * Represents the constant zero as a `RealField` type.
    * Zero is the additive identity in the arithmetic context.
    */
  lazy val zero: RealField = RealField(FuzzyNumber.zero)
  
  /**
    * Represents positive infinity in the domain of real numbers.
    *
    * This value is of type `RealField` and is constructed using a `Number` encapsulating a `Rational.infinity`.
    * It is a constant member of the `Constants` class and indicates the concept of unbounded growth in mathematics.
    */
  lazy val infinity: RealField = RealField(FuzzyNumber(Rational.infinity))
  
  /**
    * A predefined constant representing negative infinity as a real number.
    * This is constructed using a `Number` wrapping the rational representation of negative infinity.
    */
  lazy val negInfinity: RealField = RealField(FuzzyNumber(Rational.infinity.negate))
  
  /**
    * Represents the mathematical constant π (pi) as a `RealField` object.
    * π is the ratio of the circumference of a circle to its diameter,
    * approximately equal to 3.14159.
    */
  lazy val pi: RealField = RealField(FuzzyNumber.pi)
  
  /**
    * A constant representing the mathematical value 2π (two times pi).
    * This value is useful in various calculations, especially those
    * involving circular or periodic phenomena, such as trigonometry
    * and geometry.
    *
    * The value is stored as a `RealField` number wrapping the predefined
    * constant `Number.twoPi`.
    */
  lazy val twoPi: RealField = RealField(FuzzyNumber.twoPi)
  
  /**
    * Represents the mathematical constant π/2 as a RealField number.
    * π/2, also known as pi over two, is half the value of π, commonly used in trigonometric calculations.
    */
  lazy val piBy2: RealField = RealField(FuzzyNumber.piBy2)
  
  /**
    * Represents the mathematical expression equivalent to \( \pi/2 + \pi \).
    * Combines the predefined mathematical fields `piBy2` and `pi` using the addition operation defined in the `Field` trait.
    *
    * This value is a constant and belongs to the `Constants` class.
    */
  lazy val piBy2Times3: Field = FuzzyNumber.piBy2 `add` pi
  
  /**
    * Represents the value of π/4 (quarter of π) as a `RealField` object.
    *
    * This value is derived using the constant `piBy4` from the `Number` class
    * and wrapped as an instance of `RealField`, which is a specific subclass of `Field`.
    *
    * It can be used in mathematical computations involving π/4.
    */
  lazy val piBy4: RealField = RealField(FuzzyNumber.piBy4)
  
  /**
    * Represents the mathematical constant π/3 as a `RealField` type.
    *
    * This constant is defined for calculations involving the value of π (pi) divided by 3,
    * which corresponds to an angle of 60 degrees in radians.
    */
  lazy val piBy3: RealField = RealField(FuzzyNumber.piBy3)
  
  /**
    * Represents the mathematical constant π (pi) as a `RealField` value.
    */
  //noinspection NonAsciiCharacters
  lazy val `𝛑`: RealField = RealField(FuzzyNumber.`𝛑`)
  
  /**
    * Represents the mathematical constant e (Euler's number, approximately 2.718),
    * encapsulated as a `RealField` value.
    */
  lazy val e: RealField = RealField(FuzzyNumber.e)
  
  /**
    * A pre-defined constant for the imaginary unit `i`, which represents the
    * square root of -1. This is a standard component of complex numbers
    * used in fields involving imaginary and real number computations.
    */
  lazy val i: RealField = RealField(FuzzyNumber.i)
  
  /**
    * Exact value of iPi.
    */
  lazy val iPi: Complex = ComplexCartesian(0, FuzzyNumber.pi)

  /**
    * Represents a constant Field value of "Not a Number" (NaN).
    * NaN is used to signify an undefined or unrepresentable value, especially
    * in numerical computations that result in invalid operations like division by zero
    * or operations involving undefined values.
    *
    * This value is of type RealField and wraps the predefined NaN value from the Number type.
    */
  lazy val NaN: Field = RealField(FuzzyNumber.NaN)

  /**
    * Represents the square root of 2 as a field constant.
    * CONSIDER making this a Complex. (#315)
    *
    * This value is particularly useful in mathematical computations where the
    * irrational constant √2 is required, expressed within the `Field` type system.
    */
  lazy val root2: Field = RealField(FuzzyNumber.root2)
  
  /**
    * Represents the constant value √3 encapsulated as a `Field` in the mathematical context.
    *
    * Utilizes the `RealField` implementation of `Field` to create the square root of 3 (`√3`).
    *
    * This constant can be used in various mathematical computations that involve fields.
    */
  lazy val root3: Field = RealField(FuzzyNumber.root3)
  
  /**
    * Represents the square root of 5 as a constant value, conforming to the `Field` type.
    * This value is defined as a member of the `Constants` class and provides numeric and algebraic operations
    * as supported by the `Field` trait.
    */
  lazy val root5: Field = RealField(FuzzyNumber.root5)
  
  /**
    * Exact value of the Complex Number ±√2
    */
  lazy val root2s: Field = ComplexPolar(FuzzyNumber.root2, FuzzyNumber.zeroR, 2)

  import com.phasmidsoftware.number.core.numerical.FuzzyNumber.~

  /**
    * [[https://en.wikipedia.org/wiki/Euler–Mascheroni_constant]].
    *
    * NOTE this knows gamma to SIXTEEN places, and that is correct here rather than a shortfall.
    * `core.numerical` carries fuzz on a `Double` by #682's invariant, so `RealField(gammaDigits)` keeps the
    * `Double` nearest to those fifty places and states half an ULP of it. **If you want gamma to
    * fifty places, use `algebra.eager.Real.𝛾`**, whose value is a `Rational` and whose exactness
    * is a separate field, so it can hold a measurement to as many places as were measured; or
    * `expression.expr.EulerMascheroni`, which is that constant named.
    *
    * The two differ by about 1E-17, which is outside the fuzz either of them states, so they are
    * not interchangeable and this is the one to reach for only when you are working in `core`.
    * That nothing said so was #689's item 2, and saying it is how that issue closes (#689).
    */
  lazy val gamma: RealField = RealField(gammaDigits)

  /**
    * Gravitational Constant: 6.67430(15)E-11
    * [[https://en.wikipedia.org/wiki/Gravitational_constant]]
    */
  lazy val G: RealField = RealField(gDigits)

  /**
    * [[https://en.wikipedia.org/wiki/Fine-structure_constant]]
    */
  lazy val alpha: RealField = RealField(0.0072973525693 ~ 11) // (dimensionless)

  /**
    * [[https://en.wikipedia.org/wiki/Avogadro_constant]] (exact)
    */
  lazy val avagadro: RealField = RealField("6.0221407600E23")

  /**
    * [[https://en.wikipedia.org/wiki/Boltzmann_constant]] (exact).
    */
  lazy val boltzmann: RealField = RealField(boltzmannDigits)

  /**
    * [[https://en.wikipedia.org/wiki/Planck_constant]] (exact).
    */
  lazy val planck: RealField = RealField("6.6260701500E-34") // J Hz ∧ -1

  /**
    * [[https://en.wikipedia.org/wiki/Speed_of_light]] (exact).
    */
  lazy val c: RealField = RealField("299792458") // m sec ∧ -1

  /**
    * [[https://en.wikipedia.org/wiki/Proton-to-electron_mass_ratio]]
    */
  lazy val mu: RealField = RealField(1836.15267343 ~ 11) // (dimensionless)

  /**
    * A lazy val that represents a cache of predefined constants in physics and mathematics,
    * where each constant's nominal value is used as the key, and the constant itself is the value.
    *
    * The constants included in this collection are: one, minusOne, zero, two, half, infinity,
    * negInfinity, gamma, G, alpha, avagadro, boltzmann, planck, c, and mu.
    *
    * The mapping is achieved by iterating over the sequence of constant values, extracting their
    * nominalValue, and associating it with the respective constant.
    *
    * This value is evaluated lazily, ensuring that the computation to construct the map is deferred
    * until it is accessed for the first time.
    */
  lazy val pureConstants: Map[Value, RealField] = Seq(one, minusOne, zero, two, half, infinity, negInfinity, gamma, G, alpha, avagadro, boltzmann, planck, c, mu) map {
    case x: RealField => x.x.nominalValue -> x
  } to Map

  // NOTE these four were `sPhi`, `sGamma`, `sG` and `sBoltzmann` until 1.13.0. Everywhere else an
  // s-name is a symbol the library writes (`Notation.sPhi` is the bold phi), so these, which are
  // decimal VALUES, are named for what they hold (#770).

  /**
    * A string representation of the golden ratio (φ) with high precision.
    * The value is truncated to 104 decimal places.
    * From [[https://oeis.org/A001622]]
    */
  lazy val phiDigits = "1.61803398874989484820458683436563811772030917980576286213544862270526046281890244970720720418939113748475"
  lazy val gammaDigits = "0.57721566490153286060651209008240243104215933593992*"
  lazy val gDigits = "6.67430(15)E-11" // m ∧ 3 kg ∧ -1 s ∧ -2
  lazy val boltzmannDigits = "1380649.E-29" // J K ∧ -1
}
