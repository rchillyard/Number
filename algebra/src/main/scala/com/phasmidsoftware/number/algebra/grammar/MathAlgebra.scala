/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import algebra.ring.Field
import com.phasmidsoftware.number.algebra.core.CellReference
import com.phasmidsoftware.number.algebra.eager.Eager

/**
  * The constructors that the infix grammar calls to build its result (#774).
  *
  * A grammar written against this trait, such as `LaTeXGrammar`, decides what the input says;
  * an instance decides what to build from it. The syntax stays in the grammar: a difference
  * is a sum with a negation, a quotient a product with a reciprocal, and `\tan` a sine times
  * the reciprocal of a cosine. Everything that is a decision about the result type belongs to
  * the instance.
  *
  * It is used as a typeclass (#780). A type with one canonical instance, as `Expression` has,
  * declares it as a `given` in its companion, where implicit scope finds it. A type with several,
  * as `String` has (one rendering for each surface syntax), declares none, and each is passed
  * explicitly with `using`.
  *
  * @tparam E the type of the result.
  */
trait MathAlgebra[E] {

  /**
    * A numeral without a suffix.
    * An instance may recognize it as one of its named constants, such as zero or one.
    *
    * @param x the value of the numeral.
    * @return the result for the numeral.
    */
  def number(x: Eager): E

  /**
    * A numeral with a unit suffix: a percentage or an angle in degrees.
    * An instance keeps it as it is, without recognizing it as a named constant.
    *
    * @param x the value of the numeral, already in its unit.
    * @return the result for the numeral.
    */
  def literal(x: Eager): E

  /**
    * A numeral that the grammar matched but could not read as a value.
    *
    * @param message a description of the numeral.
    * @return the result for an invalid numeral.
    */
  def invalid(message: String): E

  /** The constant pi. */
  def pi: E

  /** Euler's number, e. */
  def e: E

  /**
    * The golden ratio, phi. By default this runs `Program.golden` in this algebra, so the formula
    * is written once (#786). Override it only where there is a better representation of phi
    * itself, such as a symbol or an exact root, and test the override against the program.
    */
  def phi: E = Program.golden(using this)

  /**
    * The conjugate of the golden ratio, psi. By default this runs `Program.goldenConjugate`; see `phi`.
    */
  def psi: E = Program.goldenConjugate(using this)

  /** The Euler-Mascheroni constant, gamma. */
  def gamma: E

  /** One half. */
  def half: E

  /** Infinity. */
  def infinity: E

  /** The imaginary unit, i. */
  def i: E

  /** The sum a + b. */
  def sum(a: E, b: E): E

  /** The product a times b. */
  def product(a: E, b: E): E

  /** a raised to the power b. */
  def power(a: E, b: E): E

  /** The negation of x. */
  def negate(x: E): E

  /** The reciprocal of x. */
  def reciprocal(x: E): E

  /** The square root of x. */
  def squareRoot(x: E): E

  /** The sine of x. */
  def sine(x: E): E

  /** The cosine of x. */
  def cosine(x: E): E

  /** The natural logarithm of x. */
  def ln(x: E): E

  /** e raised to the power x. */
  def exp(x: E): E

  /** The hyperbolic sine of x. */
  def sinh(x: E): E

  /** The hyperbolic cosine of x. */
  def cosh(x: E): E

  /**
    * A reference to a value defined outside the expression, such as the cell "A2" or "Sheet2!A2" (#1037).
    *
    * By default an algebra cannot represent one, so this is `invalid`. An algebra that can, such
    * as the one for `Expression`, or a rendering, overrides it.
    *
    * @param r the reference.
    * @return the result for the reference.
    */
  def reference(r: CellReference): E = invalid(s"cannot represent the cell reference ${r.render}")

  /**
    * A named sequence: "primes" or "fibonacci" (#1101).
    *
    * By default an algebra cannot represent one, so this is `invalid`, as for `reference`.
    *
    * @param name the name.
    * @return the result for the sequence.
    */
  def sequence(name: String): E = invalid(s"cannot represent the sequence $name")

  /**
    * The convergents of the continued fraction of x, a sequence (#1101).
    *
    * By default an algebra cannot represent one, so this is `invalid`, as for `reference`.
    *
    * @param x the value.
    * @return the result for the sequence.
    */
  def convergents(@scala.annotation.unused x: E): E = invalid("cannot represent a sequence of convergents")

  /**
    * A function of a sequence s and a whole number n (#1101): "term", the nth term from 1; "sum", the sum
    * of the first n terms; "bound", the error bound of the nth term of a sequence of convergents; and
    * "take", the first n terms, which is a sequence.
    *
    * By default an algebra cannot represent one, so this is `invalid`, as for `reference`.
    *
    * @param f the function.
    * @param s the sequence.
    * @param n the whole number.
    * @return the result for the function.
    */
  def sequenceFunction(f: String, @scala.annotation.unused s: E, @scala.annotation.unused n: E): E = invalid(s"cannot represent $f of a sequence")

  /**
    * The Taylor series of the function f about a, at x (#1113): f is "sin", "cos" or "exp".
    *
    * By default an algebra cannot represent one, so this is `invalid`, as for `reference`.
    *
    * @param f the function.
    * @param a the point the series is about.
    * @param x the point it is at.
    * @return the result for the series.
    */
  def taylor(f: String, @scala.annotation.unused a: E, @scala.annotation.unused x: E): E = invalid(s"cannot represent the Taylor series of $f")

  /**
    * The series whose terms are those of the sequence s (#1113).
    *
    * By default an algebra cannot represent one, so this is `invalid`, as for `reference`.
    *
    * @param s the sequence.
    * @return the result for the series.
    */
  def series(@scala.annotation.unused s: E): E = invalid("cannot represent a series")
}

object MathAlgebra {

  /**
    * What a field does not give a `MathAlgebra`: the constants and the elementary functions (#781).
    *
    * @param pi         the constant pi.
    * @param e          Euler's number.
    * @param gamma      the Euler-Mascheroni constant.
    * @param infinity   infinity.
    * @param i          the imaginary unit.
    * @param squareRoot the square root.
    * @param power      a raised to the power b.
    * @param sine       the sine.
    * @param cosine     the cosine.
    * @param ln         the natural logarithm.
    * @param exp        e raised to the power x.
    * @param sinh       the hyperbolic sine.
    * @param cosh       the hyperbolic cosine.
    * @tparam E the type of the result.
    */
  case class Elementary[E](pi: E, e: E, gamma: E, infinity: E, i: E,
                           squareRoot: E => E, power: (E, E) => E,
                           sine: E => E, cosine: E => E, ln: E => E, exp: E => E, sinh: E => E, cosh: E => E)

  /**
    * A `MathAlgebra` for any type with a `Field`, given its elementary constants and functions (#781).
    *
    * The field gives sum, product, negate and reciprocal, and one half. Phi and psi are
    * `MathAlgebra`'s defaults, which run `Program.golden` and `Program.goldenConjugate` (#786). The
    * rest is in `elementary`, along with how to read a numeral and how to represent one that
    * cannot be read.
    *
    * NOTE the field is typelevel's `algebra.ring.Field`, which the library's eager types already
    * implement, and not spire's (#784).
    *
    * @param fromEager  how to read a numeral.
    * @param fail       how to represent a numeral that cannot be read.
    * @param elementary the constants and functions a field does not give.
    * @tparam E the type of the result.
    * @return a `MathAlgebra[E]`.
    */
  def fromField[E](fromEager: Eager => E, fail: String => E, elementary: Elementary[E])(using f: Field[E]): MathAlgebra[E] =
    new MathAlgebra[E] {
      def number(x: Eager): E = fromEager(x)
      def literal(x: Eager): E = fromEager(x)
      def invalid(message: String): E = fail(message)
      val pi: E = elementary.pi
      val e: E = elementary.e
      val half: E = f.reciprocal(f.fromInt(2))
      val gamma: E = elementary.gamma
      val infinity: E = elementary.infinity
      val i: E = elementary.i
      def sum(a: E, b: E): E = f.plus(a, b)
      def product(a: E, b: E): E = f.times(a, b)
      def power(a: E, b: E): E = elementary.power(a, b)
      def negate(x: E): E = f.negate(x)
      def reciprocal(x: E): E = f.reciprocal(x)
      def squareRoot(x: E): E = elementary.squareRoot(x)
      def sine(x: E): E = elementary.sine(x)
      def cosine(x: E): E = elementary.cosine(x)
      def ln(x: E): E = elementary.ln(x)
      def exp(x: E): E = elementary.exp(x)
      def sinh(x: E): E = elementary.sinh(x)
      def cosh(x: E): E = elementary.cosh(x)
    }

  /**
    * The eager `MathAlgebra` over `Double`, built by `fromField` from typelevel's `Field[Double]`
    * and `java.lang.Math` (#781).
    *
    * NOTE it is not a `given`. It is partial: `Double` has no imaginary unit, so `i` is NaN, as is
    * an invalid numeral, and a numeral is read through `Eager.maybeDouble`.
    */
  val double: MathAlgebra[Double] = {
    given Field[Double] = new algebra.instances.DoubleAlgebra
    // NOTE the Euler-Mascheroni constant to the precision of a Double.
    val eulerGamma = 0.5772156649015329
    fromField[Double](_.maybeDouble.getOrElse(Double.NaN), _ => Double.NaN,
      Elementary(math.Pi, math.E, eulerGamma, Double.PositiveInfinity, Double.NaN,
        math.sqrt, math.pow, math.sin, math.cos, math.log, math.exp, math.sinh, math.cosh))
  }
}
