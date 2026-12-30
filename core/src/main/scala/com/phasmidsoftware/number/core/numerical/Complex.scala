/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.{PureNumber, Radian, Representation}
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.misc.FP.*
import com.phasmidsoftware.number.core.numerical.Complex.convertToCartesian
import com.phasmidsoftware.number.core.numerical.ComplexParser

import scala.util.*

/**
  * Trait which defines the behavior of a type of Field called a Complex.
  * A Complex is a Field and also supports the various methods defined below.
  *
  */
trait Complex extends AlgebraicField {
  /**
    * @return true.
    */
  lazy val isComplex: Boolean = true

  /**
    * Method to determine the modulus of this Complex number.
    *
    * @return the modulus of this Complex.
    */
  def modulus: FuzzyNumber

  /**
    * Method to determine the argument (angle) of this Complex number.
    *
    * @return a Number (in radians).
    */
  def argument: FuzzyNumber

  /**
    * Method to determine the conjugate of this Complex number.
    *
    * @return the conjugate of this Complex.
    */
  def conjugate: Complex

  /**
    * Rotate this Complex number by pi/2 counter-clockwise (i.e. multiply by i).
    *
    * @return the value of this * i.
    */
  def rotate: Complex

  /**
    * The real part of this Complex number, whichever form it is held in.
    *
    * NOTE not `real`: `BaseComplex.real` is the first coordinate, which is the modulus of a `ComplexPolar` (#311).
    *
    * @return the real part, the x of its Cartesian form.
    */
  def realPart: FuzzyNumber = asCartesian.x

  /**
    * The imaginary part of this Complex number, whichever form it is held in.
    *
    * NOTE not `imag`: `BaseComplex.imag` is the second coordinate, which is the argument of a `ComplexPolar` (#311).
    *
    * @return the imaginary part, the y of its Cartesian form.
    */
  def imaginaryPart: FuzzyNumber = asCartesian.y

  /**
    * Method to determine what `Representation`, if there is such, this `NumberLike` object is based on.
    *
    * TODO it's more complicated than this! (#313)
    * CONSIDER having a Complex sub-type of Representation. (#232)
    *
    * @return an optional `Representation`.
    */
  def maybeRep: Option[Representation] = Some(PureNumber)

  /**
    * Method to add this Complex to another Complex.
    *
    * @param complex the other Complex.
    * @return the sum of the Complexes.
    */
  def doAdd(complex: Complex): Complex

  /**
    * Method to multiply this Complex by another Complex.
    *
    * @param complex the other Complex.
    * @return the product of the Complexes.
    */
  def doMultiply(complex: Complex): Complex

  /**
    * Method to scale this Complex by a Number.
    *
    * @param n the Number.
    * @return a Complex with the same argument as this but a different magnitude.
    */
  def numberProduct(n: FuzzyNumber): Complex

  lazy val asCartesian: ComplexCartesian = this match {
    case complex: ComplexCartesian => complex
    case complex: ComplexPolar => convertToCartesian(complex).asInstanceOf[ComplexCartesian]
  }
}

/**
  * Companion object to Complex.
  *
  */
object Complex {

  /**
    * i in Cartesian form.
    */
  val i: ComplexCartesian = ComplexCartesian(0, 1)
  /**
    * Unit Complex in Cartesian form
    */
  val unit: ComplexCartesian = ComplexCartesian(1, 0)

  def create(ro: Option[FuzzyNumber], so: Option[String], io: Option[FuzzyNumber]): Complex = {
    val real = ro getOrElse FuzzyNumber.zero
    val s = so getOrElse "+"
    val i = io getOrElse FuzzyNumber.zero
    val imag = i.negateConditional(s == "-")
//    val imag = s match {
//      case "-" => i.makeNegative
//      case _ => i
//    }
    i.rep match {
      case Radian => ComplexPolar(real, imag)
      case _ => ComplexCartesian(real, imag)
    }
  }

  /**
    * Converts a complex number in Cartesian form to its equivalent representation in polar form.
    *
    * @param c the complex number in Cartesian form. It contains real (x) and imaginary (y) components.
    * @return the complex number in polar form, represented by its magnitude and angle.
    */
  def convertToPolar(c: ComplexCartesian): Complex = c match {
    case ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.zero) =>
      ComplexPolar(FuzzyNumber.zero, FuzzyNumber.zeroR)
    case ComplexCartesian(FuzzyNumber.zero, y) =>
      ComplexPolar(y.abs, y.signum * FuzzyNumber.piBy2)
    case ComplexCartesian(x, FuzzyNumber.zero) =>
      ComplexPolar(x.abs, if (x.signum > 0) FuzzyNumber.zeroR else FuzzyNumber.pi)
    case _ =>
      val magnitude = (c.x.power(FuzzyNumber.two) doAdd c.y.power(FuzzyNumber.two)).sqrt
      ComplexPolar(magnitude, c.x `atan` c.y, 1)
  }

  /**
    * Method to convert a ComplexPolar into a ComplexCartesian.
    *
    * @param c the ComplexPolar.
    * @return the equivalent ComplexCartesian.
    */
  def convertToCartesian(complex: Complex): BaseComplex = complex match {
    case c: ComplexCartesian =>
      c
    case c: ComplexPolar =>
      ComplexCartesian(c.r `doMultiply` c.theta.cos, c.r `doMultiply` c.theta.sin)
  }

  /**
    * Method to construct a Complex from two fields, a (Number,Number)=>BaseComplex function, and an exception.
    *
    * @param a the first field.
    * @param b the second field.
    * @param f the function.
    * @param x the exception (call-by-name).
    * @return a new BaseComplex.
    */
  def apply(a: Field, b: Field, f: (FuzzyNumber, FuzzyNumber) => BaseComplex, x: => ComplexException): BaseComplex =
    recover(for (u <- a.asNumber; v <- b.asNumber) yield f(u, v))(x)

  /**
    * Method to construct a Complex from a Field, a Number, a (Number,Number)=>BaseComplex function, and an exception.
    *
    * @param a the field.
    * @param b the number.
    * @param f the function.
    * @param x the exception (call-by-name).
    * @return a new BaseComplex.
    */
  def apply(a: Field, b: FuzzyNumber, f: (FuzzyNumber, FuzzyNumber) => BaseComplex, x: => ComplexException): BaseComplex =
    recover(for (u <- a.asNumber) yield f(u, b))(x)

  /**
    * Method to construct a Complex from a Field, a Number, a (Number,Number)=>BaseComplex function, and an exception.
    *
    * @param a the number.
    * @param b the field.
    * @param f the function.
    * @param x the exception (call-by-name).
    * @return a new BaseComplex.
    */
  def apply(a: FuzzyNumber, b: Field, f: (FuzzyNumber, FuzzyNumber) => BaseComplex, x: => ComplexException): BaseComplex =
    recover(for (u <- b.asNumber) yield f(a, u))(x)

  /**
    * Constructs a BaseComplex instance using the provided number as the real part
    * and sets the imaginary part to zero.
    *
    * @param x the number representing the real part of the complex number.
    * @return a BaseComplex instance with the real part set to the provided number
    *         and the imaginary part set to zero.
    */
  def apply(x: FuzzyNumber): BaseComplex = ComplexCartesian(x, FuzzyNumber.zero)

  /**
    * Parses the given string to create a Complex object.
    *
    * @param w the string representation of a Complex number.
    * @return a Try containing the parsed Complex object, or a failure if parsing fails.
    */
  def parse(w: String): Try[Complex] = ComplexParser.parse(w)

  /**
    * Implicit class `ComplexHelper` to allow definition of `Complex` instances by Strings of the form `C"x+iy"`.
    *
    * @param sc a `StringContext`.
    */
  implicit class ComplexHelper(val sc: StringContext) extends AnyVal {
    def C(args: Any*): Complex = {
      val strings = sc.parts.iterator
      val expressions = args.iterator
      val sb = new StringBuffer()
      while (strings.hasNext) {
        val s = strings.next()
        if (s.isEmpty) {
          if (expressions.hasNext)
            sb.append(expressions.next()): Unit
          else
            throw CoreException("C: logic error: missing expression")
        }
        else
          sb.append(s): Unit
      }
      if (expressions.hasNext)
        throw CoreException(s"C: ignored: ${expressions.next()}")
      else
        Complex.parse(sb.toString) match {
          case Success(value) => value
          case Failure(x) => throw x
        }
    }
  }
}
