/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import scala.util.parsing.input.Reader

/**
  * A `MathAlgebra` whose values may carry units (#1074): `withUnit` gives a value the units written after it.
  *
  * @tparam E the type of a value.
  * @tparam U the type of a unit.
  */
trait QuantityAlgebra[E, U] extends MathAlgebra[E] {
  /**
    * The value `x` in the units `u`.
    *
    * @param x a value, as the grammar has read it: a numeral, so far without units.
    * @param u the units written after it.
    * @return the value in those units, or an invalid value.
    */
  def withUnit(x: E, u: U): E
}

/**
  * The plain grammar, in which a numeral may be followed by units, so that a calculation with quantities
  * is one formula (#1074): "9.810(5) m/s² * (16.50(5) s / (2*pi))^2".
  *
  * The units are read by `UnitsGrammar`. Three rules keep them apart from the rest of the formula:
  *  - units follow a numeral only, after at most one space (or a thin space), so "(2*pi) m" and "A1 m" do not read;
  *  - a unit symbol must end at a word boundary, not before a letter or a digit, so "3 A" is three amperes
  *    and "3 A1" is not;
  *  - units contain no whitespace, so in "16.50 s / (2*pi)" the "/" divides, while in "m/s²" it is part of the units.
  *
  * A unit symbol that begins with a digit, such as "1" or "1/s", is not read after a numeral.
  *
  * @param quantityAlgebra the algebra, which gives a value its units.
  * @param unitAlgebra     the algebra of units, which knows their symbols.
  * @tparam E the type of a value.
  * @tparam U the type of a unit.
  */
class QuantityGrammar[E, U](using quantityAlgebra: QuantityAlgebra[E, U], unitAlgebra: UnitAlgebra[U]) extends PlainGrammar[E](using quantityAlgebra) {

  /**
    * A numeral, and the units written after it, if any.
    */
  override def number: Parser[E] =
    (super.number ~ units.?) ^^ {
      case x ~ Some(u) => quantityAlgebra.withUnit(x, u)
      case x ~ None => x
    }

  /**
    * The units after a numeral: at most one space, the units, and then a word boundary.
    */
  def units: Parser[U] = Parser { in =>
    val start = if !in.atEnd && (in.first == ' ' || in.first == '\u2009') then in.rest else in
    unitsGrammar.parse(unitsGrammar.unitsParser, start) match {
      case unitsGrammar.Success(u, next) if atBoundary(next) => Success(u, next)
      case _ => Failure("expected units", in)
    }
  }

  private def atBoundary(in: Reader[Char]): Boolean =
    in.atEnd || !in.first.isLetterOrDigit

  private object unitsGrammar extends UnitsGrammar[U] {
    val unitAlgebra: UnitAlgebra[U] = new UnitAlgebra[U] {
      def symbols: Seq[String] = QuantityGrammar.this.unitAlgebra.symbols.filterNot(_.headOption.exists(_.isDigit))

      def unit(symbol: String): Option[U] = QuantityGrammar.this.unitAlgebra.unit(symbol)

      def product(a: U, b: U): U = QuantityGrammar.this.unitAlgebra.product(a, b)

      def quotient(a: U, b: U): U = QuantityGrammar.this.unitAlgebra.quotient(a, b)

      def power(u: U, n: Int): Option[U] = QuantityGrammar.this.unitAlgebra.power(u, n)
    }
  }
}
