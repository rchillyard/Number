package com.phasmidsoftware.number.parse

import com.phasmidsoftware.number.algebra.grammar.{UnitAlgebra, UnitsGrammar}
import com.phasmidsoftware.number.dimensions.core.*

import scala.util.Try

/**
  * Parses unit expressions into the dimensions module's `Unit`s: basic SI units, common derived units,
  * powers, products and quotients.
  *
  * NOTE until 1.15.0 this held the grammar itself, building `Unit`s directly. The grammar is now
  * `UnitsGrammar`, generic over what it builds, in algebra.grammar beside the other grammars, and this is
  * the wiring: `UnitsParser.unitIsUnitAlgebra` is the `UnitAlgebra` for `Unit`s (#793).
  */
trait UnitsParser extends UnitsGrammar[Unit[?]] {

  type PhysicalUnit[D <: Dimension] = com.phasmidsoftware.number.dimensions.core.Unit[D]

  /**
    * @return the algebra of the dimensions module's units.
    */
  def unitAlgebra: UnitAlgebra[Unit[?]] = UnitsParser.unitIsUnitAlgebra

  /**
    * Parses the given input string into a unit of measurement or returns an error.
    *
    * @param input the input string representing a unit expression
    * @return `Right` with the parsed unit, or `Left` with a `ParseError`
    */
  def parseUnit(input: String): Either[ParseError, Unit[?]] =
    // #921: an action can still throw (a caret power too large for an Int), so catch it here.
    // NOTE scala.util is spelled out because the parsers' own Success and Failure are in scope.
    Try(parseAll(unitsParser, input)) match {
      case scala.util.Success(Success(u, _)) => Right(u)
      case scala.util.Success(f: NoSuccess) => Left(UnitError(f.msg))
      case scala.util.Failure(e) => Left(UnitError(e.getMessage))
    }
}

object UnitsParser extends UnitsParser {
  def parse(input: String): Either[ParseError, Unit[?]] = parseUnit(input)

  /**
    * The `UnitAlgebra` for the dimensions module's `Unit`s: the symbols are those of `unitRegistry`, and
    * the powers are those that the grammar writes as superscripts, 2, 3, -1, -2 and -3. Any other power
    * is unsupported, as it was when the grammar threw for it.
    */
  given unitIsUnitAlgebra: UnitAlgebra[Unit[?]] with {
    def symbols: Seq[String] = unitRegistry.keys.toSeq

    def unit(symbol: String): Option[Unit[?]] = unitRegistry.get(symbol)

    def product(a: Unit[?], b: Unit[?]): Unit[?] = a * b

    def quotient(a: Unit[?], b: Unit[?]): Unit[?] = a / b

    def power(u: Unit[?], n: Int): Option[Unit[?]] = n match {
      case 2 => Some(u.squared)
      case 3 => Some(u.cubed)
      case -1 => Some(u.invert)
      case -2 => Some(u.squared.invert)
      case -3 => Some(u.cubed.invert)
      case _ => None
    }
  }
}
