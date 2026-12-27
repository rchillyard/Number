/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.core

/**
  * A reference to a value defined outside an expression, such as a spreadsheet cell (#1037).
  *
  * The library does not know what the reference refers to. Whoever parses a formula that contains
  * one supplies a `CellReference.Resolver`, which looks it up, and the expression asks the resolver
  * for its value each time it is evaluated.
  *
  * @param sheet the name of the sheet the cell is on, if it was given, as in "Sheet2!A2".
  * @param cell  the cell, as in "A2": one or two upper-case letters for the column, then the row.
  */
case class CellReference(sheet: Option[String], cell: String) extends Renderable {

  /**
    * @return the reference as it is written: "A2", or "Sheet2!A2" where a sheet is given.
    */
  lazy val render: String = sheet.fold(cell)(s => s"$s!$cell")
}

object CellReference {

  /**
    * Looks up the value of a reference, or `None` where it has none.
    * The value may itself be lazy, such as the formula in another cell.
    */
  type Resolver = CellReference => Option[Valuable]

  /**
    * The resolver that finds nothing: every reference is unresolved.
    */
  val unresolved: Resolver = _ => None

  /**
    * A reference with no sheet.
    *
    * @param cell the cell, as in "A2".
    * @return a `CellReference`.
    */
  def apply(cell: String): CellReference = CellReference(None, cell)

  /**
    * A reference as the grammars read it: an optional sheet name and "!", then one or two
    * upper-case letters for the column and a row from 1, as in "A2", "ZZ100" or "Sheet2!A2".
    *
    * NOTE the sheet name is an identifier; a name with spaces, which a spreadsheet would quote
    * as in 'My Sheet'!A1, is not read yet. Nor are rows, columns or ranges on their own.
    */
  val pattern: scala.util.matching.Regex = """([A-Za-z_][A-Za-z0-9_]*!)?[A-Z]{1,2}[1-9][0-9]*""".r

  /**
    * Reads a reference written as `pattern` matches it.
    *
    * @param w the reference as it is written, such as "Sheet2!A2".
    * @return `Some` reference if `w` is one, otherwise `None`.
    */
  def parse(w: String): Option[CellReference] =
    Option.when(pattern.matches(w)) {
      w.lastIndexOf('!') match {
        case -1 => CellReference(None, w)
        case k => CellReference(Some(w.substring(0, k)), w.substring(k + 1))
      }
    }

  /**
    * References in the order they are written: by sheet, with no sheet first, then by cell.
    */
  given Ordering[CellReference] = Ordering.by(r => (r.sheet, r.cell))
}
