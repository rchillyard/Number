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
    * Reads a reference: an optional sheet name and "!", then one or two upper-case letters for
    * the column and a row from 1, as in "A2", "ZZ100" or "Sheet2!A2". A sheet name is an
    * identifier: a letter or underscore, then letters, digits and underscores, all ASCII.
    *
    * NOTE a sheet name with spaces, which a spreadsheet would quote as in 'My Sheet'!A1, is not
    * read yet. Nor are rows, columns or ranges on their own.
    *
    * NOTE this scans the characters rather than matching a regular expression, which Codacy
    * flags in every new pattern (#1037).
    *
    * @param w the reference as it is written, such as "Sheet2!A2".
    * @return `Some` reference if `w` is one, otherwise `None`.
    */
  def parse(w: String): Option[CellReference] = {
    def upper(c: Char): Boolean = c >= 'A' && c <= 'Z'
    def letter(c: Char): Boolean = upper(c) || (c >= 'a' && c <= 'z') || c == '_'
    def digit(c: Char): Boolean = c >= '0' && c <= '9'
    def isSheet(s: String): Boolean = s.nonEmpty && letter(s.head) && s.tail.forall(c => letter(c) || digit(c))
    def isCell(s: String): Boolean = {
      val (column, row) = s.span(upper)
      column.length >= 1 && column.length <= 2 && row.nonEmpty && row.head != '0' && row.forall(digit)
    }
    w.indexOf('!') match {
      case -1 => Option.when(isCell(w))(CellReference(None, w))
      case k =>
        val (sheet, cell) = (w.substring(0, k), w.substring(k + 1))
        Option.when(isSheet(sheet) && isCell(cell))(CellReference(Some(sheet), cell))
    }
  }

  /**
    * The length of the longest run, from `offset` in `s`, of the characters a reference may be
    * written with: ASCII letters, digits, underscores and "!". A grammar reads that run with
    * `parse`, so that "A1+1" is read as the reference "A1" followed by "+1".
    *
    * @param s      the input.
    * @param offset where to start.
    * @return the length of the run, which may be zero.
    */
  def span(s: CharSequence, offset: Int): Int = {
    def ok(c: Char): Boolean = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' || c == '!'
    Iterator.from(offset).takeWhile(i => i < s.length && ok(s.charAt(i))).size
  }

  /**
    * References in the order they are written: by sheet, with no sheet first, then by cell.
    */
  given Ordering[CellReference] = Ordering.by(r => (r.sheet, r.cell))
}
