/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.eager.{Angle, Eager, Number, RationalNumber}
import com.phasmidsoftware.number.algebra.util.LatexRenderer.{latexCdot, latexE, latexGamma, latexInfinity, latexPhi, latexPi, latexPsi}
import com.phasmidsoftware.number.core.inner.Notation.{sCosh, sCosine, sDegree, sExp, sGamma, sHalf, sI, sInfinity, sLn, sPhi, sPsi, sReciprocal, sSine, sSinh, sSquareRoot}
import com.phasmidsoftware.number.core.inner.{Lexicon, Rational}
import com.phasmidsoftware.number.core.parse.Spellings

import scala.util.Try
import scala.util.parsing.combinator.RegexParsers

/**
  * The grammar of LaTeX-style mathematical expressions, generic over what a parse builds (#774).
  *
  * Each action calls `algebra` rather than constructing a result itself, so the grammar needs
  * only core and the LaTeX names beside it in algebra. The parse module's `LaTeXParser` is this
  * grammar with the `Expression` instance.
  *
  * The algebra is a `using` parameter (#780): `Expression`'s is found in implicit scope, and a
  * non-canonical one, such as a rendering to `String`, is passed explicitly.
  *
  * @param algebra the constructors for the result.
  * @tparam E the type of the result.
  */
class LaTeXGrammar[E](using algebra: MathAlgebra[E]) extends RegexParsers with Spellings with CellReferenceParsers {

  // Whitespace is handled explicitly via the `ws` parser (matching the
  // original FastParse NoWhitespace behaviour).
  override val skipWhitespace: Boolean = false

  /**
    * Parses a mathematical expression from the provided input string.
    *
    * @param input the string containing the mathematical expression to be parsed
    * @return a `ParseResult[E]`; callers should match on `Success` / `NoSuccess`
    */
  def parse(input: String): ParseResult[E] =
    parseAll(expr, input)

  /**
    * Why `input` does not parse, in the user's terms and with its place (#1087), or `None` where it does.
    *
    * @param input the formula.
    * @return an optional `Diagnosis`.
    */
  def diagnose(input: String): Option[Diagnosis] = parse(input) match {
    case NoSuccess(m, next) => Some(Diagnosis(input, next.offset, m))
    case _ => None
  }

  // ── Whitespace ────────────────────────────────────────────────────────────

  private def ws: Parser[Unit] = "[ \t\n]*".r ^^^ ()

  // ── Primitives ────────────────────────────────────────────────────────────

  // NOTE the unsigned numeral is `Numeral`'s, shared with `PlainGrammar` (#779). This grammar does
  // not skip whitespace, so there is none to skip before it.
  private def numeral: Parser[String] = Parser { in =>
    Numeral.numeral(in) match {
      case Numeral.Success(w, next) => Success(w, next)
      case _ => Failure("expected a numeral", in)
    }
  }

  private def unitSuffix: Parser[String] = s"[%$sDegree]".r

  // The exponent of "\times 10^{-12}" or "\times 10^3", where the numeral before it has none (#176).
  private def scientific: Parser[String] = {
    val exponent = "[+-]?[0-9]+".r ^^ (_.stripPrefix("+"))
    ws ~> """\times""" ~> ws ~> "10" ~> ws ~> "^" ~> ws ~> (("{" ~> ws ~> exponent <~ ws <~ "}") | exponent)
  }


  // ── Number ────────────────────────────────────────────────────────────────

  // NOTE a numeral that core cannot read, such as "1e3" (core wants "1.0e3"), used to throw out of
  // `parse`, because `Eager.apply` throws (#779). Without a suffix it now fails to parse, as in
  // `PlainGrammar`; with one it is `invalid`, as an unreadable percentage already was.
  // NOTE a numeral followed by \times 10^{n} is one number in scientific notation, as RationalNumber's
  // LaTeX writes a very small or large decimal: 6.62607015 \times 10^{-34} (#769). It is read back as the
  // numeral 6.62607015E-34 (#176). Any other \times is a product.
  def number: Parser[E] =
    ("-".? ~ numeral ~ scientific.? ~ unitSuffix.?) >> {
      case sign ~ w ~ maybeExponent ~ unitPart =>
        val mantissa = maybeExponent.fold(w)(_ => if w.contains('.') then w else w + ".0")
        val numStr = sign.getOrElse("") + mantissa + maybeExponent.fold("")("E" + _)
        def invalid = algebra.invalid(s"unable to parse LaTeX: $numStr${unitPart.getOrElse("")}")
        unitPart match {
          case Some("%") =>
            success(Rational.parse(numStr).toOption.fold(invalid)(r => algebra.literal(RationalNumber.percentage(r))))
          case Some(`sDegree`) =>
            success(Try(Eager(numStr)).toOption.collect { case n: Number => algebra.literal(Angle.degrees(n)) }.getOrElse(invalid))
          case _ =>
            Try(Eager(numStr)).fold(_ => failure(s"not a number core can read: $numStr"), x => success(algebra.number(x)))
        }
    }

  // ── Math symbols ──────────────────────────────────────────────────────────

  // NOTE each constant is accepted in the spellings the library writes -- its LaTeX name from
  // LatexRenderer and its Unicode symbol from Notation -- and in the alternatives declared here,
  // which are accepted but never written: "\e", "\phi" and the \mathrm forms here (#766), and the
  // spellings every parser shares, such as the Greek letter "π", from Lexicon (#772).
  private def mathSymbol: Parser[E] =
    (latexPi ^^^ algebra.pi) |
      ("""\mathrm{\pi}""" ^^^ algebra.pi) |
      (anyOf(Lexicon.piSymbols) ^^^ algebra.pi) |
      ("""\e""" ^^^ algebra.e) |
      (latexE ^^^ algebra.e) |
      (latexPhi ^^^ algebra.phi) |
      ("""\phi""" ^^^ algebra.phi) |
      ("""\mathrm{\phi}""" ^^^ algebra.phi) |
      (sPhi ^^^ algebra.phi) |
      (latexPsi ^^^ algebra.psi) |
      ("""\mathrm{\psi}""" ^^^ algebra.psi) |
      (sPsi ^^^ algebra.psi) |
      (latexGamma ^^^ algebra.gamma) |
      (sGamma ^^^ algebra.gamma) |
      (sHalf ^^^ algebra.half) |
      (latexInfinity ^^^ algebra.infinity) |
      (sInfinity ^^^ algebra.infinity) |
      (sI ^^^ algebra.i) // imaginary unit — must be last to avoid prefix conflicts

  // ── Fraction ──────────────────────────────────────────────────────────────

  def frac: Parser[E] =
    (("""\frac""" | """\tfrac""") ~> ws ~> ("{" ~> ws ~> expr <~ ws <~ "}") ~
      (ws ~> "{" ~> ws ~> expr <~ ws <~ "}")) ^^ {
      case num ~ den => quotient(num, den)
    }

  // ── Square root ───────────────────────────────────────────────────────────

  def sqrt: Parser[E] =
    (("""\sqrt""" ~> ws ~> "{" ~> ws ~> expr <~ ws <~ "}") |
      (sSquareRoot ~> ws ~> atom)) ^^ algebra.squareRoot

  // ── Power ─────────────────────────────────────────────────────────────────

  private def power: Parser[E] =
    (atom ~ (ws ~> anyOf(Lexicon.power) ~> ws ~> powerExponent).?) ^^ {
      case base ~ Some(exp) => algebra.power(base, exp)
      case base ~ None => base
    }

  private def powerExponent: Parser[E] =
    ("{" ~> ws ~> expr <~ ws <~ "}") | atom

  // ── Unary ─────────────────────────────────────────────────────────────────

  // NOTE a leading minus binds looser than a power, so -2^2 is -(2^2), as in PlainGrammar (#776).
  // It used to negate the atom and then raise that to the power, making -2^2 = (-2)^2 = 4.
  private def unary: Parser[E] =
    ("-" ~> unary ^^ algebra.negate) | power

  // ── Functions ─────────────────────────────────────────────────────────────

  // NOTE the order matters: "sinh" and "cosh" must be tried before "sin" and "cos".
  private def function: Parser[E] = {
    val fnName: Parser[E => E] =
      (sSinh ^^^ algebra.sinh) |
        (sCosh ^^^ algebra.cosh) |
        (sSine ^^^ algebra.sine) |
        (sCosine ^^^ algebra.cosine) |
        ("tan" ^^^ tangent) |
        (sLn ^^^ algebra.ln) |
        (sExp ^^^ algebra.exp) |
        (sReciprocal ^^^ algebra.reciprocal) |
        ("neg" ^^^ algebra.negate)
    val fnArg: Parser[E] =
      ("{" ~> ws ~> expr <~ ws <~ "}") | atom
    ("\\" ~> fnName ~ (ws ~> fnArg)) ^^ {
      case f ~ x => f(x)
    }
  }

  // ── Atoms ─────────────────────────────────────────────────────────────────

  private def atom: Parser[E] = number | symbolicAtom

  private def symbolicAtom: Parser[E] =
    function |
      reference |
      mathSymbol |
      frac |
      sqrt |
      ("(" ~> ws ~> expr <~ ws <~ ")")

  // NOTE a cell reference is a name, so it is set upright: "\mathrm{A2}" or "\mathrm{Sheet2!A2}" (#1037).
  // It does not clash with "\mathrm{e}" or "\mathrm{\pi}", which are not references.
  private def reference: Parser[E] =
    ("""\mathrm{""" ~> cellReference <~ "}") ^^ algebra.reference

  // ── Implicit multiplication ───────────────────────────────────────────────

  private def implicitMul: Parser[E] =
    (unary ~ (symbolicAtom ~ (ws ~> anyOf(Lexicon.power) ~> ws ~> powerExponent).?).*) ^^ {
      case first ~ rest =>
        if (rest.isEmpty) first
        else (first +: rest.map {
          case base ~ Some(exp) => algebra.power(base, exp)
          case base ~ None => base
        }).reduce(algebra.product)
    }

  // ── Term (explicit * and /) ───────────────────────────────────────────────

  private def term: Parser[E] = {
    val operator: Parser[(E, E) => E] =
      ("*" ^^^ algebra.product) | (latexCdot ^^^ algebra.product) | ("""\times""" ^^^ algebra.product) | ("/" ^^^ quotient)
    (implicitMul ~ rep((ws ~> operator) ~ (ws ~> implicitMul))) ^^ {
      case first ~ rest =>
        rest.foldLeft(first) {
          case (left, op ~ right) => op(left, right)
        }
    }
  }

  // ── Expression (+ and -) ─────────────────────────────────────────────────

  def expr: Parser[E] = {
    val operator: Parser[(E, E) => E] =
      ("+" ^^^ algebra.sum) | ("-" ^^^ difference)
    (term ~ rep((ws ~> operator) ~ (ws ~> term))) ^^ {
      case first ~ rest =>
        rest.foldLeft(first) {
          case (left, op ~ right) => op(left, right)
        }
    }
  }

  // ── The syntax that is not a constructor of its own ───────────────────────

  private def difference(a: E, b: E): E = algebra.sum(a, algebra.negate(b))

  private def quotient(a: E, b: E): E = algebra.product(a, algebra.reciprocal(b))

  private def tangent(x: E): E = algebra.product(algebra.sine(x), algebra.reciprocal(algebra.cosine(x)))
}
