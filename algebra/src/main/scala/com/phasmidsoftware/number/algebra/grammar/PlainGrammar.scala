/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.grammar

import com.phasmidsoftware.number.algebra.eager.{Eager, RationalNumber, Real}
import com.phasmidsoftware.number.core.inner.Notation.{sCosh, sCosine, sCubeRootSign, sCubed, sExp, sFourthRootSign, sGamma, sHalf, sI, sInfinity, sLn, sPhi, sPsi, sReciprocal, sSine, sSinh, sSquareRoot, vulgarFractions}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Fuzziness, Lexicon, Rational, RelativeFuzz}
import com.phasmidsoftware.number.core.parse.Spellings

import scala.util.Try
import scala.util.parsing.combinator.RegexParsers

/**
  * The grammar of plain-text infix expressions, such as "2 * (pi + 1)^2", generic over what a
  * parse builds (#777).
  *
  * It is the infix grammar's second surface syntax, beside `LaTeXGrammar`, and it calls the
  * same `MathAlgebra`, so an input written either way builds the same result.
  * Every operator and constant is spelled as `Lexicon` spells it, and a constant or function that
  * `Lexicon` has no entry for as `Notation` writes it: 𝛗, 𝛙, 𝛾, ½, ∞ and i, and sin(x), cos(x),
  * sinh(x), cosh(x), ln(x), exp(x), rec(x) and √(x) or sqrt(x) (#781). So each constructor of
  * `MathAlgebra` has a spelling here, which is what makes the round-trip law total.
  *
  * It also reads what `Expression.render` writes (#828): a middle dot as times; a root sign applied
  * directly to an atom, as in √2, ∛5 (or the older ³√5) and ∜3; and a surd, i or 𝛑 juxtaposed with
  * the factor before it, as in ½√3i𝛑, which is a product.
  *
  * The precedence, loosest first:
  *
  * - sum and difference, left to right;
  * - product and quotient, left to right;
  * - a leading minus, so that -2^2 is -(2^2);
  * - power, right to left, so that 2^3^2 is 2^(3^2), and whose exponent may itself be negated, as in 2^-1.
  *
  * The algebra is a `using` parameter, as for `LaTeXGrammar` (#780).
  *
  * @param algebra the constructors for the result.
  * @tparam E the type of the result.
  */
class PlainGrammar[E](using algebra: MathAlgebra[E]) extends RegexParsers with Spellings with CellReferenceParsers {

  /**
    * Parses a plain-text expression, all of which must be consumed.
    *
    * @param input the expression.
    * @return a `ParseResult[E]`.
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

  def expr: Parser[E] = {
    val operator: Parser[(E, E) => E] =
      ("+" ^^^ algebra.sum) | (anyOf(Lexicon.minus) ^^^ difference)
    (term ~ rep(operator ~ term)) ^^ {
      case first ~ rest => rest.foldLeft(first) { case (left, op ~ right) => op(left, right) }
    }
  }

  // NOTE a juxtaposed factor is a product with no operator written, as an expression renders a
  // coefficient, a surd, i and 𝛑: "½√3i𝛑" (#828). Only a surd, i or 𝛑 may follow without an
  // operator, so "2 3" is still not a product.
  def term: Parser[E] = {
    val operator: Parser[(E, E) => E] =
      (anyOf(Lexicon.times) ^^^ algebra.product) | (anyOf(Lexicon.divide) ^^^ quotient)
    (unary ~ rep((operator ~ unary) | (juxtaposed ^^ (right => new ~[(E, E) => E, E](algebra.product, right))))) ^^ {
      case first ~ rest => rest.foldLeft(first) { case (left, op ~ right) => op(left, right) }
    }
  }

  /**
    * A factor that may follow another with no operator: a surd, i or 𝛑, which may be raised to a
    * power, so that "2𝛑∧2" is 2·𝛑².
    */
  def juxtaposed: Parser[E] =
    ((surd | (anyOf(Lexicon.piSymbols) ^^^ algebra.pi) | (sI ^^^ algebra.i)) ~ (anyOf(Lexicon.power) ~> unary).?) ^^ {
      case base ~ Some(exponent) => algebra.power(base, exponent)
      case base ~ None => base
    }

  /**
    * A root sign applied to an atom, with no parentheses needed: "√2", "∛5", "∜3", "√(𝛑 + 1)" (#828).
    *
    * NOTE a cube root is read in both forms: "∛", which the library writes from 1.13.3, and "³√",
    * which it wrote before.
    */
  def surd: Parser[E] = {
    def root(n: Int)(x: E): E = algebra.power(x, algebra.number(RationalNumber(Rational(1, n))))
    val sign: Parser[E => E] =
      (sSquareRoot ^^^ algebra.squareRoot) |
        ((literal(sCubeRootSign) | literal(sCubed + sSquareRoot)) ^^^ root(3)) |
        (sFourthRootSign ^^^ root(4))
    (sign ~ atom) ^^ { case f ~ x => f(x) }
  }

  def unary: Parser[E] =
    (anyOf(Lexicon.minus) ~> unary ^^ algebra.negate) | power

  def power: Parser[E] =
    (atom ~ (anyOf(Lexicon.power) ~> unary).?) ^^ {
      case base ~ Some(exponent) => algebra.power(base, exponent)
      case base ~ None => base
    }

  // NOTE a function comes first, so that "exp(1)" is not read as the constant e; i comes last.
  // A cell reference comes before the constants, so that "PI1", a column and a row, is not read
  // as pi followed by a 1 (#1037).
  def atom: Parser[E] =
    sequence |
      function |
      surd |
      number |
      reference |
      (anyOf(Lexicon.pi) ^^^ algebra.pi) |
      (sPhi ^^^ algebra.phi) |
      (sPsi ^^^ algebra.psi) |
      (sGamma ^^^ algebra.gamma) |
      (sHalf ^^^ algebra.half) |
      vulgarFraction |
      (sInfinity ^^^ algebra.infinity) |
      (anyOf(Lexicon.e) ^^^ algebra.e) |
      (sI ^^^ algebra.i) |
      ("(" ~> expr <~ ")") |
      failure("expected a number, a constant, a function or a parenthesized expression")

  /**
    * A reference to a value defined outside the expression, such as the cell "A2" or "Sheet2!A2" (#1037).
    */
  def reference: Parser[E] =
    cellReference ^^ algebra.reference

  /**
    * A vulgar fraction other than ½ (which is the constant `half`), as `Rational.render` writes it:
    * ¾, ⅓, ⅞ and the rest of `Notation.vulgarFractions` (#835). A negative one, -¾, is a leading
    * minus and the glyph.
    */
  def vulgarFraction: Parser[E] =
    vulgarFractions.toSeq.collect {
      case ((n, d), w) if w != sHalf => literal(w) ^^^ algebra.number(RationalNumber(Rational(n, d)))
    }.reduce(_ | _)

  /**
    * A sequence, or a function of one (#1101): the named sequences "primes" and "fibonacci";
    * "convergents(x)", the convergents of x's continued fraction; "term(s, n)", "sum(s, n)", "bound(s, n)"
    * and "take(s, n)" of a sequence s and a whole number n; and "convergent(x, n)", which is
    * "term(convergents(x), n)".
    *
    * NOTE a function takes its arguments in parentheses, not "s[n]", which would clash with "9.810[5]" (#1092).
    * NOTE the order matters: "convergents" must be tried before "convergent".
    */
  def sequence: Parser[E] = {
    def word(w: String): Parser[String] = (w + """\b""").r
    val named: Parser[E] = (word("primes") | word("fibonacci")) ^^ algebra.sequence
    val convergents: Parser[E] = word("convergents") ~> ("(" ~> expr <~ ")") ^^ algebra.convergents
    val functions: Parser[String] = (Seq("term", "sum", "bound", "take", "limit").map(word) :+ word("convergent")).reduce(_ | _)
    val function: Parser[E] = functions ~ ("(" ~> expr) ~ ("," ~> expr <~ ")") ^^ {
      case "convergent" ~ x ~ n => algebra.sequenceFunction("term", algebra.convergents(x), n)
      case f ~ s ~ n => algebra.sequenceFunction(f, s, n)
    }
    // NOTE a series (#1113): the Taylor series of sin, cos or exp, about a, at x; and the series of a sequence.
    val taylor: Parser[E] = word("taylor") ~> ("(" ~> (word("sin") | word("cos") | word("exp"))) ~ ("," ~> expr) ~ ("," ~> expr <~ ")") ^^ {
      case f ~ a ~ x => algebra.taylor(f, a, x)
    }
    val series: Parser[E] = word("series") ~> ("(" ~> expr <~ ")") ^^ algebra.series
    convergents | taylor | series | function | named
  }

  // NOTE the order matters: "sinh" and "cosh" must be tried before "sin" and "cos".
  def function: Parser[E] = {
    val name: Parser[E => E] =
      (sSinh ^^^ algebra.sinh) |
        (sCosh ^^^ algebra.cosh) |
        (sSine ^^^ algebra.sine) |
        (sCosine ^^^ algebra.cosine) |
        (sLn ^^^ algebra.ln) |
        (sExp ^^^ algebra.exp) |
        (sReciprocal ^^^ algebra.reciprocal) |
        (anyOf(Lexicon.squareRoot) ^^^ algebra.squareRoot)
    (name ~ ("(" ~> expr <~ ")")) ^^ { case f ~ x => f(x) }
  }

  // NOTE unsigned: a sign is a leading minus, so that -2^2 is read as -(2^2).
  // A numeral that core cannot read, such as "1e3" (core wants "1.0e3"), fails to parse here,
  // rather than throwing out of `parse` as `Eager.apply` would.
  // The numeral is read by `Numeral`, which does not skip whitespace, so "1 . 5" is not a numeral;
  // only the whitespace before it is skipped here.
  //
  // NOTE a numeral may be followed by a stated tolerance, as `render` writes a relative fuzz:
  // "67.65±0.61%", or "9.81±0.005" (#1072). The value is built here, where the tolerance is read as a separate
  // token; core's number parser reads the same form, with the same meaning, since #201.
  // A ± states an interval, so it is read as a Box whose half-width is the tolerance. The GUM (JCGM 100:2008
  // §7.2.2) advises against ± for a standard uncertainty for that reason; a standard uncertainty is stated
  // in brackets, "9.810(5)", which is read as Gaussian.
  def number: Parser[E] = Parser { in =>
    val start = in.drop(handleWhiteSpace(in.source, in.offset) - in.offset)
    Numeral.numeral(start) match {
      case Numeral.Success(w, next) =>
        Numeral.tolerance(next) match {
          case Numeral.Success((t, percent), after) =>
            // NOTE the tolerance is held exactly as written, beside its Double (#1088).
            val fuzz: Fuzziness[Double] =
              if percent then
                val r = Rational(BigDecimal(t) / 100)
                RelativeFuzz(r.toDouble, Box, Some(r))
              else
                val r = Rational(BigDecimal(t))
                AbsoluteFuzz(r.toDouble, Box, Some(r))
            Rational.parse(w).filter(_ => !w.exists("*([".contains(_))).fold(
              _ => Failure(s"not a value that can carry a tolerance: $w", start),
              r => Success(algebra.number(Real(r, Some(fuzz))()), after)
            )
          case _ if w.contains('<') =>
            Rational.parse(w).fold(_ => Failure(s"not a repeating decimal core can read: $w", start), r => Success(algebra.number(RationalNumber(r)), next))
          case _ =>
            Try(Eager(w)).fold(_ => Failure(s"not a number core can read: $w", start), x => Success(algebra.number(x), next))
        }
      case _ =>
        Failure("expected a numeral", start)
    }
  }

  private def difference(a: E, b: E): E = algebra.sum(a, algebra.negate(b))

  private def quotient(a: E, b: E): E = algebra.product(a, algebra.reciprocal(b))
}
