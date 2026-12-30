/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.inner.{BaseRationalParser, ValuableNumber}
import com.phasmidsoftware.number.core.parse.{SignificantSpaceParserException, Spellings}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Fuzziness, Gaussian, RelativeFuzz, WithFuzziness}
import com.phasmidsoftware.number.core.inner.{CubeRoot, NatLog, PureNumber, Rational, Representation, SquareRoot, Value}
import com.phasmidsoftware.number.core.inner.Notation.{sCubeRootSign, sCubed, sE, sEItalic, sFourthRootSign, sPower, sSquareRoot, sSquared, sSuperscriptZero}
import com.phasmidsoftware.number.core.numerical.*
import com.phasmidsoftware.number.core.inner.Notation.{Approximately, Asterisk, Ellipsis, sPlusMinus}

import com.typesafe.config.ConfigFactory
import scala.util.Try

/**
  * Parser for Number.
  *
  * NOTE when we specify an exact number by following an integer by an exponent, we must precede the "E" with a decimal point.
  * CONSIDER Try to eliminate that requirement. (#375)
  *
  * NOTE: this was deprecated in 1.6.5 in favour of the copy in the `expression` module, but every
  * caller is in `core` or `algebra`, both of which sit below `expression`, so the advice could not
  * be followed by anyone it applied to (issue #396). The duplicate has been deleted and this is now
  * the one implementation.
  */
abstract class BaseNumberParser extends BaseRationalParser with Spellings {

  /**
    * Parse the string w as a Number.
    * The string consists of two optional parts:
    * the numerator and the representation.
    * Either of these can be missing but not both.
    *
    * @param w the String to parse.
    * @return a Number, wrapped in Try.
    */
  def parseNumber(w: String): Try[FuzzyNumber] =
    stringParser(number, w)

  /**
    * Parser class to represent a number with fuzziness.
    *
    * @param realNumber    a representation of a real (decimal) number in String form.
    * @param fuzziness     optional Gaussian fuzziness (as a String)--from a parenthetical number; if None, we have Box fuzziness (corresponding to "*").
    * @param maybeExponent optional exponent (as a String).
    */
  case class NumberWithFuzziness(realNumber: RealNumber, fuzziness: Option[String], maybeExponent: Option[String]) extends ValuableNumber with WithFuzziness {

    def value: Try[Rational] =
      realNumber.value.map(r => r.applyExponent(getExponent))

    def fuzz: Option[Fuzziness[Double]] = fuzziness match {
      case None => None // No fuzz marker = exact number
      case Some(Asterisk | Ellipsis) => calculateFuzz(getExponent + realNumber.exponent.map(_.toInt).getOrElse(0), realNumber.fractionalPart.length)
      // NOTE "0.3≈" is the Double nearest 0.3 with the width the mark claims, the noise threshold at that
      // value, so that it renders as "0.3≈" again (#900).
      case Some(Approximately) => value.toOption.map(_.toDouble).map(x => AbsoluteFuzz[Double](Fuzziness.minimumStatableFuzzAt(x).toDouble, Box))
      // NOTE a stated tolerance, as render writes a relative fuzz, "67.65±0.61%", or an absolute one, "9.81±0.005" (#201).
      // ± states an interval, so it is a Box whose half-width is the tolerance, held exactly as written (#1088),
      // as the plain grammar reads it (#1072).
      case Some(z) if z.startsWith(sPlusMinus) =>
        val percent = z.endsWith("%")
        Try(Rational(BigDecimal(z.drop(sPlusMinus.length).stripSuffix("%")))).toOption.map { t =>
          if percent then
            val r = t / 100
            RelativeFuzz[Double](r.toDouble, Box, Some(r))
          else
            AbsoluteFuzz[Double](t.toDouble, Box, Some(t))
        }
      case Some(z) =>
        val gaussian = """\((\d*)\)""".r
        val box = """\[(\d*)]""".r
        val (shape, w) = z match {
          case gaussian(f) => (Gaussian, f)
          case box(f) => (Box, f)
          case _ => throw SignificantSpaceParserException(s"fuzziness does not match expected patterns: $z")
        }
        val zo: Option[Int] = w match {
          case s if s.length >= 2 => s.substring(0, 2).toIntOption
          case s => s.toIntOption
        }
        zo map (x => {
          val i = getExponent - realNumber.fractionalPart.length
          val r = Rational(x).applyExponent(i)
          AbsoluteFuzz[Double](r.toDouble, shape, Some(r))
        })
    }

    // NOTE this is the method #376 asked for, and all three places call it.
    private def getExponent =
      maybeExponent.getOrElse("0").toInt
  }

  /**
    * Parses a token representing a number. The parsing process may provide
    * a default fuzzy number if no explicit number is identified. The result
    * is tagged for clarity to indicate the type of parser.
    *
    * @return a Parser that yields a Number instance. If the parsing does not
    *         identify a concrete number, it defaults to a FuzzyNumber.
    */
  def number: Parser[FuzzyNumber] =
    (natLogNumber | rootNumber | maybeNumber ^^ { no => no.getOrElse(FuzzyNumber()) }) :| "number"

  /**
    * Parses a root the way a root renders: a root sign followed by its radicand, "√2" or "∛5" (#827).
    *
    * NOTE a root sign comes BEFORE its radicand, where every other representation is a suffix, so it
    * cannot go in `representation`. It is an alternative here rather than in `maybeNumber`, which
    * `MillParser` also uses for its tokens. "³√" was the cube-root sign until 1.13.3 (#825) and is
    * still read.
    *
    * @return a Parser of the `Number` with a `SquareRoot` or `CubeRoot` representation.
    */
  def rootNumber: Parser[FuzzyNumber] =
    (rootSign ~ generalNumber) :| "rootNumber" >> {
      case f ~ r => optionalNumber(Some(r), Some(f)).fold(failure(s"rootNumber: no value for $r"))(success)
    }

  /**
    * Parses a root sign: "√" for a square root, and "∛" (or the older "³√") for a cube root.
    *
    * @return a Parser of `SquareRoot` or `CubeRoot`.
    */
  def rootSign: Parser[Representation] =
    (sSquareRoot ^^^ SquareRoot | (sCubeRootSign | "³√") ^^^ CubeRoot) :| "rootSign"

  /**
    * Parses a number in natural-log representation the way it renders (#855), as `Logarithmic.asPower`
    * writes it, for e to the power x:
    *  - "e∧x" for any x, fuzzy or exact, as "e∧-1", "e∧⅔" or "e∧1.5*";
    *  - "e²" to "e⁹" for the small whole powers;
    *  - "√e", "∛e" and "∜e" for ½, ⅓ and ¼.
    * A bare "e" is e itself, and so is "1e": the representation as a suffix, read by `maybeNumber`. Any other
    * value before "e" is that multiple of e (#873). Each form is also read with the italic "𝜀" that was written
    * until 1.15.0 (#906).
    *
    * NOTE like `rootNumber`, an alternative in `number` rather than in `maybeNumber` (#827).
    *
    * @return a Parser of the `Number` with a `NatLog` representation.
    */
  def natLogNumber: Parser[FuzzyNumber] = {
    // NOTE "e" is written since 1.15.0, and "𝜀", written before it, is still read (#906).
    val eSymbol: Parser[String] = sE | sEItalic
    val power: Parser[FuzzyNumber] =
      (eSymbol ~> sPower ~> generalNumber) >> { r =>
        optionalNumber(Some(r), Some(NatLog)).fold(failure(s"natLogNumber: no value for $r"))(success)
      }
    // The superscripts Logarithmic.asPower writes after the base for a whole power from 2 to 9:
    // ² and ³ have their own code points; ⁴ to ⁹ run on from ⁰, U+2070.
    val superscripts: Map[String, Int] =
      Map(sSquared -> 2, sCubed -> 3) ++ (4 to 9).map(i => (sSuperscriptZero.head + i).toChar.toString -> i)
    val superscript: Parser[FuzzyNumber] =
      eSymbol ~> (superscripts.keys.toList.map(literal).reduce(_ | _)) ^^ { s => FuzzyNumber(superscripts(s), NatLog) }
    val root: Parser[FuzzyNumber] =
      ((sSquareRoot ^^^ 2 | sCubeRootSign ^^^ 3 | sFourthRootSign ^^^ 4) <~ eSymbol) ^^ { n => FuzzyNumber(Rational(1, n), NatLog) }
    (power | superscript | root) :| "natLogNumber"
  }

  /**
    * This method defines a parser that attempts to parse an optional numerical value.
    * The parser evaluates two optional components: a general number and a representation.
    * It returns an optional `Number`, based on the combination of these parsed components.
    * The parsing process is labeled as "maybeNumber".
    *
    * @return a `Parser` that yields an `Option[Number]`.
    *         The result is `Some(Number)` if either a general number or a representation is parsed,
    *         or `None` if neither component is present.
    */
  def maybeNumber: Parser[Option[FuzzyNumber]] =
    (opt(generalNumber) ~ opt(representation)) :| "maybeNumber" ^^ {
      // NOTE a value followed by "e" (or "𝜀") is that multiple of e (#873): "2e" is 2e, a decimal, since no
      // representation holds 2e exactly. Until #873 it was e², which Robin called a bug: the suffix
      // meant the representation, so the value was read as the exponent. "1e" is e itself.
      case Some(r) ~ Some(NatLog) if !r.value.toOption.contains(Value.fromInt(1)) =>
        optionalNumber(Some(r), None) map (_ `doMultiply` FuzzyNumber.e)
      case no ~ fo => optionalNumber(no, fo)
    }

  /**
    * Method to parse fuzz, consisting of the strings "*", "...", "≈" (#900), or one or two digits enclosed in () or [].
    *
    * @return a Parser of an optional String.
    *         If the String is None, then it is general fuzz (* or ...) otherwise Some(digits).
    */
  def fuzz: Parser[Option[String]] = {
    val fuzzyDigits = """[\(\[]\d{1,2}[\)\]]""".r
    // NOTE a tolerance, "±0.61%" or "±0.005" (#201): built from parts, each a plain run of digits, so that no
    // pattern nests a repetition.
    val tolerance: Parser[String] =
      (literal(sPlusMinus) ~ """\d+""".r ~ opt("""\.\d+""".r) ~ opt("""[eE][+-]?\d+""".r) ~ opt(literal("%"))) ^^ {
        case pm ~ whole ~ f ~ e ~ pc => pm + whole + f.getOrElse("") + e.getOrElse("") + pc.getOrElse("")
      }
    // NOTE the "≈" of #900 is a literal, not a pattern.
    ("""\*""".r | """\.\.\.""".r | fuzzyDigits | tolerance | literal(Approximately)) :| "fuzz" ^^ {
      case w@Asterisk => Some(w) // Changed: return Some("*") to distinguish from ellipsis
      case w@Ellipsis => Some(w) // Changed: return Some("...") to mark as ellipsis
      case w => Some(w)
    }
  }

  /**
    * Parses either a number with fuzziness or a rational number.
    * This method combines the parsing of two distinct numeric formats:
    * - A number with an optional degree of fuzziness.
    * - A rational representation of a number.
    * The parser attempts to parse input and tag the result as `generalNumber`.
    *
    * @return a Parser that yields a ValuableNumber.
    *         The result is determined by the successful parsing of one of the numeric formats.
    */
  def generalNumber: Parser[ValuableNumber] =
    (numberWithFuzziness | rationalNumber) :| "generalNumber"

  /**
    * Parses a representation of a number that includes an optional degree of fuzziness
    * and an optional exponent. The parser expects a combination of a real number,
    * fuzziness indicator, and possibly an exponent. The fuzziness can represent
    * uncertainty or range encoded in specific formats like "*", "...", or digits in
    * parentheses or brackets.
    *
    * @return a Parser that yields a `NumberWithFuzziness` instance. The result contains
    *         the parsed real number, the optional fuzz description, and the optional
    *         exponent value.
    */
  def numberWithFuzziness: Parser[NumberWithFuzziness] =
    (realNumber ~ fuzz ~ opt(exponent)) :| "numberWithFuzziness" ^^ {
      case rn ~ f ~ expo => NumberWithFuzziness(rn, f, expo)
    }

  // NOTE: if you copy numbers from HTML, you may end up with an illegal "-" character.
  // Error message will be something like: string matching regex '-?\d+' expected but '−' found
  //  def exponent: Parser[String] =
  //    (rE ~> """\+?""".r ~> wholeNumber) :| "exponent"

  def exponent: Parser[String] =
    (rE ~> """\+?-?\d+""".r) :| "exponent"

  private val rE = "[eE]".r

  // NOTE: the longest fractional part that is read as exact, unless it ends in the exact marker
  //  below. A longer one is read as uncertain in its last place. It is the setting
  //  number.parse.exact-decimal-places, 14 in core's reference.conf (#927).
  private val DecimalPlacesExact = ConfigFactory.load().getInt("number.parse.exact-decimal-places")

  // NOTE: the trailing zeros that mark a longer fractional part as exact after all: "00" by default,
  //  the setting number.parse.exact-trailing-zeros (#927). Zero turns the marker off.
  //  NOTE repeat, not *, which inside a parser makes a repetition of the literal "0".
  private val ExactMarker = "0".repeat(ConfigFactory.load().getInt("number.parse.exact-trailing-zeros"))

  /**
    * Parse `w` as a value and its uncertainty, WITHOUT folding the two into a `Number`.
    *
    * `parseNumber` ends at `Number.apply`, and since #682 a `Number` that carries fuzz carries its
    * nominal value as a `Double`. That invariant is right where a `Value`'s shape is the claim of
    * exactness, but it costs every digit beyond the seventeenth, so a caller that can hold an
    * uncertain `Rational` -- `algebra.eager.Real`, whose exactness is a separate field -- needs the
    * pair before it is collapsed. This is that entry point (#689).
    *
    * The value and the fuzz want different precision, and that asymmetry is the point: a value may
    * need fifty significant figures, an uncertainty never needs more than two.
    *
    * NOTE: there is no `representation` component here, so anything carrying one (a Radian suffix,
    * say) fails rather than being silently read as a pure number.
    *
    * @param w the String to parse.
    * @return the value and its fuzziness, wrapped in Try.
    */
  def parseValueWithFuzziness(w: String): Try[(Rational, Option[Fuzziness[Double]])] =
    for (vn <- stringParser(generalNumber, w); r <- vn.value) yield r -> fuzzinessOf(vn)

  /**
    * The fuzziness a parsed number carries, whether stated or implied.
    *
    * Stated: a `*`, an ellipsis, or a parenthesized or bracketed digit pair.
    * Implied: a fractional part longer than [[DecimalPlacesExact]] places that does not end in
    * [[ExactMarker]] ("00" by default), which is taken as uncertain in its last place. Both are
    * settings in core's reference.conf (#927).
    *
    * NOTE: this is the one place the convention is written down. Both `optionalNumber` and
    * `parseValueWithFuzziness` read it from here so that the two cannot drift apart.
    *
    * @param vn the parsed number.
    * @return its fuzziness, if any.
    */
  private def fuzzinessOf(vn: ValuableNumber): Option[Fuzziness[Double]] = vn match {
    case n@NumberWithFuzziness(_, _, _) => n.fuzz
    case n@RealNumber(_, _, Some(f), _) if f.length > DecimalPlacesExact && (ExactMarker.isEmpty || !f.endsWith(ExactMarker)) => calculateFuzz(n.exponent.getOrElse("0").toInt, f.length)
    case _ => None
  }

  // NOTE: protected rather than private because `algebra.grammar.mill.ShuntingYardParser` calls it (#396, #768).
  protected def optionalNumber(ro: Option[ValuableNumber], fo: Option[Representation]): Option[FuzzyNumber] =
    if (ro.isDefined || fo.isDefined)
      for (
        r <- ro.orElse(Some(WholeNumber.one));
        v <- r.value.toOption;
        f <- fo.orElse(Some(PureNumber))) yield
        FuzzyNumber.apply(v, f, fuzzinessOf(r))
    else None

  /**
    * Calculates fuzziness based on the given exponent and decimal places.
    *
    * @param exponent      the exponent used in the calculation, representing the magnitude.
    * @param decimalPlaces the number of decimal places to account for in the calculation.
    * @return an `Option` containing a `Fuzziness[Double]` instance if the calculation succeeds.
    */
  private def calculateFuzz(exponent: Int, decimalPlaces: Int): Option[Fuzziness[Double]] =
    Some(Fuzziness.halfLastPlace(decimalPlaces, exponent))

  import Representation.*
  import com.phasmidsoftware.number.core.inner.Notation.sDegree

  /**
    * Parses a representation from the input. A representation can represent specific mathematical constants,
    * symbols, or degrees. The parser attempts to match various predefined symbols such as
    * a percentage sign, degree symbol, multiple representations of π, or Euler's number.
    * If none of these are matched, the parser will fail with a defined error message.
    *
    * @return a `Parser` that produces a `Representation` instance.
    *         The result encapsulates the matched symbol or numerical value of the representation.
    */
  def representation: Parser[Representation] = (sPercent | sDegree | anyOf(radianSpellings) | sE | sEItalic | failure("representation")) :| "representation" ^^ { w => Representation(w) }

}

/**
  * Object for parsing numerical values, extending the functionality of the
  * `BaseNumberParser` class. Provides methods for parsing, interpreting, and
  * representing numbers, potentially with fuzziness, exponents, and other
  * modifications.
  *
  * This object specializes in defining the parsing rules for various numeric
  * representations, including:
  * - Simple numbers or rational numbers.
  * - Numbers with fuzziness or uncertainty.
  * - Representations representing constants, symbols, or mathematical concepts.
  *
  * The parsing logic accounts for optional components such as fractional parts
  * and exponents, and encapsulates results within domain-specific types, such
  * as `Number`, `NumberWithFuzziness`, and `ValuableNumber`.
  */
object NumberParser extends BaseNumberParser

