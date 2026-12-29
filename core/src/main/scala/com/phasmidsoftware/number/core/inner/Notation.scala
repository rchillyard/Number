/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import com.typesafe.config.ConfigFactory
import scala.util.matching.Regex

/**
  * The characters this library uses to write a number down.
  *
  * These say nothing about fuzziness, repetition or any other property of a value: they say only
  * how such a property is spelled when a number is rendered, and what to look for when one is
  * parsed. They are therefore a concern of the representation layer, and they are used from it --
  * `Value.render` appends `Asterisk`, and `Rational` writes a repeating sequence between
  * `RepeatOpen` and `RepeatClose`.
  *
  * NOTE: these used to live in `object WithFuzziness` in `core.numerical`, which put `Value` and
  * `Rational` in the position of importing from the numeric tower in order to spell a string
  * (issue #636). The move is one of the upward edges described in #631.
  */
object Notation {

  /**
    * Written after a value whose last digit is uncertain by half a unit: "1.100*".
    *
    * Parsed, it is a Box fuzz of ±½ unit in the last place shown (`Fuzziness.halfLastPlace`): "2.5*"
    * is 2.5 ± 0.05, and "1.23*E-06" is ±5E-09. As with any fuzz, it is never finer than half an
    * ULP of the value (#666).
    *
    * Rendered, it means the same. `FuzzyNumber.render` writes it for a Box or Trapezoid fuzz, at the
    * most places whose half unit is at least the fuzz (`Fuzziness.markedPlaces`), so that it never
    * claims less fuzz than there is (#874): 9.80665 ± 0.00035 renders "9.807*", and 2.5 + 2.5 with a
    * fuzz of 8E-16 renders "5.00000000000000*", ±5E-15. A Gaussian fuzz is stated in brackets, as
    * "8.8541878128(13)E-12", and so is a Box too coarse to mark, one that would need a place before
    * the units digit. Under the strict-GUM setting (`strictGum`, #856) it is never written: every
    * fuzz is stated, and "2.5*" renders "2.50[5]". It is always accepted when parsed.
    *
    * Parsing a rendered value and rendering it again gives the same string. The fuzz comes back no
    * less than it was, and less than ten times it.
    *
    * The asterisk follows the last digit and precedes any exponent: "8.8541878128*E-12" (#851).
    */
  val Asterisk: String = "*"

  /**
    * Marks a rendered value with `Asterisk`, which belongs to the last digit shown and so goes
    * before any exponent: "8.8541878128*E-12", where a stated uncertainty already goes, as in
    * "1.25663706212(19)E-06". `NumberParser` reads the fuzz before the exponent too (it also
    * accepts the asterisk at the end, as some values used to be written).
    *
    * @param w a rendered value, possibly in E notation.
    * @return w with an asterisk after its last digit.
    */
  def withAsterisk(w: String): String = w.indexOf('E') match {
    case -1 => w + Asterisk
    case i => w.substring(0, i) + Asterisk + w.substring(i)
  }

  /**
    * The mark for a value whose only uncertainty is double-precision rounding: "0.3≈" (#900).
    *
    * It claims a fixed width, `Fuzziness.minimumStatableFuzzAt(value)`, which is four unit roundoffs
    * relative, as an asterisk claims half a unit in the last place. The value is written as the
    * shortest decimal within that width, so 0.30000000000000004, which is 4.4E-17 from 0.3, is
    * "0.3≈". Half an ULP would not do: at 0.3 it is 2.8E-17, and "0.3" would then describe an
    * interval that does not contain the number it renders.
    *
    * NOTE not `~`, which is a Scala operator for a stated Gaussian, `1836.15267343 ~ 11`, and so
    * almost the opposite claim.
    */
  val Approximately: String = "≈"

  /**
    * Writes a value as the shortest decimal within the given half-width of it, followed by
    * `Approximately`, which goes before any exponent as the asterisk does, and after a decimal point,
    * as the asterisk does too: "5.≈", "1.≈E+16" (#900).
    *
    * The shortest decimal is found by rounding to one significant figure, then two, and so on: each
    * rounding is the nearest decimal with that many places, so the first within the half-width is
    * the shortest. A Double needs at most seventeen, `IEEE754.SignificantDecimalDigits` (#927).
    *
    * @param x         the value, exactly (a Double should come here as `new java.math.BigDecimal(x)`).
    * @param halfWidth the width the mark claims, `Fuzziness.minimumStatableFuzzAt(x)`.
    * @return the digits, marked.
    */
  def renderApproximately(x: java.math.BigDecimal, halfWidth: Double): String = {
    import java.math.RoundingMode.HALF_EVEN
    val width = new java.math.BigDecimal(halfWidth)
    val leading = x.precision - x.scale - 1
    val places = (-leading to -leading + IEEE754.SignificantDecimalDigits).find(p => x.setScale(p, HALF_EVEN).subtract(x).abs.compareTo(width) <= 0).getOrElse(-leading + IEEE754.SignificantDecimalDigits)
    val w = renderToPlaces(x.setScale(places, HALF_EVEN), places)
    val (mantissa, exponent) = w.indexOf('E') match {
      case -1 => (w, "")
      case i => (w.substring(0, i), w.substring(i))
    }
    // NOTE the mantissa always has a decimal point, which the parser requires before a mark, as
    // renderMarked writes "100.*": 2.5 + 2.5 is "5.≈".
    (if (mantissa.contains('.')) mantissa else mantissa + ".") + Approximately + exponent
  }

  /**
    * Whether a fuzz is always stated and never marked with `Asterisk` (#856).
    *
    * It is the setting `number.render.strict-gum`, false in core's reference.conf, and it is read
    * once. Off, a fuzz too fine to state is marked, as described at `Asterisk`. On, every fuzz is
    * stated in brackets, as the GUM does (JCGM 100:2008, 7.2.2). The GUM has no asterisk, and an
    * asterisk is exact only where the fuzz is exactly half a unit in the last place.
    *
    * Parsing is not affected: an asterisk is always accepted on input.
    *
    * NOTE the renderers take the setting as a parameter and read this only for their default, so
    * that a spec can render both ways in one JVM. A `lazy val` render caches its first result, so
    * a setting that could change while the program runs would leave values rendered both ways.
    */
  lazy val strictGum: Boolean =
    ConfigFactory.load().getBoolean("number.render.strict-gum")

  /**
    * The longest period of a repeating decimal that a rational is written as, 0.<3> or, in LaTeX,
    * 0.\overline{3} (#926, #927).
    *
    * It is the setting `number.render.longest-period`, 10 in core's reference.conf, and it is read
    * once. A rational whose decimal repeats with a longer period is written as a fraction instead:
    * forty-two repeating digits say less than 2518256647200000/1397.
    */
  lazy val longestPeriod: Int =
    ConfigFactory.load().getInt("number.render.longest-period")

  /**
    * How a rational that is not whole is written: the setting `number.render.rational-style`,
    * `auto` (the default since #1024), `decimal` or `fraction`, read once (#927).
    */
  lazy val rationalStyle: RationalStyle =
    RationalStyle.parse(ConfigFactory.load().getString("number.render.rational-style"))

  /**
    * The widest `n/d`, sign included, that the `Auto` style writes in place of a repeating decimal:
    * the setting `number.render.fraction-width`, 10 in core's reference.conf, read once (#1024).
    */
  lazy val fractionWidth: Int =
    ConfigFactory.load().getInt("number.render.fraction-width")

  /**
    * Whether a rational with a vulgar-fraction glyph is written with it, ⅓ and ¾, or without, 0.<3>
    * or 1/3 by `rationalStyle`: the setting `number.render.vulgar-fractions`, true in core's
    * reference.conf, read once (#927). The glyphs themselves are `vulgarFractions`.
    */
  lazy val useVulgarFractions: Boolean =
    ConfigFactory.load().getBoolean("number.render.vulgar-fractions")

  /**
    * Marks a rendered value as known to ±½ unit in its last place.
    *
    * Not strict, that is `withAsterisk`. Strict, the same fuzz is stated as a Box: one place
    * further, holding 5, so "2.5*" is "2.50[5]" and "2*" is "2.0[5]", both of which parse back to
    * the same value and fuzz. As with the asterisk, it goes before any exponent.
    *
    * @param w      a rendered value, possibly in E notation.
    * @param strict whether to state the fuzz rather than mark it (see `strictGum`).
    * @return w marked or stated.
    */
  def markHalfLastPlace(w: String, strict: Boolean = strictGum): String =
    if !strict then withAsterisk(w)
    else
      val mantissa = w.indexOf('E') match {
        case -1 => w
        case i => w.substring(0, i)
      }
      withStatedFuzz(w, (if mantissa.contains('.') then "0" else ".0") + "[5]")

  /**
    * Writes a stated fuzz, such as "(13)" or "[5]", after the last digit of a rendered value and so
    * before any exponent, as `withAsterisk` writes the asterisk: "8.8541878128(13)E-12".
    *
    * @param w    a rendered value, possibly in E notation.
    * @param fuzz the fuzz as it is to be written, with its brackets.
    * @return w with the fuzz after its last digit.
    */
  def withStatedFuzz(w: String, fuzz: String): String = w.indexOf('E') match {
    case -1 => w + fuzz
    case i => w.substring(0, i) + fuzz + w.substring(i)
  }

  /**
    * The magnitudes at which a value is written in scientific notation: at least `scientificAtLeast`
    * or below `scientificBelow`. They are the settings `number.render.scientific-at-least` (10000) and
    * `number.render.scientific-below` (0.001), read once (#927).
    */
  lazy val scientificAtLeast: Double = ConfigFactory.load().getDouble("number.render.scientific-at-least")
  lazy val scientificBelow: Double = ConfigFactory.load().getDouble("number.render.scientific-below")

  /**
    * The significant digits of a stated uncertainty, "(13)" or "[82]": the setting
    * `number.render.stated-digits`, 2 in core's reference.conf, as the GUM asks (#927). For a standard
    * uncertainty it is the most digits: `Fuzziness.statedUncertainty` states the fewest that are exact (#1082).
    */
  lazy val statedDigits: Int = ConfigFactory.load().getInt("number.render.stated-digits")

  /**
    * The relative fuzz above which it is written as a percentage: the setting
    * `number.render.percentage-above`, 0.0001 (0.01%) in core's reference.conf (#927).
    */
  lazy val percentageAbove: Double = ConfigFactory.load().getDouble("number.render.percentage-above")

  /**
    * The terms of a continued fraction that its `toString` shows: the setting
    * `number.render.continued-fraction-terms`, 5 in core's reference.conf (#927).
    */
  lazy val continuedFractionTerms: Int = ConfigFactory.load().getInt("number.render.continued-fraction-terms")

  /**
    * Whether a value of this magnitude is written in scientific notation: outside
    * [`scientificBelow`, `scientificAtLeast`), by default [0.001, 10000). Zero never is.
    *
    * NOTE until #857 this was a literal in `getQualifiedString` and again in `HasValueDouble.render`,
    * and a value marked with an asterisk did not use it at all, so 12345.678912345678 rendered
    * positionally when marked and as 1.234560(50)E+04 when stated.
    *
    * @param x a value.
    * @return true if x is to be written as a mantissa and an exponent.
    */
  def useScientific(x: Double): Boolean = {
    val a = math.abs(x)
    a != 0.0 && (a >= scientificAtLeast || a < scientificBelow)
  }

  /**
    * The exponent of a value in scientific notation, as it is written: "E+04", "E-17". Two digits at
    * least, and a sign always. Empty for an exponent of zero, which is not written.
    *
    * @param exponent a power of ten.
    * @return its suffix.
    */
  def exponentSuffix(exponent: Int): String =
    if (exponent == 0) "" else f"E${if (exponent < 0) "-" else "+"}${math.abs(exponent)}%02d"

  /**
    * A decimal written to a given number of places, rounded half-even: positionally, or in scientific
    * notation where `useScientific` says so, when the mantissa carries the same last place.
    * "0.000000000000000011126500560535700531136" to 39 places is "1.1126500560535700531136E-17".
    *
    * NOTE a value marked with an asterisk is written by this, and `withAsterisk` then puts the mark
    * before the exponent (#857).
    *
    * @param x      the value, exactly as it is to be written (a Double should come here through its
    *               shortest decimal, `x.toString`, as `AbsoluteFuzz.embed` takes it).
    * @param places the number of decimal places to which x is known; at least zero is used.
    * @return the digits.
    */
  def renderToPlaces(x: java.math.BigDecimal, places: Int): String = {
    import java.math.RoundingMode.HALF_EVEN
    if (x.signum != 0 && useScientific(x.doubleValue)) {
      // The exponent of the leading digit. Rounding may carry into a new decade, as 9.996 to 10.00,
      // so the exponent is read again from the rounded value.
      val leading = x.precision - x.scale - 1
      val rounded = x.setScale(math.max(places, -leading), HALF_EVEN)
      val exponent = rounded.precision - rounded.scale - 1
      val mantissa = rounded.movePointLeft(exponent)
      mantissa.setScale(math.max(mantissa.scale, 0)).toPlainString + exponentSuffix(exponent)
    }
    else
      x.setScale(math.max(places, 0), HALF_EVEN).toPlainString
  }

  /**
    * A decimal written to a given number of places and marked with `Asterisk` (#874).
    *
    * As `renderToPlaces`, and so in scientific notation where `Notation.useScientific` says, where the
    * places may be negative: 12345.678 to -1 places is "1.235*E+04". The mantissa always has a
    * decimal point, which the parser requires before an asterisk: "1.*E-06", "100.*".
    *
    * @param x      the value, exactly as it is to be written (see `renderToPlaces`).
    * @param places the number of decimal places to which x is known, as `Fuzziness.markedPlaces`
    *               gives them.
    * @return the digits, marked.
    */
  def renderMarked(x: java.math.BigDecimal, places: Int): String = {
    // NOTE rounded before renderToPlaces sees it, which reads the exponent from the value it is
    // given: 9.99999999999999954748E-7, the Double 1E-6, to six places is 1E-06, not 1.0E-06.
    val w = renderToPlaces(x.setScale(places, java.math.RoundingMode.HALF_EVEN), places)
    val (mantissa, exponent) = w.indexOf('E') match {
      case -1 => (w, "")
      case i => (w.substring(0, i), w.substring(i))
    }
    (if (mantissa.contains('.')) mantissa else mantissa + ".") + Asterisk + exponent
  }

  /**
    * Written after a value that continues beyond the digits shown: "1.100...".
    */
  val Ellipsis: String = "..."

  /**
    * Brackets around a Gaussian uncertainty in the last places: "6.67430(15)".
    */
  val GaussianOpen: String = "("
  val GaussianClose: String = ")"

  /**
    * Brackets around a Box uncertainty in the last places: "1.00[5]".
    */
  val BoxOpen: String = "["
  val BoxClose: String = "]"

  /**
    * The bracketed-uncertainty forms, as patterns to parse.
    */
  val GaussianPattern: Regex = """\((\d{1,2})\)""".r
  val BoxPattern: Regex = """\[(\d{1,2})]""".r

  /**
    * Brackets around the repeating part of a decimal: "0.08&lt;3&gt;" for one twelfth.
    */
  val RepeatOpen: String = "<"
  val RepeatClose: String = ">"

  /**
    * The Unicode spellings of the values a zero denominator gives: "∞" for `1/0`, "-∞" for `-1/0`
    * and "NaN" for `0/0`. Their LaTeX spellings live with the LaTeX renderer, in `LatexRenderer`.
    */
  val sInfinity: String = "∞"
  val sMinusInfinity: String = "-∞"
  val sNaN: String = "NaN"

  // ── Constants (#766) ──────────────────────────────────────────────────────
  //
  // NOTE these are the symbols the library writes. A parser may accept others besides -- the
  // Greek letter π, "pi", "PI" -- and those alternatives are declared with the parser that
  // accepts them, not here. The LaTeX spellings are in `LatexRenderer`.
  // NOTE the decimal values of these constants are `Constants.phiDigits` and `gammaDigits`. They
  // were `Constants.sPhi` and `sGamma` until 1.13.0, which collided with the symbols here (#770).

  /**
    * Pi: "𝛑", MATHEMATICAL BOLD SMALL PI (U+1D6D1), not the Greek letter "π" (U+03C0).
    */
  val sPi: String = "𝛑"

  /**
    * The base of natural logarithms, as a `NatLog` representation writes it: "e", the letter that algebra and
    * expression write (#906). It was "𝜀", which `sEItalic` keeps for reading.
    */
  val sE: String = "e"

  /**
    * The italic epsilon, "𝜀", MATHEMATICAL ITALIC SMALL EPSILON (U+1D700), that a `NatLog` representation wrote
    * until 1.15.0 (#906). It is read as e, so that what was written before still parses, but never written.
    */
  val sEItalic: String = "𝜀"

  /**
    * The imaginary exponential, e to the i: "eⁱ".
    */
  val sEi: String = sE + "ⁱ"

  /**
    * The imaginary exponential as it was written until 1.15.0: "𝜀ⁱ". Read, never written (#906).
    */
  val sEiItalic: String = sEItalic + "ⁱ"

  /**
    * The golden ratio and its conjugate: "𝛗" and "𝛙", MATHEMATICAL BOLD SMALL PHI and PSI.
    */
  val sPhi: String = "𝛗"
  val sPsi: String = "𝛙"

  /**
    * The Euler-Mascheroni constant: "𝛾", MATHEMATICAL ITALIC SMALL GAMMA (U+1D6FE).
    */
  val sGamma: String = "𝛾"

  /**
    * One half, as a vulgar fraction: "½".
    */
  val sHalf: String = "½"

  /**
    * Written after a number of degrees: "°".
    */
  val sDegree: String = "°"

  /**
    * The empty set: "∅".
    */
  val sEmptySet: String = "∅"

  /**
    * The letter e, as the expression constant `E` and a complex exponential write it: "e",
    * "2e∧i½𝛑". Since 1.15.0 it is also `sE`, which a `NatLog` representation writes (#906).
    */
  val sELatin: String = "e"

  /**
    * The imaginary unit: "i".
    */
  val sI: String = "i"

  // ── Function names ────────────────────────────────────────────────────────
  //
  // NOTE each is also the name of LaTeX's command for the function, after a backslash.

  val sSine: String = "sin"
  val sCosine: String = "cos"
  val sSinh: String = "sinh"
  val sCosh: String = "cosh"
  val sLn: String = "ln"
  val sExp: String = "exp"
  val sLog: String = "log"
  val sAtan: String = "atan"

  /**
    * The reciprocal, as a function name: "rec".
    */
  val sReciprocal: String = "rec"

  // ── Operators ─────────────────────────────────────────────────────────────

  /**
    * Raising to a power: "∧", as in "2∧10".
    */
  val sPower: String = "∧"

  /**
    * Roots, written before their argument: "√2", "∛2", "∜2". `sCubeRoot` is the same as `sCubeRootSign`.
    */
  val sSquareRoot: String = "√"
  val sCubeRootSign: String = "∛"
  val sFourthRootSign: String = "∜"

  /**
    * Plus or minus, before a tolerance: "1.5±0.1".
    */
  val sPlusMinus: String = "±"

  /**
    * Multiplication between factors, and between the units of a product: "3·√1.25", "N·m".
    */
  val sMiddleDot: String = "·"

  /**
    * Approximately equal to: "≈".
    */
  val sApprox: String = "≈"

  // ── Superscripts ──────────────────────────────────────────────────────────

  /**
    * Superscript digits and signs, for powers written without the power operator: "m²", "s⁻¹".
    * `sSuperscriptZero` is the start of the run U+2070..U+2079 that `Logarithmic.incrementUnicode`
    * counts along to write "⁴" to "⁹". "¹", "²" and "³" are not in that run, whose slots for them
    * are unassigned: Unicode has them in Latin-1.
    */
  val sSuperscriptZero: String = "⁰"
  val sSuperscriptOne: String = "¹"
  val sSquared: String = "²"
  val sCubed: String = "³"
  val sSuperscriptMinus: String = "⁻"
  val sSuperscriptI: String = "ⁱ"

  /**
    * The cube root as a representation, an `InversePower` and an expression write it: "∛", the
    * same sign as `sCubeRootSign`.
    *
    * NOTE until 1.13.3 this was "³√", a superscript three before a square root. Followed by a
    * coefficient-first product it was ambiguous: 2³√5 reads as 2³·√5 (#825).
    */
  val sCubeRoot: String = sCubeRootSign

  // ── Vulgar fractions ──────────────────────────────────────────────────────

  /**
    * The fractions Unicode has a single character for, keyed by numerator and denominator.
    */
  val vulgarFractions: Map[(Int, Int), String] = Map(
    (1, 4) -> "¼",
    (1, 2) -> sHalf,
    (3, 4) -> "¾",
    (1, 3) -> "⅓",
    (2, 3) -> "⅔",
    (1, 5) -> "⅕",
    (2, 5) -> "⅖",
    (3, 5) -> "⅗",
    (4, 5) -> "⅘",
    (1, 6) -> "⅙",
    (5, 6) -> "⅚",
    (1, 8) -> "⅛",
    (3, 8) -> "⅜",
    (5, 8) -> "⅝",
    (7, 8) -> "⅞",
    (1, 7) -> "⅐",
    (1, 9) -> "⅑",
    (1, 10) -> "⅒",
  )

  // ── Units ─────────────────────────────────────────────────────────────────

  /**
    * The ohm: "Ω", GREEK CAPITAL LETTER OMEGA (U+03A9), which Unicode prefers to the OHM SIGN.
    */
  val sOhm: String = "Ω"
}
