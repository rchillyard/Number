/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.eager

import cats.implicits.catsSyntaxEq
import cats.kernel.Eq
import com.phasmidsoftware.number.algebra.core.*
import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps
import com.phasmidsoftware.number.algebra.util.{AlgebraException, LatexRenderer}
import com.phasmidsoftware.number.core.inner.Notation.{sI, sSquareRoot}
import com.phasmidsoftware.number.core.inner.{PureNumber, Rational, Representation, SquareRoot, Value}
import com.phasmidsoftware.number.core.misc.FP
import com.phasmidsoftware.number.core.numerical
import com.phasmidsoftware.number.core.numerical.{ComplexCartesian, FuzzyNumber}
import org.slf4j.{Logger, LoggerFactory}

import scala.annotation.tailrec
import scala.util.{Failure, Success, Try}

/**
  * A complex number, as algebra models it.
  *
  * NOTE until 1.16.0 `Complex` was a case class that wrapped core's `Complex` (#1089). That class is now
  * `FuzzyComplex`. An `ExactComplex` is made from algebra's own types, so that arithmetic which carries an exact
  * value into the complex plane keeps it exact: i·√3 is i√3, where core's parts, `FuzzyNumber`s, made it 1.732…i.
  *
  * Each kind can give its value as core's `Complex`, which is how a computation that only core can do, such as
  * a complex function, is reached. For an `ExactComplex` that value may be fuzzy.
  */
trait Complex extends Solution {

  override def category: String = "Complex"

  /**
    * @return the name with which this value is rendered, if it has one.
    */
  def maybeName: Option[String]

  /**
    * This value as core's `Complex`.
    *
    * @return a `numerical.Complex`, which for an `ExactComplex` may be fuzzy where the exact value is not.
    */
  def complex: numerical.Complex

  /**
    * @return true if this value is not real.
    */
  def isComplex: Boolean

  /**
    * Rotate this Complex number by pi/2 counter-clockwise (i.e. multiply by i).
    *
    * @return the value of this * i.
    */
  def rotate: Complex

  /**
    * Method to determine what `Representation`, if there is such, this `NumberLike` object is based on.
    *
    * @return an optional `Representation`.
    */
  def maybeRep: Option[Representation]

  /**
    * The number of branches: a complex value and its conjugate are the two roots of a real quadratic.
    *
    * @return 2.
    */
  def branches: Int = 2

  /**
    * Method to determine the modulus of this Complex number.
    *
    * @return the modulus of this Complex.
    */
  def modulus: FuzzyNumber = complex.modulus

  /**
    * Method to determine the argument (angle) of this Complex number.
    *
    * @return a Number (in radians).
    */
  def argument: FuzzyNumber = complex.argument

  /**
    * Method to add this Complex to another Complex.
    *
    * @param other the other Complex.
    * @return the sum of the Complexes, as core adds them.
    */
  def doAdd(other: Complex): Complex = FuzzyComplex(complex.doAdd(other.complex))

  /**
    * Method to multiply this Complex by another Complex.
    *
    * @param other the other Complex.
    * @return the product of the Complexes, as core multiplies them.
    */
  def doMultiply(other: Complex): Complex = FuzzyComplex(complex.doMultiply(other.complex))
}

/**
  * Companion object for the `Complex` trait.
  *
  * Provides the factory and extractor that `Complex` had as a case class, and its typeclass instances.
  */
object Complex {
  /**
    * Constructs a `Complex` from core's `Complex`.
    *
    * @param x the input of type `numerical.Complex`.
    * @return a `FuzzyComplex` that wraps it.
    */
  def apply(x: numerical.Complex): Complex = FuzzyComplex(x)

  /**
    * Extractor: any `Complex`, as core's `Complex`.
    *
    * NOTE for an `ExactComplex` this is a conversion, which may be fuzzy. A match that needs the exact
    * value should match `ExactComplex` first.
    *
    * @param c a `Complex`.
    * @return its value as core's `Complex`.
    */
  def unapply(c: Complex): Some[numerical.Complex] = Some(c.complex)

  private val logger: Logger = LoggerFactory.getLogger(getClass)

  // NOTE Eager's DyadicOperator summons this for a pair of Complex values (#502).
  given DyadicOperator[Complex] = new DyadicOperator[Complex] {
    def op[B <: Complex, Z](f: (Complex, B) => Try[Z])(x: Complex, y: B): Try[Z] = f(x, y)
  }

  given Eq[Complex] = Eq.instance {
    (x, y) =>
      FP.toOptionWithLog(logger.warn("Eq[Complex]", _))(x.eqv(y)).getOrElse(false)
  }

  given FuzzyEq[Complex] = FuzzyEq.instance {
    (x, y, p) =>
      x === y || FP.toOptionWithLog(logger.warn("FuzzyEq[Complex]", _))(x.fuzzyEqv(p)(y)).getOrElse(false)
  }

  /**
    * LatexRenderer for Complex numbers.
    *
    * Renders the Cartesian form as `a + bi`, each part in LaTeX, as its `Structure` writes it:
    * `\tfrac{1}{2} - \tfrac{22}{7}i`, `1 + i`, `-3i`, `0`. A coefficient of one is not written, and
    * a negative imaginary part follows " - " rather than " + ". An `ExactComplex` writes its imaginary part
    * after the i where it is a root: `1 + i\sqrt{3}`.
    *
    * NOTE until #577 the parts were written with `render` and `toString`, so a rational part came out
    * as a Unicode glyph (½ + i⅓), a negative imaginary part as `1 + i-2`, and a unit one beside a
    * real part as `1 + i1`. The coefficient also came after the i, where the scaladoc said `a + bi`.
    */
  implicit val complexLatexRenderer: LatexRenderer[Complex] = LatexRenderer.instance {
    case c: ExactComplex =>
      c.latex
    case c =>
      val complex = c.complex.asCartesian
      val real = complex.real
      val imag = complex.imag

      // NOTE a part that Structure cannot represent falls back to its plain rendering rather than throw.
      def latex(n: numerical.FuzzyNumber): String =
        Try(Structure(n).toLatex).getOrElse(n.render)

      lazy val negative = imag.signum() < 0
      lazy val magnitude = if negative then FuzzyNumber.negate(imag) else imag
      lazy val imaginary = (if magnitude.isUnity then "" else latex(magnitude)) + sI

      (real.isZero, imag.isZero) match {
        case (true, true) => "0"
        case (true, false) => (if negative then "-" else "") + imaginary
        case (false, true) => latex(real)
        case (false, false) => latex(real) + (if negative then " - " else " + ") + imaginary
      }
  }
}

/**
  * An exact complex number, `real + i·imaginary`, made from algebra's own types (#1089).
  *
  * Each part is an exact real value of the field ℚ(√p): a rational (`WholeNumber` or `RationalNumber`), a square
  * root of a non-negative rational (`InversePower`), or a real `QuadraticSolution`, which is how a negative root
  * such as -√3 is written. Arithmetic is done on the parts as `r + s√p`, with rational `r` and `s` and a square-free
  * `p`, so it never passes through a `Double`. Where two parts lie in different fields, such as √2 and √3, there is
  * no exact result and the arithmetic yields `None` (or a `Failure`), so that the caller approximates.
  *
  * Use the companion's `create` or `apply(real, imaginary)`, which check the parts. An imaginary part of zero is
  * normalized away, to the real part.
  *
  * @param real      the real part.
  * @param imaginary the imaginary part.
  * @param maybeName an optional name used for rendering.
  */
case class ExactComplex private[algebra](real: Eager, imaginary: Eager)(val maybeName: Option[String] = None) extends Complex {

  /**
    * The real part in ℚ(√p).
    */
  private[algebra] lazy val re: Surd =
    FP.recover(Surd.of(real))(AlgebraException(s"ExactComplex: the real part $real is not an exact real in a quadratic field"))

  /**
    * The imaginary part in ℚ(√p).
    */
  private[algebra] lazy val im: Surd =
    FP.recover(Surd.of(imaginary))(AlgebraException(s"ExactComplex: the imaginary part $imaginary is not an exact real in a quadratic field"))

  /**
    * @return true if both parts are zero.
    */
  def isZero: Boolean = re.isZero && im.isZero

  /**
    * @return true if this is one.
    */
  def isUnity: Boolean = re.isUnity && im.isZero

  /**
    * The sign of a real value; for a value that is not real, core's `signum`, as `FuzzyComplex` gives it.
    *
    * @return -1, 0 or 1.
    */
  def signum: Int = if im.isZero then re.signum else complex.signum

  /**
    * An exact complex value with no imaginary part is its real part.
    *
    * @return the real part, normalized, if the imaginary part is zero; otherwise this.
    */
  lazy val normalize: Eager =
    if im.isZero then re.toEager else this

  /**
    * @return true.
    */
  def isExact: Boolean = true

  /**
    * @return true unless the imaginary part is zero.
    */
  def isComplex: Boolean = !im.isZero

  /**
    * The parts as core's `FuzzyNumber`s: exact for a rational, and for a positive multiple of a root; fuzzy
    * for a negative root and for a sum of a rational and a root, which core's representations cannot hold.
    */
  lazy val complex: numerical.Complex = ComplexCartesian(re.toFuzzyNumber, im.toFuzzyNumber)

  /**
    * @return `PureNumber`, as for core's `Complex`.
    */
  def maybeRep: Option[Representation] = Some(PureNumber)

  /**
    * A real value has the representation of its real part. One that is not real is a pure number, as core's
    * `Complex` is: an evaluation context admits a value only if it has a representation.
    *
    * @param context the context.
    * @return the representation.
    */
  def maybeRep(context: Context): Option[Representation] =
    if im.isZero then real.maybeRep(context) else maybeRep

  /**
    * @return the real part as a `Structure`, if the imaginary part is zero.
    */
  def toMonotone: Option[Structure] =
    if im.isZero then re.toEager.maybeStructure else None

  /**
    * @return the complex conjugate.
    */
  def conjugate: ExactComplex = ExactComplex(re, im.negate)

  /**
    * @return the negation.
    */
  lazy val negate: ExactComplex = ExactComplex(re.negate, im.negate)

  /**
    * @return this times i: i·(a + bi) is -b + ai.
    */
  def rotate: ExactComplex = ExactComplex(im.negate, re)

  /**
    * @param factor a rational.
    * @return this times the rational.
    */
  infix def *(factor: Rational): Solution = {
    val f = Surd.rational(factor)
    ExactComplex(re * f getOrElse re, im * f getOrElse im)
  }

  /**
    * The sum of this and another `Solution`.
    *
    * @param other the other `Solution`.
    * @return the sum: exact where the parts lie in one field, otherwise as core adds them.
    */
  def +(other: Solution): Solution =
    ExactComplex.lift(other).flatMap(plus).map(_.asSolution) getOrElse (FuzzyComplex(complex) + other)

  /**
    * The sum of this and another exact complex value.
    *
    * @param that the other value.
    * @return the sum, if the parts lie in one field.
    */
  def plus(that: ExactComplex): Option[ExactComplex] =
    for r <- re + that.re; i <- im + that.im yield ExactComplex(r, i)

  /**
    * The product of this and another exact complex value: (a + bi)(c + di) is (ac - bd) + (ad + bc)i.
    *
    * @param that the other value.
    * @return the product, if the parts lie in one field.
    */
  def times(that: ExactComplex): Option[ExactComplex] =
    for
      ac <- re * that.re
      bd <- im * that.im
      ad <- re * that.im
      bc <- im * that.re
      r <- ac + bd.negate
      i <- ad + bc
    yield ExactComplex(r, i)

  /**
    * @param other the other Complex.
    * @return the sum: exact if the other is exact and the parts lie in one field.
    */
  override def doAdd(other: Complex): Complex =
    ExactComplex.lift(other).flatMap(plus) getOrElse super.doAdd(other)

  /**
    * @param other the other Complex.
    * @return the product: exact if the other is exact and the parts lie in one field.
    */
  override def doMultiply(other: Complex): Complex =
    ExactComplex.lift(other).flatMap(times) getOrElse super.doMultiply(other)

  /**
    * The reciprocal: 1/(a + bi) is (a - bi)/(a² + b²).
    *
    * @return the reciprocal, if this is not zero and its parts lie in one field.
    */
  def reciprocal: Option[ExactComplex] =
    for
      aa <- re * re
      bb <- im * im
      norm <- aa + bb
      inverse <- norm.invert
      r <- re * inverse
      i <- im.negate * inverse
    yield ExactComplex(r, i)

  /**
    * @return this, normalized, as a `Solution`, or as an `ExactComplex` if its real part is not one.
    */
  private def asSolution: Solution = normalize match {
    case s: Solution => s
    case _ => this
  }

  /**
    * An exact complex value is equal to another exact complex value with the same parts, and to a real value equal to
    * its real part if its imaginary part is zero.
    *
    * @param that the other value.
    * @return the comparison.
    */
  override def eqv(that: Eager): Try[Boolean] = ExactComplex.lift(that) match {
    case Some(c) => Success(re == c.re && im == c.im)
    case None => that match {
      case c: Complex => Success(complex.normalize == c.complex.normalize)
      case _ if im.isZero => re.toEager.eqv(that)
      case _ => Success(false)
    }
  }

  /**
    * @param confidence the confidence.
    * @param that       the other value.
    * @return true if the values are equal, or the same within the confidence.
    */
  override def fuzzyEqv(confidence: Double)(that: Eager): Try[Boolean] =
    eqv(that).filter(identity) orElse (that match {
      case c: Complex => Success(complex.isSame(c.complex, confidence))
      case _ if im.isZero => re.toEager.fuzzyEqv(confidence)(that)
      case _ => Failure(AlgebraException(s"ExactComplex.fuzzyEqv: unexpected input: $this, $that"))
    })

  /**
    * @return this value made fuzzy, as a `FuzzyComplex`.
    */
  override lazy val fuzzy: Eager = FuzzyComplex(complex)

  /**
    * @param force whether to force the approximation.
    * @return the approximation of the real part, if this is real.
    */
  def approximation(force: Boolean): Option[Real] =
    FP.whenever(im.isZero)(re.toEager.approximation(force))

  /**
    * Renders this value as the plain grammar reads it: `i√3`, `2i√3`, `(1+i√3)`, `(½-i√¾)`, `(1+2i)`.
    * The coefficient of a root is written before the i where it is whole, and under the root otherwise.
    */
  lazy val render: String = maybeName getOrElse {
    // the imaginary term of a magnitude s√p, or a rational s
    def term(s: Surd): String = s match {
      case Surd(r, k, _) if k.isZero => (if r.isUnity then "" else Surd.rational(r).toEager.render) + sI
      case Surd(r, k, p) if r.isZero && k.isWhole => (if k.isUnity then "" else k.toBigInt.toString) + sI + sSquareRoot + p
      case Surd(r, k, p) if r.isZero => sI + InversePower(2, RationalNumber(k * k * p)).render
      case _ => sI + s.toEager.render
    }
    lazy val negative = im.isNegative
    lazy val imaginaryTerm = term(if negative then im.negate else im)
    if im.isZero then re.toEager.render
    else if re.isZero then (if negative then "-" else "") + imaginaryTerm
    else s"(${re.toEager.render}${if negative then "-" else "+"}$imaginaryTerm)"
  }

  /**
    * The LaTeX for this value, in the form `Complex`'s renderer gives core's values.
    */
  private[eager] lazy val latex: String = {
    def term(s: Surd): String = s match {
      case Surd(r, k, _) if k.isZero => (if r.isUnity then "" else Surd.rational(r).toEager.toLatex) + sI
      case Surd(r, _, _) if r.isZero => sI + s.toEager.toLatex
      case _ => sI + s"\\left(${s.toEager.toLatex}\\right)"
    }
    lazy val negative = im.isNegative
    lazy val imaginaryTerm = term(if negative then im.negate else im)
    if im.isZero then re.toEager.toLatex
    else if re.isZero then (if negative then "-" else "") + imaginaryTerm
    else re.toEager.toLatex + (if negative then " - " else " + ") + imaginaryTerm
  }
}

/**
  * Companion object for `ExactComplex`.
  */
object ExactComplex {

  /**
    * Constructs an `ExactComplex` from two parts in ℚ(√p).
    */
  private[algebra] def apply(re: Surd, im: Surd): ExactComplex =
    new ExactComplex(re.toEager, im.toEager)()

  /**
    * Constructs an `ExactComplex` from its real and imaginary parts.
    *
    * @param real      an exact real value in a quadratic field.
    * @param imaginary an exact real value in a quadratic field.
    * @return the value, if both parts are exact reals in quadratic fields.
    */
  def create(real: Eager, imaginary: Eager): Option[ExactComplex] =
    for r <- Surd.of(real); i <- Surd.of(imaginary) yield ExactComplex(r, i)

  /**
    * The imaginary unit, i.
    */
  lazy val i: ExactComplex = ExactComplex(Surd.zero, Surd.one)

  /**
    * An exact value as an `ExactComplex`, if it is one: an `ExactComplex`, a square root of a negative rational, an
    * imaginary `QuadraticSolution`, an exact Cartesian `FuzzyComplex`, or an exact real in a quadratic field.
    *
    * @param e a value.
    * @return the value as an `ExactComplex`, or `None`.
    */
  def lift(e: Eager): Option[ExactComplex] = e match {
    case c: ExactComplex =>
      Some(c)
    case InversePower(2, q: Q) if q.isExact && q.signum < 0 =>
      Surd.root(q.toRational.negate).map(ExactComplex(Surd.zero, _))
    // NOTE an imaginary quadratic value is held two ways: with the imaginary flag, b + c·i·o, or with a negative
    // radicand in its offset, b + c·√-q, which is what 1 + sqrt(-3) evaluates to.
    case QuadraticSolution(b, o, c, imaginary) if !(isRealQuadratic(o) && !imaginary) =>
      for
        bc <- lift(b)
        oc <- lift(o)
        scaled <- (if imaginary then oc.rotate else oc).times(ExactComplex(Surd.rational(Rational(c)), Surd.zero))
        sum <- bc.plus(scaled)
      yield sum
    case FuzzyComplex(z) if z.isExact =>
      z match {
        case ComplexCartesian(x, y) => for r <- Surd.of(x); i <- Surd.of(y) yield ExactComplex(r, i)
        case _ => None
      }
    case _ =>
      Surd.of(e).map(ExactComplex(_, Surd.zero))
  }

  /**
    * @return true if the offset of a quadratic value is real, so that the value is one of `Surd`'s.
    */
  private def isRealQuadratic(o: Eager): Boolean = Surd.of(o).isDefined

  /**
    * Extractor for an exact value that is not real, as an `ExactComplex`: i, √-3, 1 + i√3.
    */
  object NotReal {
    def unapply(e: Eager): Option[ExactComplex] = lift(e).filter(_.isComplex)
  }

  /**
    * Extractor for a pair of exact values of which at least one is not real, each as an `ExactComplex`.
    * A pair of reals is not matched, so that real arithmetic keeps its own rules.
    */
  object Operands {
    def unapply(xy: (Eager, Eager)): Option[(ExactComplex, ExactComplex)] =
      for
        x <- lift(xy._1)
        y <- lift(xy._2)
        if x.isComplex || y.isComplex
      yield (x, y)
  }
}

/**
  * A real number `r + s√p` of a quadratic field ℚ(√p), with rational `r` and `s` and a square-free integer `p`
  * greater than one; or a rational `r`, where `s` is zero and `p` is one. The arithmetic of `ExactComplex` (#1089).
  *
  * Since `p` is square-free, two values are equal if and only if they are equal as case classes.
  *
  * @param r the rational part.
  * @param s the coefficient of the root.
  * @param p the radicand.
  */
private[algebra] case class Surd(r: Rational, s: Rational, p: BigInt) {

  def isZero: Boolean = r.isZero && s.isZero

  def isUnity: Boolean = r.isUnity && s.isZero

  /**
    * The sign: a rational's, or that of r + s√p, from comparing r² with s²p where the signs differ.
    */
  lazy val signum: Int =
    if s.isZero then r.signum
    else if r.isZero || r.signum == s.signum then s.signum
    else (r * r - s * s * Rational(p)).signum * r.signum

  def isNegative: Boolean = signum < 0

  def negate: Surd = Surd(r.negate, s.negate, p)

  /**
    * The radicand of the field that holds both this and that, if there is one.
    */
  private def field(that: Surd): Option[BigInt] =
    if s.isZero then Some(that.p)
    else if that.s.isZero then Some(p)
    else Option.when(p == that.p)(p)

  infix def +(that: Surd): Option[Surd] =
    field(that).map(q => Surd.make(r + that.r, s + that.s, q))

  infix def *(that: Surd): Option[Surd] =
    field(that).map(q => Surd.make(r * that.r + s * that.s * Rational(q), r * that.s + s * that.r, q))

  /**
    * 1/(r + s√p) is (r - s√p)/(r² - s²p); the norm is zero only for zero, since p is not a square.
    */
  def invert: Option[Surd] = {
    val norm = r * r - s * s * Rational(p)
    Option.when(!norm.isZero)(Surd.make(r / norm, s.negate / norm, p))
  }

  /**
    * This value as an algebra value: a rational, a principal root, or a real `QuadraticSolution`.
    */
  lazy val toEager: Eager =
    if s.isZero then RationalNumber(r).normalize
    else {
      val root = InversePower(2, RationalNumber(s * s * Rational(p)))
      if r.isZero && s.signum > 0 then root
      else QuadraticSolution(RationalNumber(r).normalize, root, s.signum, false)()
    }

  /**
    * This value as core's `FuzzyNumber`: exact for a rational and for a positive root, which core holds as a
    * `SquareRoot`; otherwise as core computes it.
    */
  lazy val toFuzzyNumber: FuzzyNumber = {
    def exact(x: Rational): FuzzyNumber = FuzzyNumber(Value.fromRational(x), PureNumber, None)
    lazy val root = FuzzyNumber(Value.fromRational(s * s * Rational(p)), SquareRoot, None)
    if s.isZero then exact(r)
    else if r.isZero && s.signum > 0 then root
    else if r.isZero then FuzzyNumber.negate(root)
    else (exact(r) doAdd (if s.signum > 0 then root else FuzzyNumber.negate(root))).asInstanceOf[FuzzyNumber]
  }
}

/**
  * Companion object for `Surd`.
  */
private[algebra] object Surd {

  val zero: Surd = rational(Rational.zero)

  val one: Surd = rational(Rational.one)

  def rational(x: Rational): Surd = Surd(x, Rational.zero, 1)

  /**
    * A surd with a square-free radicand, or a rational where the coefficient is zero.
    */
  def make(r: Rational, s: Rational, p: BigInt): Surd =
    if s.isZero || p == 1 then Surd(r + (if p == 1 then s else Rational.zero), Rational.zero, 1) else Surd(r, s, p)

  /**
    * The principal square root of a non-negative rational, a/b, as (k/b)√m, where ab = k²m with m square-free.
    *
    * @param x a non-negative rational.
    * @return the root, or `None` for a negative rational, or one too large to factor.
    */
  def root(x: Rational): Option[Surd] =
    if x.signum < 0 then None
    else if x.isZero then Some(zero)
    else squareFree(x.n * x.d).map((k, m) => make(Rational.zero, Rational(k, x.d), m))

  /**
    * n as k²m with m square-free, by trial division; `None` where a factor could remain above the bound.
    */
  private def squareFree(n: BigInt): Option[(BigInt, BigInt)] = {
    val bound = BigInt(1_000_000)
    @tailrec
    def inner(f: BigInt, k: BigInt, m: BigInt): Option[(BigInt, BigInt)] =
      if f * f > m then Some((k, m))
      else if f > bound then None
      else if m % (f * f) == 0 then inner(f, k * f, m / (f * f))
      else inner(f + 1, k, m)
    inner(2, 1, n)
  }

  /**
    * An exact real algebra value in a quadratic field: a rational, a square root of a non-negative rational, or a
    * real `QuadraticSolution` or `LinearSolution` whose parts are such values.
    *
    * @param e a value.
    * @return the value as a `Surd`, or `None`.
    */
  def of(e: Eager): Option[Surd] = e match {
    case q: Q if q.isExact =>
      Some(rational(q.toRational))
    case InversePower(2, q: Q) if q.isExact =>
      root(q.toRational)
    case QuadraticSolution(b, o, c, false) =>
      for
        bs <- of(b)
        os <- of(o)
        cs <- os * rational(Rational(c))
        x <- bs + cs
      yield x
    case LinearSolution(v) =>
      of(v)
    case _ =>
      None
  }

  /**
    * An exact core `FuzzyNumber` as a `Surd`: a pure number that is rational, or a square root of one.
    *
    * @param x a `FuzzyNumber`.
    * @return the value as a `Surd`, or `None`.
    */
  def of(x: FuzzyNumber): Option[Surd] =
    if !x.isExact then None
    else Value.maybeRational(x.nominalValue) flatMap { q =>
      x.rep match {
        case PureNumber => Some(rational(q))
        case SquareRoot => root(q)
        case _ => None
      }
    }
}
