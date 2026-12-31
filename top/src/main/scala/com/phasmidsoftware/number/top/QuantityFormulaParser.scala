/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.core.{CellReference, Q}
import com.phasmidsoftware.number.algebra.eager.{Eager, InversePower, RationalNumber}
import com.phasmidsoftware.number.algebra.grammar.{Diagnosis, QuantityAlgebra, QuantityGrammar}
import com.phasmidsoftware.number.dimensions.core.*
import com.phasmidsoftware.number.expression.expr.{Expression, ExpressionAlgebra, Noop}
import com.phasmidsoftware.number.parse.UnitsParser

import scala.util.Try

/**
  * A parser for a formula whose numerals may carry units, which evaluates to a `Quantity` (#1074):
  * "9.810(5) m/s² * (16.50(5) s / (2*pi))^2" is a length. A formula with no units gives a dimensionless quantity.
  *
  * @param resolve the values of cell references, each a quantity, which may be dimensionless.
  */
class QuantityFormulaParser(resolve: CellReference => Option[Quantity[?]])
  extends QuantityGrammar[Either[String, Quantity[?]], Unit[?]](using QuantityFormulaAlgebra(resolve), UnitsParser.unitIsUnitAlgebra) {

  /**
    * Parse a formula.
    *
    * @param s the formula.
    * @return the quantity, or a failure that says why: a parse error, or units that do not combine.
    */
  def apply(s: String): Try[Quantity[?]] = parse(s) match {
    case Success(Right(q), _) =>
      scala.util.Success(q)
    case Success(Left(m), _) =>
      scala.util.Failure(QuantityFormulaException(m))
    case Failure(m, x) =>
      scala.util.Failure(QuantityFormulaException(Diagnosis(s, x.offset, m).display))
    case Error(m, _) =>
      scala.util.Failure(QuantityFormulaException(m))
  }
}

/**
  * The parser with no cell references.
  */
object QuantityFormulaParser extends QuantityFormulaParser(_ => None)

object QuantityFormulaAlgebra {

  private type QE = Either[String, Quantity[?]]

  /**
    * The algebra of quantities in a formula (#1074).
    *
    * Each value is an `Expression`, built by an `ExpressionAlgebra`, so arithmetic is as exact as it is in a
    * formula without units; each unit is checked as the formula is read:
    *  - a sum needs operands of one dimension. The result is in a unit that each operand converts to exactly
    *    (by a rational factor), and where both do, in the left operand's: 2 m + 30 cm is in metres (Robin, #1074);
    *  - a product, a quotient and a power combine the units, and a unit whose conversion factor is one is written
    *    in base units, so (m/s²)·s² is m;
    *  - an exponent must be dimensionless, and where the base has units, an exact rational;
    *  - a function such as sin or exp needs a dimensionless argument;
    *  - a sequence (#1101) is dimensionless, and so must be the argument of convergents and the index of
    *    term, sum, bound and take (#1111): term(primes, 10) * 2 m is 58 m;
    *  - a series (#1113) is dimensionless, and so must be the arguments of taylor and series, and the tolerance of limit.
    *
    * @param resolve the values of cell references.
    * @return the algebra.
    */
  def apply(resolve: CellReference => Option[Quantity[?]]): QuantityAlgebra[QE, Unit[?]] = new QuantityAlgebra[QE, Unit[?]] {

    private val values = new ExpressionAlgebra(r => resolve(r).map(_.value))

    private def quantity(x: Expression, u: Unit[?]): QE = Right(new Quantity(x, u))

    private def pure(x: Expression): QE = quantity(x, Dimensionless)

    private def isDimensionless(u: Unit[?]): Boolean = u.dimensionWitness == Dimensionless.dimensionWitness

    // The factor that takes a value in `from` to the same quantity in `to`, as an exact expression.
    private def factor(from: Unit[?], to: Unit[?]): Expression = {
      val f = Units.conversionFactor(from) / Units.conversionFactor(to)
      f.maybeRational.fold(Expression(InversePower(f.root, RationalNumber(f.radicand))))(r => Expression(RationalNumber(r)))
    }

    // Whether the factor from `from` to `to` has an exact decimal: 25.4 does (in to mm), 5/127 does not (mm to in).
    private def isDecimal(from: Unit[?], to: Unit[?]): Boolean =
      (Units.conversionFactor(from) / Units.conversionFactor(to)).maybeRational.exists(_.isDecimal)

    // A unit whose conversion factor is one is written in base units; a dimensionless one is Dimensionless.
    private def simplify(u: Unit[?]): Unit[?] =
      if isDimensionless(u) && Units.conversionFactor(u).maybeRational.contains(com.phasmidsoftware.number.core.inner.Rational.one) then Dimensionless
      else if Units.conversionFactor(u).maybeRational.contains(com.phasmidsoftware.number.core.inner.Rational.one) then u.rename(u.dimensionWitness.toCompositeSymbol)
      else u

    // The value of a dimensionless quantity as a pure number, its factor applied (as for rad).
    private def pureValue(q: Quantity[?]): Expression =
      if q.unit == Dimensionless then Quantity.lazify(q.value) else values.product(Quantity.lazify(q.value), factor(q.unit, Dimensionless))

    private def function(name: String, f: Expression => Expression)(x: QE): QE = x.flatMap { q =>
      if isDimensionless(q.unit) then pure(f(pureValue(q)))
      else Left(s"$name needs a dimensionless argument, not one in ${q.unit.symbol}")
    }

    private def constant(x: Expression): QE = pure(x)

    def withUnit(x: QE, u: Unit[?]): QE = x.flatMap { q =>
      if q.unit == Dimensionless then quantity(Quantity.lazify(q.value), u)
      else Left(s"units ${u.symbol} follow a value that already has units ${q.unit.symbol}")
    }

    def number(x: Eager): QE = pure(values.number(x))

    def literal(x: Eager): QE = pure(values.literal(x))

    def invalid(message: String): QE = Left(message)

    override def reference(r: CellReference): QE =
      quantity(values.reference(r), resolve(r).map(_.unit).getOrElse(Dimensionless))

    lazy val pi: QE = constant(values.pi)
    lazy val e: QE = constant(values.e)
    lazy val gamma: QE = constant(values.gamma)
    lazy val half: QE = constant(values.half)
    lazy val infinity: QE = constant(values.infinity)
    lazy val i: QE = constant(values.i)

    def sum(a: QE, b: QE): QE = for {
      p <- a
      q <- b
      s <- {
        val (u, v) = (p.unit, q.unit)
        if u.dimensionWitness != v.dimensionWitness then Left(s"cannot add a quantity in ${u.symbol} to one in ${v.symbol}")
        else {
          // NOTE the unit that both operands reach with a factor that has an exact decimal, judged by the
          // factor and not the value, so the unit never depends on the numbers; failing that, or where both
          // do, the left operand's (Robin, #1074). So 1 in + 1 mm is in mm, and 2 h + 30 min in min.
          val target = if u == v || isDecimal(v, u) || !isDecimal(u, v) then u else v
          def in(w: Quantity[?]): Expression =
            if w.unit == target then Quantity.lazify(w.value) else values.product(Quantity.lazify(w.value), factor(w.unit, target))
          quantity(values.sum(in(p), in(q)), target)
        }
      }
    } yield s

    def product(a: QE, b: QE): QE = for {
      p <- a
      q <- b
      r <- quantity(values.product(Quantity.lazify(p.value), Quantity.lazify(q.value)), if q.unit == Dimensionless then p.unit else simplify(p.unit * q.unit))
    } yield r

    def reciprocal(x: QE): QE = x.flatMap { q =>
      quantity(values.reciprocal(Quantity.lazify(q.value)), if q.unit == Dimensionless then Dimensionless else simplify(q.unit.invert))
    }

    def negate(x: QE): QE = x.flatMap(q => quantity(values.negate(Quantity.lazify(q.value)), q.unit))

    def power(a: QE, b: QE): QE = for {
      p <- a
      q <- b
      r <- {
        if !isDimensionless(q.unit) then Left(s"an exponent must be dimensionless, not in ${q.unit.symbol}")
        else if p.unit == Dimensionless then pure(values.power(Quantity.lazify(p.value), pureValue(q)))
        else Try(pureValue(q).materialize).toOption.collect { case x: Q if x.isExact => x.toRational } match {
          case Some(n) => quantity(values.power(Quantity.lazify(p.value), pureValue(q)), simplify(p.unit.power(n)))
          case None => Left(s"the exponent of a quantity in ${p.unit.symbol} must be an exact rational")
        }
      }
    } yield r

    def squareRoot(x: QE): QE = x.flatMap { q =>
      quantity(values.squareRoot(Quantity.lazify(q.value)), if q.unit == Dimensionless then Dimensionless else simplify(q.unit.power(com.phasmidsoftware.number.core.inner.Rational.half)))
    }

    def sine(x: QE): QE = function("sin", values.sine)(x)

    def cosine(x: QE): QE = function("cos", values.cosine)(x)

    def ln(x: QE): QE = function("ln", values.ln)(x)

    def exp(x: QE): QE = function("exp", values.exp)(x)

    def sinh(x: QE): QE = function("sinh", values.sinh)(x)

    def cosh(x: QE): QE = function("cosh", values.cosh)(x)

    // A sequence and its functions (#1101) are dimensionless; the expression algebra checks the rest, and says
    // what is wrong with a Noop, which becomes the formula's failure (#1111).
    private def checked(x: Expression): QE = x match {
      case Noop(m) => Left(m)
      case _ => pure(x)
    }

    private def dimensionless(what: String)(x: QE): Either[String, Expression] = x.flatMap { q =>
      if isDimensionless(q.unit) then Right(pureValue(q))
      else Left(s"$what must be dimensionless, not in ${q.unit.symbol}")
    }

    override def sequence(name: String): QE = checked(values.sequence(name))

    override def convergents(x: QE): QE =
      dimensionless("the argument of convergents")(x).flatMap(v => checked(values.convergents(v)))

    override def sequenceFunction(f: String, s: QE, n: QE): QE = for {
      a <- dimensionless(s"the sequence of $f")(s)
      b <- dimensionless(if f == "limit" then "the tolerance of limit" else s"the index of $f")(n)
      r <- checked(values.sequenceFunction(f, a, b))
    } yield r

    // A series (#1113) is dimensionless, and so must be its arguments: taylor(sin, 0, 2 m) is refused.
    override def taylor(f: String, a: QE, x: QE): QE = for {
      p <- dimensionless(s"the point a Taylor series of $f is about")(a)
      q <- dimensionless(s"the point a Taylor series of $f is at")(x)
      r <- checked(values.taylor(f, p, q))
    } yield r

    override def series(s: QE): QE =
      dimensionless("the sequence of series")(s).flatMap(v => checked(values.series(v)))
  }
}

/**
  * A formula that does not parse, or whose units do not combine.
  *
  * @param message what went wrong.
  */
case class QuantityFormulaException(message: String) extends RuntimeException(message)
