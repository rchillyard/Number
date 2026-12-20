package com.phasmidsoftware.number.core.inner
import com.phasmidsoftware.number.core.misc.{Bounded, DiFunc, DiFuncBase, Exact, Fuzzy, MathFunctions}

import scala.annotation.nowarn

// NOTE Fuzzy.FuzzyIsFractional is written out, not imported: importing a member of a deprecated object warns (#930).

/**
  * This abstract class is the base class for various functions used by LazyNumber algebra.
  * It's not that the functions are lazy, it's that they are used by the LazyNumber module.
  *
  * @author scalaprof
  */

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
abstract class LazyFunction[X: Numeric] extends (X => X) {
  /**
    * Compose two functions, such that, when applied, parameter f is applied first
    */
  def composeX(f: X => X): X => X =
    if (isInstanceOf[Known[X]])
      LazyFunction.merge(this.asInstanceOf[Known[X]], f) match {
        case Some(g) => g
        case None => Composed(this, f)
      }
    else
      Composed(this, f)

  override def compose[A](g: A => X): A => X = composeX(g.asInstanceOf[X => X]).asInstanceOf[A => X]
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
abstract class KnownDifferentiableFunction[X](name: String, g: X => X, ds: X => Double*) extends DifferentiableFunction[X](g, ds *) {
  override lazy val toString: String = name
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
abstract class DifferentiableFunction[X](g: X => X, ds: X => Double*) extends DiFuncBase[X](g, ds *) with (X => X) {
  def apply(x: X): X = g(x)
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
abstract class Known[X: Numeric](name: String) extends LazyFunction[X] {
  override lazy val toString: String = name
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case class Identity[X: Numeric]() extends Known[X]("Identity") {
  def apply(x: X): X = x
}

// This (or something like it) is required if we have filter in LazyNumber
//case class NoFunction[X : Numeric]() extends Known[X]("NoFunction") {
//    def apply(x: X): X = summon[Numeric[X]].zero
//}

/**
  * the order of the parameters is significant. The result of applying this function is:
  * f(g(x))
  */
@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case class Composed[X: Numeric](f: X => X, g: X => X) extends LazyFunction[X] {
  override def toString = s"$f($g(_))"

  def apply(x: X): X = f(g(x))
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
@nowarn("cat=deprecation") // NOTE a constructor's signature is outside its class's deprecation (#930)
case class ComposedDifferentiable[X: Numeric](g1: DiFunc[X], g2: DiFunc[X]) extends LazyFunction[X] with DiFunc[X] {
  override def toString = s"$g1($g2(_))"

  lazy val arity: Int = if (g1.arity == g2.arity) g1.arity else throw new UnsupportedOperationException(s"composed differentiable function with different arities: ${g1.arity}, ${g2.arity}")

  // This is the so-called "Chain Rule" of differentiation
  def df_dx(i: Int): X => Double = { x => g1.df_dx(i)(g2.f(x)) * g2.df_dx(i)(x) }

  // NOTE g1 after g2, as toString and df_dx (the chain rule) have it (#304).
  lazy val f: X => X = g1.f.compose(g2.f)

  def apply(x: X): X = //g1.f(g2.f(x))
    f.apply(x)
}

/**
  * the order of the parameters is significant. The result of applying this function is:
  * g(f(x))
  */
@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case class AndThen[X: Numeric](f: X => X, g: X => X) extends LazyFunction[X] {
  override def toString = s"$f andThen $g"

  def apply(x: X): X = g(f(x))
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case class Sum[X: Numeric](y: X) extends Known[X](s"add $y") {
  def apply(x: X): X = summon[Numeric[X]].plus(x, y)
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case class Product[X: Numeric](y: X) extends Known[X](s"times $y") {
  def apply(x: X): X = summon[Numeric[X]].times(x, y)
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
@nowarn("cat=deprecation") // NOTE a constructor's signature is outside its class's deprecation (#930)
case class ExpDifferentiable[X]()(ev: Fuzzy.FuzzyIsFractional) extends KnownDifferentiableFunction[X](
  Notation.sExp,
  Exp[X]()(using summon[Fuzzy.FuzzyIsFractional].asInstanceOf[Numeric[X]]),
  x => MathFunctions.exp(summon[Fuzzy.FuzzyIsFractional].asInstanceOf[Numeric[X]].toDouble(x)).get // NOTE we allow get in this context
)

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case class Exp[X]()(implicit ev: Numeric[X]) extends Known[X](Notation.sExp) {
  def apply(x: X): X = x match {
    case Exact(y) =>
      Exact(MathFunctions.exp(y).get).asInstanceOf[X] // NOTE we allow get in this context
    case Bounded(mu, delta) =>
      ev match {
        // CONSIDER shouldn't we be adding mu to delta? (#305)
        case numeric: Fuzzy.FuzzyIsFractional => numeric.fromDoubles(MathFunctions.exp(mu).get, delta).asInstanceOf[X] // NOTE we allow get in this context
        case _ => throw new UnsupportedOperationException(s"cannot convert $x to Fuzzy")
      }

    case _ =>
      MathFunctions.exp(summon[Numeric[X]].toDouble(x)).asInstanceOf[X]
  }
}

// Arbitrary function that is named for debugging purposes only
@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case class Named[X: Numeric](name: String, f: X => X) extends LazyFunction[X] {
  override def toString = s"$name"

  def apply(x: X): X = f(x)
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
object LazyFunction {
  def merge[X: Numeric](f: Known[X], g: X => X): Option[X => X] = {
    val q = summon[Numeric[X]]
    f match {
      case Sum(a) => g match {
        case Sum(b) => val r = q.plus(a, b); Some(if (r == q.zero) Identity() else Sum(r));
        case Identity() => Some(f);
        case _ => None
      }
      case Product(a) => g match {
        case Product(b) => val r = q.times(a, b); Some(if (r == q.one) Identity() else Product(r));
        case Identity() => Some(f);
        case _ => None
      }
      case Identity() => Some(g)
      //      case _ => g match { case Identity() => Some(f); case _ => None}
    }
  }

  implicit object IntLazyFunction extends Identity[Int]

  implicit object RationalLazyFunction extends Identity[Rational]

  implicit object DoubleLazyFunction extends Identity[Double]

  implicit object FuzzyLazyFunction extends Identity[Fuzzy]

}