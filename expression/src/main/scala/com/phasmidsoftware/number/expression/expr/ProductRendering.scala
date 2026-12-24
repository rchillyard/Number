/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.{RationalNumber, WholeNumber}
import com.phasmidsoftware.number.core.inner.Notation.{sCubeRootSign, sFourthRootSign, sMiddleDot, sSquareRoot}

/**
  * How a product renders, for `BiFunction` and `Aggregate` alike (#825).
  *
  * The factors are written in the order: an exact number, then a surd, then `i`, then `𝛑`, then
  * everything else in its existing order. The leading number, surd, `i` and `𝛑` are juxtaposed, as
  * in mathematical notation, and everything after them is joined by a middle dot. So `ln(i)` renders
  * as `½i𝛑`, `π / 2` as `½𝛑`, `i * 2` as `2i`, `π * √2` as `√2𝛑`, and `(2 + 3) * 4` as
  * `4·(2 + 3)`. A coefficient of 1 is omitted when something follows it, as `Angle` does.
  *
  * NOTE a surd is a factor written with a root symbol, `√`, `∛` or `∜`, which is how both a root
  * expression such as `2 ∧ ½` and an `InversePower` value render. It is recognized by its rendering
  * because that is what the rule is about: where the root symbol goes.
  *
  * NOTE a product has no parentheses of its own: `·` and juxtaposition bind tighter than `+`. Only a
  * power needs them around a product operand, since `½𝛑 ^ 2` would not say which is squared; see
  * `BiFunction.renderAsExpression`. A sum has none of its own either, since 1.15.0 (#906), so it is
  * `grouped` wherever it is an operand of something that binds tighter: `2·(1 + 𝛑)`.
  *
  * NOTE `toString` keeps the infix `*` form. `toLatex` writes the factors in the same order, `ordered`,
  * joined by `\cdot` (#906): it kept the order as written, so lazymath's e × 2 rendered as 2·e and
  * was written `\mathrm{e} \cdot 2`. Multiplication is commutative, so the reordering changes the
  * presentation, not the value.
  */
private[expr] object ProductRendering {

  /**
    * @param factors the factors of a product, which may themselves be products.
    * @return the rendering of their product.
    */
  def render(factors: Seq[Expression]): String = {
    val (run, others) = split(factors)
    val runString = run match {
      case Seq() =>
        None
      case Seq(n, tail*) if tail.nonEmpty && n.render == "1" =>
        Some(tail.map(_.render).mkString)
      case xs =>
        Some(xs.map(_.render).mkString)
    }
    (runString.toSeq ++ others.map(grouped)).mkString(sMiddleDot)
  }

  /**
    * @param factors the factors of a product, which may themselves be products.
    * @return the factors in the order `render` writes them, with a leading 1 dropped when something
    *         follows it (#906).
    */
  def ordered(factors: Seq[Expression]): Seq[Expression] = {
    val (run, others) = split(factors)
    run ++ others match {
      case Seq(one, tail*) if tail.nonEmpty && one.render == "1" =>
        tail
      case xs =>
        xs
    }
  }

  /**
    * @return true if `x`, once simplified, is a sum, so that it needs parentheses as an operand of
    *         anything that binds tighter than `+` (#906).
    */
  def isSum(x: Expression): Boolean = x.simplify match {
    case BiFunction(_, _, Sum) =>
      true
    case Aggregate(Sum, _) =>
      true
    case _ =>
      false
  }

  /**
    * @return the rendering of `x` as an operand of something that binds tighter than `+`: in
    *         parentheses if it is a sum, since a sum has none of its own (#906).
    */
  def grouped(x: Expression): String =
    if isSum(x) then s"(${x.render})" else x.render

  /**
    * The juxtaposed run (an exact number, a surd, `i`, `𝛑`) and everything after it.
    */
  private def split(factors: Seq[Expression]): (Seq[Expression], Seq[Expression]) = {
    val all = flatten(factors)
    val (numbers, notNumbers) = all.partition(isExactNumber)
    val (surds, notSurds) = notNumbers.partition(isSurd)
    val (is, notI) = notSurds.partition(_ == I)
    val (pis, rest) = notI.partition(_ == Pi)
    (numbers.take(1) ++ surds.take(1) ++ is.take(1) ++ pis.take(1), numbers.drop(1) ++ surds.drop(1) ++ is.drop(1) ++ pis.drop(1) ++ rest)
  }

  /**
    * @return true if `x`, once simplified, is a product, so that it needs parentheses as the operand
    *         of a power.
    */
  def isProduct(x: Expression): Boolean = x.simplify match {
    case BiFunction(_, _, Product) =>
      true
    case Aggregate(Product, _) =>
      true
    case _ =>
      false
  }

  private def flatten(xs: Seq[Expression]): Seq[Expression] = xs flatMap {
    case BiFunction(a, b, Product) =>
      flatten(Seq(a, b))
    case Aggregate(Product, ys) =>
      flatten(ys)
    case x =>
      Seq(x)
  }

  private def isSurd(x: Expression): Boolean = {
    val rendered = x.render
    RootSigns exists (s => rendered.startsWith(s))
  }

  /**
    * The square, cube and fourth roots, as `Notation` writes them.
    */
  private val RootSigns: Seq[String] = Seq(sSquareRoot, sCubeRootSign, sFourthRootSign)

  private def isExactNumber(x: Expression): Boolean = x match {
    case v: ValueExpression =>
      v.value match {
        case _: WholeNumber | _: RationalNumber =>
          true
        case _ =>
          false
      }
    case _ =>
      false
  }
}
