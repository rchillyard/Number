/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.expression.expr

import com.phasmidsoftware.number.algebra.eager.{RationalNumber, WholeNumber}
import com.phasmidsoftware.number.core.inner.Notation.{sCubeRoot, sCubeRootSign, sFourthRootSign, sMiddleDot, sSquareRoot}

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
  * NOTE a product has no parentheses of its own: `·` and juxtaposition bind tighter than `+`, and a
  * sum renders its own parentheses. Only a power needs them around a product operand, since
  * `½𝛑 ^ 2` would not say which is squared; see `BiFunction.renderAsExpression`.
  *
  * NOTE this is `render` only. `toString` keeps the infix `*` form, and `toLatex` is unchanged.
  * Multiplication is commutative, so the reordering changes the presentation, not the value.
  */
private[expr] object ProductRendering {

  /**
    * @param factors the factors of a product, which may themselves be products.
    * @return the rendering of their product.
    */
  def render(factors: Seq[Expression]): String = {
    val all = flatten(factors)
    val (numbers, notNumbers) = all.partition(isExactNumber)
    val (surds, notSurds) = notNumbers.partition(isSurd)
    val (is, notI) = notSurds.partition(_ == I)
    val (pis, rest) = notI.partition(_ == Pi)
    val run = numbers.take(1) ++ surds.take(1) ++ is.take(1) ++ pis.take(1)
    val others = numbers.drop(1) ++ surds.drop(1) ++ is.drop(1) ++ pis.drop(1) ++ rest
    val runString = run match {
      case Seq() =>
        None
      case Seq(n, tail*) if tail.nonEmpty && n.render == "1" =>
        Some(tail.map(_.render).mkString)
      case xs =>
        Some(xs.map(_.render).mkString)
    }
    (runString.toSeq ++ others.map(_.render)).mkString(sMiddleDot)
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
    * The square, cube and fourth roots, as `Notation` writes them; `³√` is the cube root as a
    * `Representation` writes it.
    */
  private val RootSigns: Seq[String] = Seq(sSquareRoot, sCubeRootSign, sFourthRootSign, sCubeRoot)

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
