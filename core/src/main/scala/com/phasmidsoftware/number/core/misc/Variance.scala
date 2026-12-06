/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.misc

import scala.language.postfixOps

/**
  * Object defining a set of mathematical operations related to variance and statistical computations.
  */
object Variance {
  /**
    * Computes the sum of the squares of the elements in the given sequence.
    *
    * @param xs a sequence of Double values
    * @return the sum of the squares of the elements in the sequence
    */
  def sumOfSquares(xs: Seq[Double]): Double =
    xs map (x => x * x) sum

  /**
    * Computes the sum of the squares of two Double values.
    *
    * @param x the first Double value
    * @param y the second Double value
    * @return the sum of the squares of the two provided Double values
    */
  def sumOfSquares(x: Double, y: Double): Double =
    sumOfSquares(Seq(x, y))

  /**
    * Computes the square root of the sum of squares of the elements in the given sequence.
    *
    * @param xs a sequence of Double values
    * @return the square root of the sum of the squares of the elements in the sequence
    */
  def rootSumSquares(xs: Seq[Double]): Double =
    math.sqrt(sumOfSquares(xs))

  /**
    * Computes the square root of the sum of the squares of two Double values.
    *
    * @param x the first Double value
    * @param y the second Double value
    * @return the square root of the sum of the squares of the two input values
    */
  def rootSumSquares(x: Double, y: Double): Double =
    rootSumSquares(Seq(x, y))

  /**
    * Calculates the root-mean-square of a sequence of doubles.
    *
    * @param xs a sequence of Double values for which the root-mean-square is to be computed
    * @return the root-mean-square value of the given sequence
    */
  def rootMeanSquare(xs: Seq[Double]): Double =
    math.sqrt(sumOfSquares(xs) / xs.size)

  /**
    * Computes the root-mean-square of two given Double values.
    *
    * @param x the first value
    * @param y the second value
    * @return the root-mean-square of the two input values
    */
  def rootMeanSquare(x: Double, y: Double): Double =
    rootMeanSquare(Seq(x, y))

  /**
    * Combines the relative standard deviations of two INDEPENDENT quantities into the relative
    * standard deviation of their product:
    *
    * `σ²(XY)/(XY)² = σ²(X)/X² + σ²(Y)/Y² + σ²(X)σ²(Y)/(X²Y²)`
    *
    * so that, with x and y the two relative standard deviations, the result is
    * `√(x² + y² + x²y²)`.
    *
    * This is EXACT, not an approximation: for independent X and Y,
    * `Var(XY) = X̄²σ²(Y) + Ȳ²σ²(X) + σ²(X)σ²(Y)`, and dividing through by `(X̄Ȳ)²` gives the
    * formula above with no terms discarded. That is Goodman's result -- L. A. Goodman,
    * "On the Exact Variance of Products", Journal of the American Statistical Association 55
    * (292), December 1960, pp. 708-713, extended to K variables in JASA 57 (1962). The third
    * term is the one the delta method drops; Goodman's point was that dropping it is a choice.
    *
    * DIMENSIONS: x and y must be RELATIVE standard deviations, hence dimensionless. The formula
    * is homogeneous only then, since `x²y²` cannot be added to `x²` otherwise. Dividing through by
    * `(X̄Ȳ)²` is what removes the means, and it is also what removes the dimensions: a product's
    * absolute sigma is not a function of the two operand sigmas ALONE, because Goodman's identity
    * needs the means as well.
    *
    * That is a statement about this form, not about what is possible. The absolute form
    * `σ²(XY) = μy²σ²(X) + μx²σ²(Y) + σ²(X)σ²(Y)` is equally exact and needs no division by a
    * value, and the means ARE available: `Fuzziness.combine` receives both and discards them
    * before `composeFuzz`. `FuzzyNumber.composeDyadicFuzzy` already takes that route for a zero
    * product, where the ratio is infinite and relative space is impossible. Whether it should be
    * the general route is #716.
    *
    * NOTE (#714): the third term used to be `xy` rather than `x²y²`. That is the `ρ = ½` case of
    * the CORRELATED formula `x² + y² + 2ρxy`, so it overstated the uncertainty of every product
    * in the library — by up to `√(3/2)`, 22.5%, which it reaches when `x = y`. For relative
    * uncertainties much smaller than one, `xy` is the same order as `x²` and `y²` while `x²y²` is
    * negligible, so the substitution was not small.
    *
    * The exact form is also ASSOCIATIVE and COMMUTATIVE, which the `xy` form is not. Writing
    * `f = convolution(x, y)`, the formula says exactly that `1 + f² = (1 + x²)(1 + y²)`: the
    * operation is conjugate to multiplying `1 + σ²`, and multiplication is associative. This is
    * why `(a*b)*c` and `a*(b*c)` now agree on their fuzz. See `Gaussian.convolutionProduct`,
    * whose `else` branch is the `ρ = 1` case for fully correlated operands.
    *
    * @param x the relative standard deviation of the first quantity
    * @param y the relative standard deviation of the second quantity
    * @return the relative standard deviation of the product
    */
  def convolution(x: Double, y: Double): Double = {
    val x2 = x * x
    val y2 = y * y
    math.sqrt(x2 + y2 + x2 * y2)
  }
}
