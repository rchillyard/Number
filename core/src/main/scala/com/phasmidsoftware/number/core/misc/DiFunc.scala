/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.misc

/**
  * @author scalaprof
  *
  *         This trait defines a differentiable function and is used by Fuzzy
  */
@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
trait DiFunc[X] {
  /**
    * @return the number of independent variables in the function
    */
  def arity: Int

  /**
    * @return the function which transforms a value into a different value (THE function)
    */
  def f: X => X

  /**
    * @param i which variable we want the partial derivative for (0<=i<arity)
    * @return the partial derivative of f with respect to the ith variable
    */
  def df_dx(i: Int): X => Double
}

/**
  * Base class for trait DiFunc
  *
  * @param g  function which transforms value (THE function)
  * @param ds a variable number of one-functions
  */
@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
abstract class DiFuncBase[X](g: X => X, ds: (X => Double)*) extends DiFunc[X] {
  lazy val arity: Int = ds.size

  lazy val f: X => X = g

  def df_dx(i: Int): X => Double =
    if (i < arity) ds(i)
    else throw new UnsupportedOperationException(s"no partial derivative defined for $i")
}

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case class Power(y: Double) extends DiFuncBase[Double](x => math.pow(x, y), x => y * math.pow(x, y - 1), x => math.log(x) * math.pow(x, y))

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case class Times(y: Double) extends DiFuncBase[Double](x => x * y, _ => y, x => x)

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case object Negative extends DiFuncBase[Double](x => -x, _ => -1.0)

@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
case object Inverse extends DiFuncBase[Double](x => 1.0 / x, x => -1.0 / x / x)
