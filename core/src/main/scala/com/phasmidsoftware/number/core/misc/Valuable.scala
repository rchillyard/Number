package com.phasmidsoftware.number.core.misc

/**
  * @author scalaprof
  */
@deprecated("an unused course prototype of lazy evaluation, superseded by Expression: removed in 1.15.0 (#930)", "1.14.1")
trait Valuable[X] {
  def get: X
}
