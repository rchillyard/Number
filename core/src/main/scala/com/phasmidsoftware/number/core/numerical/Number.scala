/*
 * Copyright (c) 2023. Phasmid Software
 */

package com.phasmidsoftware.number.core.numerical

/**
  * `Number` was the trait that every core number implemented, with a companion that built them. Since
  * 1.14.0 there is one class, `FuzzyNumber`, which is exact when its fuzz is `None` (#330), and the
  * trait and its companion are merged into it (#823). These aliases keep code written against `Number`
  * compiling through 1.14.x; they go in 1.15.0.
  *
  * NOTE `Number` was renamed because algebra has a `Number` of its own, `algebra.eager.Number`, and a
  * file that imported both packages had to hide one of them (#823).
  */
@deprecated("use FuzzyNumber", "1.14.0")
type Number = FuzzyNumber

/**
  * The companion of `FuzzyNumber`, by its old name: `Number(1)`, `Number.pi`, `Number.parse("2.5*")`.
  */
@deprecated("use FuzzyNumber", "1.14.0")
val Number: FuzzyNumber.type = FuzzyNumber
