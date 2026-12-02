/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import scala.language.implicitConversions
import scala.util.Try

/**
  * These converters are used by `tryMap` and `transpose`.
  *
  * NOTE: these used to live in `FP`, the general functional-programming utility of the
  * core module. They are `Rational`-specific and every call site is in this package
  * (`Value` and `Operations`), so carrying them in `FP` only gave a bottom-level utility
  * a dependency on the numeric tower (issue #632).
  */
object Converters {
  implicit def convertIntToRational(x: Int): Either[Option[Double], Rational] = Right(Rational(x))

  implicit def convertRationalToOptionalDouble(x: Rational): Option[Double] = Try(x.toDouble).toOption
}
