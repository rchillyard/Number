/*
 * Copyright (c) 2023-2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.misc

/**
  * The general-purpose exception of the core module.
  *
  * NOTE: this used to be declared at the foot of `Number.scala`, which put every
  * bottom-level utility that throws one -- `FP`, `Bumperator`, `ContinuedFraction` --
  * in a dependency cycle with the numeric tower (issue #632). It has no dependencies
  * of its own, so it belongs below everything that uses it.
  *
  * @param str the message.
  */
case class CoreException(str: String) extends Exception(str)

/**
  * As `CoreException`, but carrying the throwable that caused it.
  *
  * @param str the message.
  * @param e   the cause.
  */
case class CoreExceptionWithCause(str: String, e: Throwable) extends Exception(str, e)

/**
  * The exception thrown when two fuzzy quantities cannot be combined.
  *
  * NOTE: this used to be declared at the foot of `numerical/FuzzyNumber.scala`, which put the
  * fuzziness model -- which throws it and which has no other business with `FuzzyNumber` -- in
  * `core.numerical` purely by association (issues #640 and #631). The same arrangement sent
  * `CoreException` above down here in #632.
  */
case class FuzzyNumberException(str: String) extends Exception(str)
