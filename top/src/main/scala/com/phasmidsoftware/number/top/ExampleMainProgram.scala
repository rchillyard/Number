/*
 * Copyright (c) 2026. Phasmid Software
 */

package com.phasmidsoftware.number.top

import com.phasmidsoftware.number.algebra.core.{Renderable, Valuable}
import com.phasmidsoftware.number.algebra.eager.{Eager, RationalNumber}
import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps

@main def exampleMainProgram(): Unit =
  import expr.*

  // Method 1: Start with the identity operator
  val expr0 = ∅ + 1 + 2 * 3 // lazy 7
  val expr1 = ∅ * 1 * 2 * 3 // lazy 6

  // Method 2: String interpolators
  val expr2 = math"1 + 2 * 3" // resulting type is eager, in particular, WholeNumber(7)
  val expr3 = lazymath"$expr1∧2 + 3 * $expr1 - 5" // resulting type is a simplified Expression with (lazy) value 49
  val expr4 = puremath"1 + 2 * 3" // resulting type is lazy 7
  val expr5: RationalNumber = math"\frac{22}{7}".asInstanceOf[RationalNumber] // resulting type is eager, in particular RationalNumber(r"22/7"), a recurring decimal

  // Method 3: Predefined constants
  val expr6 = one + 2 * 3 // lazy 7
  val expr7 = π / 2 // lazy ½𝛑
  val expr8 = sin(expr7) // lazy 1

  // Method 4: Explicit type annotation
  val expr9: Expression = 1 + 2 // lazy 3

  // Example of why we use lazy values
  val expr10: Eager = math"(√3+1)*(√3-1)" // eager 2

  // NOTE toLatex needs a LatexRenderer for the static type, and there is none for Valuable:
  // only for Eager and Expression, so each is matched to its own.
  def latex(x: Valuable): String = x match
    case e: Eager => e.toLatex
    case e: Expression => e.toLatex
    case _ => x.render

  for (x: Valuable <- Seq(expr0, expr1, expr2, expr3, expr4, expr5, expr6, expr7, expr8, expr9, expr10))
    println(s"${x.render}: ${latex(x)}")
//  println(expr0.toLatex)
//  println(expr1.toLatex)
//  println(expr2.toLatex)
//  println(expr3.toLatex)
//  println(expr4.toLatex)
//  println(expr5.toLatex)
//  println(expr6.toLatex)
//  println(expr7.toLatex)
//  println(expr8.toLatex)
//  println(expr9.toLatex)
//  println(expr10.toLatex)
