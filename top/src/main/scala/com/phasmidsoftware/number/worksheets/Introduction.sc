// Introduction.sc
// This is an introduction to the Number library: its constants, Euler's identity, an infinite series,
// and a transcendental function.

import com.phasmidsoftware.number.algebra.eager.Eager.{e, i, iPi, infinity, one, phi, pi, root2, zero}
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical.Convergence.PSeries
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.NumberOps
import com.phasmidsoftware.number.core.numerical.{Constants, InfiniteSeries, FuzzyNumber, RealField}
import com.phasmidsoftware.number.expression.expr.{E, Exp, ExpressionPrelude, L2, Literal, Transcendental}

import scala.util.*

/**
  * This should output the following: List(0, 1, 𝛑, e, 𝛗, √2, √-1, ∞)
  */
val constants: Seq[String] = Seq(zero, one, pi, e, phi, root2, i, infinity) map (_.render)
println(constants)

/**
  * This demonstrates Euler's identity.
  * [[https://en.wikipedia.org/wiki/Euler%27s_identity]]
  * The output should be -1.
  */
val negOne = E ∧ Literal(iPi)
println(negOne.render)

/**
  * This demonstrates the "Basel" problem, another famous problem solved first by Euler.
  * [[https://en.wikipedia.org/wiki/Basel_problem]]
  * This should output the following: 3.141593*
  * NOTE that it converges slowly, but the estimate adds the midpoint of the interval the omitted tail
  * is known to lie in, 1/1000 to 1/999, so 999 terms give π to about 3E-10 (#860).
  */
val basel: InfiniteSeries[FuzzyNumber] = InfiniteSeries(LazyList.from(1).map(x => Rational(x).invert.power(2)), PSeries(2))
val stringsBasel = basel.render(10)
val epsilon = 1E-6
val xy = basel.evaluateToTolerance(epsilon)

xy match {
  case Success(x) =>
    val pi = FuzzyNumber(6).doMultiply(x).sqrt
    val piString = pi.render
    println(piString)
  case Failure(exception) =>
    println(s"error: $exception")
}

/**
  * The following should print ½i𝛑
  */
val x = ExpressionPrelude.ln(i)
println(x.render)

/**
  * This should print "ln(2)", then "exp(ln(2))", then "2"
  */
val y = L2
println(y.render)
val z: Transcendental = y.function(Exp)
println(z.render)
z.evaluateAsIs match {
  case Some(a) => println(a.render)
  case None =>
}
