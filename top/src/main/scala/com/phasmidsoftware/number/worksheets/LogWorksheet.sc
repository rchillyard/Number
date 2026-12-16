/**
  * This worksheet illustrates the use of core Log-representation numbers..
  */

import com.phasmidsoftware.number.core.inner.{Euler, NatLog}
import com.phasmidsoftware.number.core.numerical.{Constants, FuzzyNumber}

// One way to express e
FuzzyNumber(1, NatLog)
// Another way to express e
FuzzyNumber.e

val iPi = FuzzyNumber.pi.multiply(Constants.i)

FuzzyNumber.e.power(iPi).add(Constants.one)

// Euler's identity (should result in -1):
val minusOne = FuzzyNumber.e.power(iPi).render

// We can also get -1 the following way:
val EulersIdentity = FuzzyNumber(1, Euler)
EulersIdentity.simplify

// What about finding the log of a number?
// Here he want to know the natural log of `e` (1 obviously)
FuzzyNumber.e.ln

// What about the natural log of 2?
FuzzyNumber.two.ln






