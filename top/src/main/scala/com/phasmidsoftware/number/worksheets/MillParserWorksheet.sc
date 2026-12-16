/**
  * This is an example worksheet for MillParser.
  */

import com.phasmidsoftware.number.algebra.grammar.MathAlgebra
import com.phasmidsoftware.number.algebra.grammar.mill.MillParser

val p = MillParser
p.parseMill("12  34  +  56  +  78  -  90  +  12  -  ")

val my = p.parseMill("73 24 <> -")
my.isSuccess
given MathAlgebra[Double] = MathAlgebra.double
my.get.evaluate // should be Some(-49.0) // NOTE Expected value not checked.
