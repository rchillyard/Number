/**
  * This is an example worksheet for MillParser.
  */

import com.phasmidsoftware.number.algebra.grammar.mill.MillParser

val p = MillParser
p.parseMill("12  34  +  56  +  78  -  90  +  12  -  ")

p.parseMill("73 24 <> -")
