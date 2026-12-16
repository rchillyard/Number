/**
  * This is an example worksheet for Mill.
  *
  * NOTE the mill evaluates through a MathAlgebra (#768): the same mill gives an Expression,
  * a Double or a rendering, according to the algebra.
  */

import com.phasmidsoftware.number.algebra.grammar.{MathAlgebra, PlainRendering}
import com.phasmidsoftware.number.algebra.grammar.mill.Mill
import com.phasmidsoftware.number.expression.expr.Expression

// Should be Some(102)...
val maybeMill1: Option[Mill] = Mill.parse("12  34  +  56  +  78  -  90  +  12  -  ").toOption
val maybeExpression1: Option[Expression] = maybeMill1.flatMap(_.evaluate[Expression])
val x1 = maybeExpression1.map(_.materialize)
val d1 = maybeMill1.flatMap(_.evaluate(using MathAlgebra.double))
val r1 = maybeMill1.flatMap(_.evaluate(using PlainRendering)).map(_.text)

// Should be Some(102)...
val maybeMill2: Option[Mill] = Mill.parseInfix("12 + 34  +  56  -  78  +  90  -  12").toOption
val maybeExpression2: Option[Expression] = maybeMill2.flatMap(_.evaluate[Expression])
val x2 = maybeExpression2.map(_.materialize)
x2.get
