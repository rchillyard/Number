/**
  * This code can be used as a template for using Flog, the functional logger.
  */

import com.phasmidsoftware.flog.{Flog, Loggable, Loggables}
import com.phasmidsoftware.number.core.inner.{Rational, Value}
import com.phasmidsoftware.number.core.numerical.{Field, FuzzyNumber}

val flog: Flog = Flog[FuzzyNumber]

import flog.*

import scala.util.Try

implicit object LoggableRational extends Loggable[Rational] {
  def toLog(t: Rational): String = t.toString
}

implicit object LoggableValue extends Loggable[Value] {
  def toLog(t: Value): String = Value.valueToString(t, skipOne = false)
}

implicit object LoggableNumber extends Loggable[FuzzyNumber] {
  def toLog(t: FuzzyNumber): String = t.render
}

implicit object LoggableField extends Loggable[Field] {
  def toLog(t: Field): String = t.render
}

implicit val tryIntLoggable: Loggable[Try[Int]] = new Loggables {}.tryLoggable
implicit val optNumberLoggable: Loggable[Option[FuzzyNumber]] = new Loggables {}.optionLoggable

val number = FuzzyNumber.one
"example of using Flog for 1" !! number

