/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.inner

import org.scalacheck.Prop.{forAll, propBoolean}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers

import scala.util.control.NonFatal
import scala.util.{Failure, Success}

/**
  * Created by scalaprof on 10/4/16.
  *
  * NOTE: the Double property constrains its domain to inputs whose reciprocal is finite. It used
  * to fail intermittently for a subnormal x, where 1.0 / x overflows (#601); the advice then was
  * to re-run, which is what kept the underlying defect in createExact alive.
  *
  * NOTE these are ScalaCheck properties run by ScalaTest through `Checkers`, not a ScalaCheck
  * `Properties` class run by ScalaCheck's own sbt framework. That framework hands sbt one nested
  * task per property, all under the suite's name. sbt adds those results together when tests run
  * in parallel, but its serial runner keeps only the last result recorded under a name, which is
  * the suite's own empty one. So with `parallelExecution := false` (#623) the five properties ran
  * and vanished from `executeTests`: testAll's TOTAL read five low, and a failing property would
  * have been dropped from the failure count too (#843).
  *
  * NOTE 2 `minSuccessful = 100` is ScalaCheck's own default, which these properties had before.
  * `Checkers` would otherwise default to 10 (see NumberLawSpec).
  */
class RationalPropertySpec extends AnyFunSuite with Checkers {

  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 100)

  import com.phasmidsoftware.number.core.inner.Rational.r

  test("FromString") {
    check(forAll { (a: Int, b: Short) =>
      val r: Rational = r"$a/$b"
      RationalTesting.hasCorrectRatio(r, a, b.toLong)
    })
  }

  test("FromIntAndShort") {
    check(forAll { (a: Int, b: Short) =>
      val _a: BigInt = BigInt(a) * 1000
      val r = Rational(_a, b)
      RationalTesting.hasCorrectRatio(r, _a, b.toLong)
    })
  }

  test("Addition") {
    check(forAll { (a: Long, b: Short, c: Int, d: Short) =>
      val r1 = Rational(a, b)
      val r2 = Rational(c, d)
      val r = r1 + r2
      try RationalTesting.hasCorrectRatio(r, (BigInt(a) * d.toInt) + (BigInt(c) * b.toInt), b.toLong * d)
      catch {
        case NonFatal(x) => throw new Exception(s"a=$a, b=$b, c=$c, d=$d => $r1 + $r2 = $r (${r.n}/${r.d}) caused by ${x.getLocalizedMessage}")
      }
    })
  }

  test("Double") {
    check(forAll { (x: Double) =>
      import org.scalactic.Tolerance.*
      import org.scalactic.TripleEquals.*
      // NOTE the property is about a round trip through the reciprocal, so it only means anything
      // where the reciprocal exists as a Double. For a subnormal x, 1.0 / x overflows to Infinity,
      // and there is no Rational to compare against -- which used to surface as a NumberFormatException
      // from createExact and an intermittent build failure (#601).
      (x != 0.0 && (1.0 / x).isFinite) ==> {
        // NOTE createExact already goes through BigDecimal.valueOf(x), the shortest decimal that
        // reads back as x, and fails unless the Rational it builds converts back to x (#377).
        val ry = Rational.createExact(x)
        val sy = Rational.createExact(1.0 / x)
        (for (r <- ry; s <- sy) yield r * s) match {
          case Success(z) => z.toDouble === 1.0 +- 1E-6
          case Failure(x) => fail(s"exception: $x")
        }
      }
    })
  }

  test("Division") {
    check(forAll { (a: Short, b: Short) =>
      try Rational(a.toLong, b.toLong).render != ""
      catch {
        case NonFatal(x) => throw new Exception(s"in Rational($a,$b) caused by ${x.getLocalizedMessage}")
      }
    })
  }
}
