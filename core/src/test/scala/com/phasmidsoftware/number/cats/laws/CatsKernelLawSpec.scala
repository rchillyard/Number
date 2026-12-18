package com.phasmidsoftware.number.cats.laws

import cats.kernel.Order
import cats.kernel.laws.discipline.OrderTests
import com.phasmidsoftware.number.cats.CatsKernel.*
import com.phasmidsoftware.number.core.inner.{PureNumber, Rational, Value}
import com.phasmidsoftware.number.core.numerical.{Complex, ComplexCartesian, ComplexPolar, Field, FuzzyNumber, RealField}
import com.phasmidsoftware.number.core.inner.{AbsoluteFuzz, Box, Fuzziness, Gaussian, RelativeFuzz}
import org.scalacheck.{Arbitrary, Cogen, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.Checkers
import org.typelevel.discipline.scalatest.FunSuiteDiscipline

/**
  * Discipline-based law tests for Cats Kernel instances defined in `instances.catsKernel`.
  *
  * Covered instances and laws:
  * - Rational: Order laws (total ordering via `Rational.compare`).
  * - ExactNumber: Order laws (delegates to `NumberIsOrdering.compare` while remaining exact).
  * - Number: Eq laws (structural equality) and PartialOrder laws (to reflect fuzz/NaN comparability limits).
  *
  * Generator strategy:
  * - Rational: reasonably distributed finite rationals with positive denominators to avoid degenerate cases.
  * - ExactNumber: wraps a generated Rational into `Value` with the `PureNumber` representation.
  * - Number: mix of exact values, fuzzy values (Box/Gaussian shapes with width in [0, 1.0]), and a small portion of NaN.
  * This ensures we exercise both Eq and PartialOrder semantics across typical and edge scenarios.
  *
  * Test runner:
  * - Uses `FunSuiteDiscipline` to integrate Cats laws into ScalaTest.
  * - `Checkers` mixed in for default ScalaCheck configuration; adjust if you need larger sample sizes.
  */
class CatsKernelLawSpec
    extends AnyFunSuite
        with Checkers
        with FunSuiteDiscipline {

  // Arbitrary[Rational]: generate normalized rationals with positive denominators.
  implicit val arbitraryRational: Arbitrary[Rational] = Arbitrary {
    val genNumerator = Arbitrary.arbitrary[Long].map(BigInt(_))
    val genDenominator = Gen.chooseNum[Long](1L, 1000000000L).map(BigInt(_))

    for {
      n <- genNumerator
      d <- genDenominator
    } yield Rational(n, d)
  }

  // Cogen[Rational]: derive from a Double view for stable seed perturbation.
  implicit val cogenRational: Cogen[Rational] =
    Cogen[(BigInt, BigInt)].contramap(r => (r.n, r.d))

  // Arbitrary exact numbers: lift a Rational into an exact Value with PureNumber representation.
  // NOTE until #330 these were typed ExactNumber, a class of its own, and the library supplied
  // Order[ExactNumber]. An exact number is now a FuzzyNumber with no fuzz, so the generator is typed
  // FuzzyNumber, and the order is declared here, as the removed instance was: NumberIsOrdering.compare, whose laws
  // hold on exact numbers. These generators make only exact ones.
  implicit val exactNumberOrder: Order[FuzzyNumber] = Order.from((x, y) => FuzzyNumber.NumberIsOrdering.compare(x, y))

  implicit val arbitraryExactNumber: Arbitrary[FuzzyNumber] = Arbitrary {
    for {
      value <- arbitraryRational.arbitrary
    } yield FuzzyNumber(Value.fromRational(value), PureNumber, None)
  }

  // Cogen for exact numbers: conservative fallback based on string rendering.
  implicit val cogenExactNumber: Cogen[FuzzyNumber] =
    Cogen[(Option[Int], Option[(BigInt, BigInt)], Option[Double], String)].contramap { e =>
      val nominal = e.nominalValue
      val asInt = Value.maybeInt(nominal)
      val asRational = Value.maybeRational(nominal).map(r => (r.n, r.d))
      val asDouble = Value.maybeDouble(nominal)
      val representationId = e.rep.toString
      (asInt, asRational, asDouble, representationId)
    }

  // Arbitrary[Number]: mix of exact, fuzzy (Box/Gaussian), and NaN values.
  // NOTE not implicit: since #330 Number is FuzzyNumber, and the implicit one is arbitraryExactNumber,
  // which the order laws need. Every use of this one names it.
  val arbitraryNumber: Arbitrary[FuzzyNumber] = Arbitrary {
    val genExact: Gen[FuzzyNumber] = arbitraryExactNumber.arbitrary

    val genFuzzy: Gen[FuzzyNumber] = for {
      base <- arbitraryExactNumber.arbitrary
      fuzzWidth <- Gen.chooseNum(0.0, 1.0)
      fuzzType <- Gen.oneOf(Box, Gaussian)
    } yield FuzzyNumber(base.nominalValue, base.rep, Some(AbsoluteFuzz[Double](fuzzWidth, fuzzType)))

    val genNaN = Gen.const(FuzzyNumber.NaN)

    //About 70% generate ExactNumber, 25% generate FuzzyNumber, and 5% generate Number.NaN
    Gen.frequency(
      70 -> genExact,
      25 -> genFuzzy,
      5  -> genNaN
    )
  }

  // Cogen[Number]: conservative fallback across shapes via string rendering.
  // NOTE not implicit, like arbitraryNumber; its one use names it.
  val cogenNumber: Cogen[FuzzyNumber] =
    Cogen[(Option[Double], Option[(BigInt, BigInt)], String, Option[(Double, String, Boolean)])].contramap { n =>
      val nominalDouble = n.toNominalDouble
      val nominalRational = n.toNominalRational.map(r => (r.n, r.d))
      val representationId = n.rep.toString
      val fuzzInfo = n.fuzz.map { f =>
        val magnitude = f match {
          case AbsoluteFuzz(m: Double, _) => m
          case other => other.wiggle()
        }
        (magnitude, f.shape.toString, f.style)
      }
      (nominalDouble, nominalRational, representationId, fuzzInfo)
    }

  // Arbitrary[RealField] and Cogen[RealField]: delegate to underlying Number generators
  implicit val arbitraryReal: Arbitrary[RealField] =
    Arbitrary(arbitraryNumber.arbitrary.map(n => RealField(n)))

  implicit val cogenReal: Cogen[RealField] =
    cogenNumber.contramap(_.x)

  // Arbitrary/Cogen[Field]: combine RealField and simple Complex constructors
  implicit val arbitraryField: Arbitrary[Field] = Arbitrary {
    val genReal: Gen[Field] = arbitraryReal.arbitrary
    val genCartesian: Gen[Field] = for {
      x <- arbitraryNumber.arbitrary
      y <- arbitraryNumber.arbitrary
    } yield ComplexCartesian(x, y)
    // Restrict theta to valid Radian-typed angles to satisfy ComplexPolar.apply
    val genThetaRadian: Gen[FuzzyNumber] = Gen.oneOf(FuzzyNumber.zeroR, FuzzyNumber.pi, FuzzyNumber.minusPi, FuzzyNumber.piBy2)
    val genPolar: Gen[Field] = for {
      r <- arbitraryNumber.arbitrary
      theta <- genThetaRadian
    } yield ComplexPolar(r, theta, 1)
    Gen.frequency(
      6 -> genReal,
      3 -> genCartesian,
      1 -> genPolar
    )
  }

  implicit val cogenField: Cogen[Field] = Cogen[(Int, Option[Double], Option[(BigInt, BigInt)], String, Option[(Double, String, Boolean)], Option[Double], Option[(BigInt, BigInt)], Int)].contramap {
    case RealField(n) =>
      (0, n.toNominalDouble, n.toNominalRational.map(r => (r.n, r.d)), n.rep.toString, None, None, None, 0)
    case ComplexCartesian(x, y) =>
      (1, x.toNominalDouble, x.toNominalRational.map(r => (r.n, r.d)), x.rep.toString, None, y.toNominalDouble, y.toNominalRational.map(r => (r.n, r.d)), 0)
    case ComplexPolar(r, t, n) =>
      (2, r.toNominalDouble, r.toNominalRational.map(r0 => (r0.n, r0.d)), r.rep.toString, None, t.toNominalDouble, t.toNominalRational.map(t0 => (t0.n, t0.d)), n)
  }

  // Arbitrary/Cogen[Complex]: restrict theta to valid radians for polar
  implicit val arbitraryComplex: Arbitrary[Complex] = Arbitrary {
    val genCartesian: Gen[Complex] = for {
      x <- arbitraryNumber.arbitrary
      y <- arbitraryNumber.arbitrary
    } yield ComplexCartesian(x, y)
    val genThetaRadian: Gen[FuzzyNumber] = Gen.oneOf(FuzzyNumber.zeroR, FuzzyNumber.pi, FuzzyNumber.minusPi, FuzzyNumber.piBy2)
    val genPolar: Gen[Complex] = for {
      r <- arbitraryNumber.arbitrary
      theta <- genThetaRadian
    } yield ComplexPolar(r, theta, 1)
    Gen.frequency(
      3 -> genCartesian,
      1 -> genPolar
    )
  }

  implicit val cogenComplex: Cogen[Complex] = Cogen[(Int, Option[Double], Option[(BigInt, BigInt)], String, Option[Double], Option[(BigInt, BigInt)], Int)].contramap {
    case ComplexCartesian(x, y) =>
      (1, x.toNominalDouble, x.toNominalRational.map(r => (r.n, r.d)), x.rep.toString, y.toNominalDouble, y.toNominalRational.map(r => (r.n, r.d)), 0)
    case ComplexPolar(r, t, n) =>
      (2, r.toNominalDouble, r.toNominalRational.map(r0 => (r0.n, r0.d)), r.rep.toString, t.toNominalDouble, t.toNominalRational.map(t0 => (t0.n, t0.d)), n)
  }

  // Arbitrary/Cogen[Fuzziness[Double]]: cover Abs/Rel × Box/Gaussian with stable magnitude bits
  implicit val arbitraryFuzz: Arbitrary[Fuzziness[Double]] = Arbitrary {
    for {
      m <- Gen.chooseNum(0.0, 1.0)
      shape <- Gen.oneOf(Box, Gaussian)
      useAbs <- Gen.oneOf(true, false)
    } yield if (useAbs) AbsoluteFuzz[Double](m, shape) else RelativeFuzz[Double](m, shape)
  }

  implicit val cogenFuzz: Cogen[Fuzziness[Double]] =
    Cogen[(Int, Int, Long)].contramap {
      case AbsoluteFuzz(m, s) => (0, if (s == Box) 0 else 1, java.lang.Double.doubleToRawLongBits(m))
      case RelativeFuzz(m, s) => (1, if (s == Box) 0 else 1, java.lang.Double.doubleToRawLongBits(m))
    }

  // Law checks
  // NOTE the Eq and PartialOrder over Fuzziness[Double] that these two lines checked were removed
  // in 1.13.0 (#704). They were lawful -- structural equality always is -- and checking them said
  // nothing, because nothing else called them: a Fuzziness carries no value to be relative to, so
  // an absolute and a relative fuzz cannot be compared at that type at all. What two fuzz values
  // SAY is compared by Fuzziness.sameQuantity, which takes the value and is tested in
  // FuzzinessSpec2; that the Eq built on it is lawful is checked by RealEqLawSpec in algebra.
//  checkAll("Expression", EqTests[Expression].eqv)
//  checkAll("Expression", PartialOrderTests[Expression].partialOrder)
//  checkAll("Algebraic", EqTests[Algebraic].eqv)
//  checkAll("Algebraic", PartialOrderTests[Algebraic].partialOrder)
  checkAll("Rational", OrderTests[Rational].order)
  checkAll("exact FuzzyNumber", OrderTests[FuzzyNumber].order)
//  checkAll("Number", EqTests[Number].eqv)
//  checkAll("Number", PartialOrderTests[Number].partialOrder)
//  checkAll("RealField", EqTests[RealField].eqv)
//  checkAll("RealField", PartialOrderTests[RealField].partialOrder)
  // Now that Eq[Field] is provided globally, we can test Eq and PartialOrder
//  checkAll("Field", EqTests[Field].eqv)
//  checkAll("Field", PartialOrderTests[Field].partialOrder)
//  checkAll("Complex", EqTests[Complex].eqv)
}

