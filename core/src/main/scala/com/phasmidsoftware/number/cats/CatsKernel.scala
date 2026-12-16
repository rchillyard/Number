/*
 * Cats Kernel instances for Number library
 */

package com.phasmidsoftware.number.cats

import cats.Show
import cats.implicits.catsSyntaxEq
import cats.kernel.{Eq, Order, PartialOrder}
import com.phasmidsoftware.number.core.inner.{Rational, Value}
import com.phasmidsoftware.number.core.numerical.{Complex, ComplexCartesian, ComplexPolar, Field, GeneralNumber, Number, RealField}

/**
  * Centralized Cats Kernel instances, kept out of core companion objects
  * to avoid forcing a Cats dependency on core types at definition sites.
  *
  * Import usage:
  *   import com.phasmidsoftware.number.instances.catsKernel._
  *
  * **Every `Show` instance here, and everywhere else in this library, goes through `render`**,
  * which is the rule #732 settled. `NumberLike`'s own instance went through `show` and was the
  * only one of sixteen that did, so which string a call site got depended on the STATIC TYPE of
  * the value there and not on the value.
  *
  * The deciding fact is that **`render` parses back and `show` need not**: measured over fourteen
  * values, every `render` round-trips through `Number.apply`, while `show`'s percentage form does
  * not parse at all. `Show` is what a library reaches for when it prints a value, so what it
  * produces should be something this library can read.
  *
  * **There is exactly ONE `Show` left here, and it is the one that has to be here** (#757). This
  * trait declared five more -- `exactNumberShow`, `numberShow`, `realShow`, `fieldShow`,
  * `complexShow` -- each of them that same line, and every one of those types is a `NumberLike`,
  * so `NumberLike`'s own parameterized instance serves them all. `rationalShow` stays because
  * `Rational` stopped being a `NumberLike` at #653 and nothing else would serve it: the one
  * exception is the one the type hierarchy makes, which is why it is worth stating rather than
  * leaving to be rediscovered. #755 did the same collapse for `algebra`, in `Renderable`'s
  * companion.
  */
trait CatsKernelInstances {

  // Rational
  implicit val rationalEq: Eq[Rational] = Eq.instance((x, y) => x.compare(y) == 0)
  implicit val rationalOrder: Order[Rational] = Order.from((x, y) => x.compare(y))
  implicit val rationalShow: Show[Rational] = Show.show(_.render)

  // NOTE `exactNumberEq` and `exactNumberOrder` were here until #330, which removed the type
  // `ExactNumber`: an exact number is a `FuzzyNumber` with no fuzz, and no instance can be typed for
  // that alone. `exactNumberShow` was here until #757; see the header. So were the four below.

  //implicit val fuzzyNumberIsFuzzy: Fuzzy[Number] = FuzzyNumber.NumberIsFuzzy

  // NOTE there were an `Eq[Fuzziness[Double]]` and a `PartialOrder[Fuzziness[Double]]` here,
  // both structural over kind, shape and magnitude, and both removed in 1.13.0 (#704). Neither
  // had a single caller. The `Eq` could not be repaired where it stood, which is the point
  // worth keeping: a `Fuzziness` carries no value to be relative to, so at that type an
  // absolute and a relative fuzz are not comparable at all, and its `case _ => false` was the
  // only honest answer it could give. Comparing what two fuzz values SAY needs the value they
  // qualify, so it lives in `Fuzziness.sameQuantity`, which `algebra.eager.Real.eqv` calls.

  /**
    * NOTE: This has changed from the original. It now uses isSame instead of isSameWithinTolerance.
    *
    * WARNING: Avoid providing inputs that "look like zero but are not exactly zero".
    * Examples: 0.00(...), 0.00[...], 0* — these are fuzzy renderings whose nominal values may be non-zero.
    * This Eq[Number] deems two numbers equal only if their numeric values are equal within a tolerance AND their representations match.
    * Near-zero-but-non-zero inputs can therefore compare unequal to exact zero and may violate users’ expectations in equality/ordering checks.
    *
    * Guidance for callers:
    * - When zero is intended, pass an exact zero (e.g., ExactNumber(Rational(0,1)) or Number.zeroR), not a fuzzy/near-zero value.
    * - Upstream, normalize or filter values with |x| <= 1e-10 to exact zero if semantic zero is desired.
    * - Avoid comparing numbers across different representations unless you first normalize them into the same representation.
    */

  // A strict Eq for Number: structural or zero-difference equality, excluding NaN
  implicit val numberEq: Eq[Number] = Eq.instance {
    case (Number.NaN, Number.NaN) =>
      true
    case (a: GeneralNumber, b: GeneralNumber) =>
      val ax = a.simplify.specialize
      val bx = b.simplify.specialize
      ax.isSame(bx)
    case _ =>
      false
  }

  // NOTE `numberShow` was here until #757.

  // Number: prefer PartialOrder to reflect fuzzy/NaN comparability limits
  implicit val numberPartialOrder: PartialOrder[Number] = new PartialOrder[Number] {


    private def compareBigInt(a: BigInt, b: BigInt): Int =
      if (a == b) 0 else if (a < b) -1 else 1


    private def numericCompareStrict(a: Value, b: Value): Option[Int] = {
      def asRational(v: Value): Option[Rational] =
        Value.maybeRational(v).orElse(Value.maybeInt(v).map(Rational(_)))

      (asRational(a), asRational(b)) match {
        case (Some(ra), Some(rb)) =>
          val num = compareBigInt(ra.n, rb.n)
          Some(if (num != 0) num else compareBigInt(ra.d, rb.d))
        case _ =>
          (Value.maybeDouble(a), Value.maybeDouble(b)) match {
            case (Some(x), Some(y)) => Some(java.lang.Double.compare(x, y))
            case _ => None
          }
      }
    }

    private def normalizeToPure(n: GeneralNumber): Option[GeneralNumber] =
    n.normalize match {
      case RealField(m: GeneralNumber) => Some(m.simplify.specialize.asInstanceOf[GeneralNumber])
      case _                      => None
    }

    // Strict partial order: returns nonzero only if the values ​​are comparable; otherwise returns NaN
    def partialCompare(x: Number, y: Number): Double = {
      if (numberEq.eqv(x, y)) 0.0
      else if (x == Number.NaN || y == Number.NaN) Double.NaN
      else (x, y) match {
        case (a: GeneralNumber, b: GeneralNumber) =>
          (normalizeToPure(a), normalizeToPure(b)) match {
            case (Some(pa), Some(pb)) =>
              numericCompareStrict(pa.nominalValue, pb.nominalValue) match {
                case Some(c) if c != 0 => c.toDouble
                case _ => Double.NaN
              }
            case _ => Double.NaN
          }
        case _ => Double.NaN
      }
    }
    
  }

  // RealField: delegate to underlying Number semantics
  implicit val realEq: Eq[RealField] = Eq.instance((a, b) => a.x === b.x)
  implicit val realPartialOrder: PartialOrder[RealField] = new PartialOrder[RealField] {
    def partialCompare(a: RealField, b: RealField): Double =
      if (realEq.eqv(a, b)) 0.0 else numberPartialOrder.partialCompare(a.x, b.x)
    override def eqv(a: RealField, b: RealField): Boolean = realEq.eqv(a, b)
  }

  // NOTE `realShow` was here until #757.

  // Field: conservative, law-abiding semantics
  // NOTE `fieldShow` was here until #757.

  implicit val complexEq: Eq[Complex] = Eq.instance { (a, b) =>
    // Normalize both sides to Cartesian form, then compare components structurally (real/imag)
    val aC: com.phasmidsoftware.number.core.numerical.Complex = a match {
      case c: ComplexCartesian => c
      case p: ComplexPolar => com.phasmidsoftware.number.core.numerical.Complex.convertToCartesian(p)
    }
    val bC: com.phasmidsoftware.number.core.numerical.Complex = b match {
      case c: ComplexCartesian => c
      case p: ComplexPolar => com.phasmidsoftware.number.core.numerical.Complex.convertToCartesian(p)
    }
    val (ax, ay) = aC match {
      case com.phasmidsoftware.number.core.numerical.BaseComplex(x, y) => (x, y)
    }
    val (bx, by) = bC match {
      case com.phasmidsoftware.number.core.numerical.BaseComplex(x, y) => (x, y)
    }
    ax === bx && ay === by
  }

  // NOTE `complexShow` was here until #757.

  // Re-introduce Eq[Field] with strict structural semantics (+ Algebraic bridges)
  implicit val fieldEq: Eq[Field] = Eq.instance {
    case (RealField(x), RealField(y)) => x === y
    case (a: Complex, b: Complex) => a === b
    case _ => false
  }
//
//  implicit val fieldPartialOrder: PartialOrder[Field] = new PartialOrder[Field] {
//    @tailrec
//    def partialCompare(a: Field, b: Field): Double =
//      // Cannot use a === b in PartialOrder because of StackOverflowError
//      if (fieldEq.eqv(a, b) || a == b) 0.0
//      else (a, b) match {
//        case (RealField(x), RealField(y)) => numberPartialOrder.partialCompare(x, y)
//        case (_: Complex, _: Complex) => Double.NaN
//        case _ => Double.NaN
//      }
//  }
//
//  // Algebraic: equality by comparing resolved RealField/Complex explicitly; partial order via Field
//  implicit val algebraicEq: Eq[Algebraic] = Eq.instance { (a, b) =>
//    (a eq b) || {
//      val (va, vb) = (a.value, b.value)
//      (va.asReal, vb.asReal) match {
//        case (Some(ra), Some(rb)) => ra === rb
//        case _ => va.asComplex === vb.asComplex
//      }
//    }
//  }
//
//  implicit val algebraicPartialOrder: PartialOrder[Algebraic] = new PartialOrder[Algebraic] {
//    def partialCompare(a: Algebraic, b: Algebraic): Double =
//      fieldPartialOrder.partialCompare(a.value, b.value)
//
//    // Cannot use a === b in PartialOrder because of StackOverflowError
//    override def eqv(a: Algebraic, b: Algebraic): Boolean = algebraicEq.eqv(a, b)
//  }
//
//  implicit val algebraicShow: Show[Algebraic] = Show.show(_.render)
//
}

object CatsKernel extends CatsKernelInstances


