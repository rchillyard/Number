package com.phasmidsoftware.number.cats

import algebra.ring.{CommutativeRing, TruncatedDivision}
import com.phasmidsoftware.number.core.numerical.Real.createFromRealField
import com.phasmidsoftware.number.core.numerical.{Constants, Real}


trait RealAlgebraicInstances {

    // Provide a convenient local alias for the algebra nested trait
    type TruncatedDivisionCRing[A] = TruncatedDivision.forCommutativeRing[A]

    implicit val realTruncatedDivisionCRing: TruncatedDivisionCRing[Real] = new TruncatedDivisionCRing[Real] {
      // Delegate the basic operations of the loop to realField 
      lazy val zero: Real = Constants.zero
      lazy val one: Real = Constants.one

      def plus(x: Real, y: Real): Real = createFromRealField(x `add` y)

      def times(x: Real, y: Real): Real = createFromRealField(x `multiply` y)
        def negate(x: Real): Real = createFromRealField(-x)
        override def fromInt(n: Int): Real = Real(n)

        // Provide the required algebra.Order instance via existing scala Ordering
        def order: algebra.Order[Real] = (x: Real, y: Real) => Real.RealIsOrdering.compare(x, y)

        // Truncated division: round the quotient towards zero
        def tquot(x: Real, y: Real): Real = {
          val qReal: Real = createFromRealField(x `divide` y)
            val qd: Double = qReal.toDouble
            // Round towards zero: positive numbers floor, negative numbers ceil
            val qt: Double = if (qd >= 0.0) math.floor(qd) else math.ceil(qd)
            Real(qt)
        }

        // Remainder: r = x - y * q, where q = tquot(x, y)
        def tmod(x: Real, y: Real): Real = {
            val q: Real = tquot(x, y)
            plus(x, negate(times(y, q)))
        }

        // Return (q, r)
        override def tquotmod(x: Real, y: Real): (Real, Real) = {
            val q: Real = tquot(x, y)
            val r: Real = plus(x, negate(times(y, q)))
            (q, r)
        }
    }
    
    // Provide CommutativeRing[Real] without depending on Field
    implicit val realCommutativeRing: CommutativeRing[Real] = new CommutativeRing[Real] {
      lazy val zero: Real = Constants.zero
      lazy val one: Real = Constants.one

      def plus(x: Real, y: Real): Real = createFromRealField(x `add` y)

      def times(x: Real, y: Real): Real = createFromRealField(x `multiply` y)
        def negate(x: Real): Real = createFromRealField(-x)
        override def fromInt(n: Int): Real = Real(n)
    }

    // NOTE there is deliberately no `Field[Real]` here, and until 1.12.0 the place it would go
    // held a commented-out one with a TODO saying "uncomment this when we have a way to pass the
    // field law tests" (#245). The instance itself was never the problem. Written out properly --
    // `div(x, y) = createFromRealField(x divide y)`, and `reciprocal` with the one-argument
    // signature `algebra.ring.Field` actually declares, not the two-argument one the commented
    // code had -- and measured against `RingLaws[Real].field`, **56 of the 57 laws pass**.
    //
    // The one that fails is `fromDouble`, and it fails for a reason that has nothing to do with
    // cats, algebra or this file. The law builds its expected value as
    // `div(fromBigInt(unscaled), fromBigInt(BigInt(10).pow(scale)))`, and for a double near the
    // bottom of the range -- 5.53E-185, say -- that scale is 665. Both operands are exact, the
    // quotient is an exactly representable `Rational`, and `Real` returns **0**.
    //
    // Measured: `Real.divide` is exact down to 1E-320, well into the subnormals, and collapses
    // somewhere before 1E-400, while `Rational` gets every one of them right. The cause is that
    // for an exact value of 1E-324 or smaller `n == Number.zero` is **true** while `n.isZero`,
    // `n.compare(Number.zero)` and `n.signum` all say it is not zero. Equality reaches
    // `Value.isEqual`, which (the two `Value`s not being `==`) negates one, adds the other and
    // asks `Value.isZero` of the sum -- and that is `maybeDouble(value).contains(0.0)`, so the
    // exact `Rational` is converted to a `Double` and underflows. `Number.isZero` goes by
    // `QueryOperationIsZero` instead, which asks `Rational.signum` exactly. So the
    // `(Number.zero, _)` case in `Number.multiply(Field)` fires and returns zero.
    // `Number.doMultiply(Number)`, which does not consult those cases, returns 1E-400 correctly.
    //
    // That is an arithmetic defect in `Number`, not a question about `Real`'s algebra, and it is
    // filed as #665. When it is fixed, add the instance and switch the law spec from
    // `commutativeRing` to `field`; nothing else should be needed.
}