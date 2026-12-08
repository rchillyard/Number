package com.phasmidsoftware.number.cats

import algebra.ring.{CommutativeRing, Field, TruncatedDivision}
import com.phasmidsoftware.number.core.numerical.NumericField.createFromRealField
import com.phasmidsoftware.number.core.numerical.{Constants, NumericField}


trait RealAlgebraicInstances {

    // Provide a convenient local alias for the algebra nested trait
    type TruncatedDivisionCRing[A] = TruncatedDivision.forCommutativeRing[A]

    implicit val realTruncatedDivisionCRing: TruncatedDivisionCRing[NumericField] = new TruncatedDivisionCRing[NumericField] {
      // Delegate the basic operations of the loop to realField 
      lazy val zero: NumericField = Constants.zero
      lazy val one: NumericField = Constants.one

      def plus(x: NumericField, y: NumericField): NumericField = createFromRealField(x `add` y)

      def times(x: NumericField, y: NumericField): NumericField = createFromRealField(x `multiply` y)
        def negate(x: NumericField): NumericField = createFromRealField(-x)
        override def fromInt(n: Int): NumericField = NumericField(n)

        // Provide the required algebra.Order instance via existing scala Ordering
        def order: algebra.Order[NumericField] = (x: NumericField, y: NumericField) => NumericField.NumericFieldIsOrdering.compare(x, y)

        // Truncated division: round the quotient towards zero
        def tquot(x: NumericField, y: NumericField): NumericField = {
          val qReal: NumericField = createFromRealField(x `divide` y)
            val qd: Double = qReal.toDouble
            // Round towards zero: positive numbers floor, negative numbers ceil
            val qt: Double = if (qd >= 0.0) math.floor(qd) else math.ceil(qd)
            NumericField(qt)
        }

        // Remainder: r = x - y * q, where q = tquot(x, y)
        def tmod(x: NumericField, y: NumericField): NumericField = {
            val q: NumericField = tquot(x, y)
            plus(x, negate(times(y, q)))
        }

        // Return (q, r)
        override def tquotmod(x: NumericField, y: NumericField): (NumericField, NumericField) = {
            val q: NumericField = tquot(x, y)
            val r: NumericField = plus(x, negate(times(y, q)))
            (q, r)
        }
    }
    
    // NOTE this instance arrived in #677, and the NOTE below records why it could not before.
    // `reciprocal` is not overridden: `Field` defines it as `div(one, x)`, which is what it is.
    implicit val realField: Field[NumericField] = new Field[NumericField] {
      lazy val zero: NumericField = Constants.zero
      lazy val one: NumericField = Constants.one

      def plus(x: NumericField, y: NumericField): NumericField = createFromRealField(x `add` y)

      def times(x: NumericField, y: NumericField): NumericField = createFromRealField(x `multiply` y)

      def negate(x: NumericField): NumericField = createFromRealField(-x)

      override def fromInt(n: Int): NumericField = NumericField(n)

      def div(x: NumericField, y: NumericField): NumericField = createFromRealField(x `divide` y)
    }

    // Provide CommutativeRing[NumericField] without depending on Field
    implicit val realCommutativeRing: CommutativeRing[NumericField] = new CommutativeRing[NumericField] {
      lazy val zero: NumericField = Constants.zero
      lazy val one: NumericField = Constants.one

      def plus(x: NumericField, y: NumericField): NumericField = createFromRealField(x `add` y)

      def times(x: NumericField, y: NumericField): NumericField = createFromRealField(x `multiply` y)
        def negate(x: NumericField): NumericField = createFromRealField(-x)
        override def fromInt(n: Int): NumericField = NumericField(n)
    }

    // NOTE the history of `realField` above, kept because it is the whole reason it took three
    // issues to add nine lines. Until 1.12.0 the place it sits held a commented-out one with a
    // TODO saying "uncomment this when we have a way to pass the field law tests" (#245). The
    // instance itself was never the problem. Written out properly -- `div(x, y) =
    // createFromRealField(x divide y)`, and `reciprocal` left to the one-argument default
    // `algebra.ring.Field` declares, not the two-argument one the commented code had -- and
    // measured against `RingLaws[NumericField].field`, 56 of the 57 laws passed.
    //
    // The one that failed was `fromDouble`, and it failed for a reason that had nothing to do
    // with cats, algebra or this file. The law builds its expected value as
    // `div(fromBigInt(unscaled), fromBigInt(BigInt(10).pow(scale)))`, and for a double near the
    // bottom of the range -- 5.53E-185, say -- that scale is 665. Both operands are exact, the
    // quotient is an exactly representable `Rational`, and `NumericField` returns **0**.
    //
    // Measured: `NumericField.divide` is exact down to 1E-320, well into the subnormals, and collapses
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
    // That was an arithmetic defect in `Number`, not a question about `NumericField`'s algebra, and it
    // was filed as #665 and fixed there. With it fixed, all 57 field laws pass, so the instance
    // is above and the law spec checks `field` rather than `commutativeRing`.
}