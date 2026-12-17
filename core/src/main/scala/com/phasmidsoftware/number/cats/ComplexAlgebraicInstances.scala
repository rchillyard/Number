package com.phasmidsoftware.number.cats

import algebra.ring.CommutativeRing
import com.phasmidsoftware.number.core.numerical.{Complex, ComplexCartesian, FuzzyNumber}


trait ComplexAlgebraicInstances {

    implicit val complexCommutativeRing: CommutativeRing[Complex] = new CommutativeRing[Complex] {
        lazy val zero: Complex = ComplexCartesian(FuzzyNumber.zero, FuzzyNumber.zero)
        lazy val one: Complex = Complex.unit
        def plus(x: Complex, y: Complex): Complex = x.doAdd(y)
        def times(x: Complex, y: Complex): Complex = x.doMultiply(y)
        def negate(x: Complex): Complex = x.numberProduct(FuzzyNumber.negOne)
        override def fromInt(n: Int): Complex = Complex(FuzzyNumber(n))
    }
}


