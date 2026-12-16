package com.phasmidsoftware.number.java;

import com.phasmidsoftware.number.core.numerical.Complex;
import com.phasmidsoftware.number.core.numerical.ComplexCartesian;
import com.phasmidsoftware.number.core.numerical.ComplexPolar;
import com.phasmidsoftware.number.core.numerical.FuzzyNumber;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;

public class ComplexTest {

    @Test
    public void conversionTest() {
        Complex complexCartesian = Complex.convertToCartesian(new ComplexPolar(FuzzyNumber.one(), FuzzyNumber.piBy2(), 1));
        assertEquals(new ComplexCartesian(FuzzyNumber.zero(), FuzzyNumber.one()), complexCartesian);
    }
}