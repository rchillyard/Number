package com.phasmidsoftware.number.java;

import com.phasmidsoftware.number.core.numerical.FuzzyNumber;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.math.BigInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;

public class NumberTest {

    @Test
    public void bigIntegerToNumber() {
        BigInteger bigInteger = BigInteger.valueOf(Long.MAX_VALUE);
        FuzzyNumber x = NumberJ.bigIntegerToNumber(bigInteger);
        assertEquals(bigInteger, NumberJ.numberToBigInteger(x));
    }

    @Test
    public void stringToNumber1() {
        String pi = "22/7";
        FuzzyNumber x = NumberJ.stringToNumber(pi);
        assertEquals("22/7", x.toString()); // #1024
    }

    @Test
    public void stringToNumber2() {
        String pi = "3.1415927";
        FuzzyNumber x = NumberJ.stringToNumber(pi);
        assertEquals("3.1415927", x.toString());
    }

    @Test
    public void longToNumber() {
        Long maxLong = Long.MAX_VALUE;
        FuzzyNumber x = NumberJ.longToNumber(maxLong);
        assertEquals(maxLong, NumberJ.numberToLong(x));
    }

    @Test
    public void doubleToNumber() {
        double pi = Math.PI;
        FuzzyNumber x = NumberJ.doubleToNumber(pi);
        assertEquals(pi, NumberJ.numberToDouble(x), 1E-15);
    }

    @Test
    public void bigDecimalToNumber() {
        BigDecimal bigDecimal = BigDecimal.valueOf(Long.MAX_VALUE);
        FuzzyNumber x = NumberJ.bigDecimalToNumber(bigDecimal);
        assertEquals(bigDecimal, NumberJ.numberToBigDecimal(x));
    }
}