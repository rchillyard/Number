# Repeating Decimal Rendering

## Overview

The Number library renders a rational number whose decimal expansion does not terminate as a
repeating decimal, with the period between `Notation.RepeatOpen` and `Notation.RepeatClose`:
`0.<3>` for 1/3, `0.08<3>` for 1/12, `0.<00729927>` for 1/137. This is
`Rational.findRepeatingSequence`, and `Rational.renderLossless` is its caller.

---

## How It Works

Long division, recording the remainder at each step (#733).

For `n/d` in lowest terms, each step multiplies the remainder by ten, divides by `d` to give
the next digit, and keeps the new remainder. A remainder of zero means the expansion
terminates. A remainder that has occurred before means the digits since its first occurrence
will now repeat for ever: they are the period, and the digits before it are the pre-period.
There are only `d` possible remainders, so one of the two must happen, for every rational.

```
1/9999:   remainders 1, 10, 100, 1000, 1 -> repeat at index 0, period 4 -> 0.<0001>
1/6:      pre-period 1 (one factor of 2), then remainder 4 recurs   -> 0.1<6>
```

No factorisation is needed and nothing is searched for. Numerator and denominator are `BigInt`s
of any size.

The pre-period of `n/d` is exactly `max(v₂(d), v₅(d))` digits, where `vₚ(d)` is the multiplicity
of `p` in `d`; the period is the multiplicative order of 10 modulo the part of `d` coprime to 10.
The construction does not use either fact to find the answer. It uses the first to bound the work
(see below).

---

## Limits

### The period cap: `Rational.MAX_REPEATING_DIGITS` (1000)

A period can be as long as `d - 1` digits: 1/999983 has one of 999982. The division stops after
the pre-period plus `MAX_REPEATING_DIGITS` digits, and a period it has not closed by then is
reported as what it is:

```
Failure(RationalException("Rational.findRepeatingSequence: the period of 1/999983 is longer than 1000 digits"))
```

The bound is exact: 1/24001, whose period is exactly 1000, is constructed; 1/2003, whose period
is 1001, is refused. `renderLossless` then falls back to `toBigDecimal` and, failing that, to `n/d`.

1000 is the number of digits the old implementation rendered before searching them, so nothing
that rendered before #733 is refused now.

### Infinity and NaN

`Rational`'s domain includes a zero denominator, and it is not an error (#765):
`findRepeatingSequence(1, 0)` is `Success("∞")`, `findRepeatingSequence(-1, 0)` is
`Success("-∞")`, and `findRepeatingSequence(0, 0)` is a `Failure` naming NaN, decided without
starting the division.

### A terminating expansion is a `Failure`

`findRepeatingSequence(4, 5)` is a `Failure`: 0.8 has no repeating sequence. `renderLossless`
renders terminating decimals through `BigDecimal`, which gives `6.62607015E-34` for Planck's
constant where the plain expansion would begin with thirty-three zeros.

---

## Examples

All periods DERIVED as Wolfram `MultiplicativeOrder[10, d]`.

| Rational   | Period | `findRepeatingSequence`                                   |
|------------|-------:|-----------------------------------------------------------|
| 1/3        |      1 | `0.<3>`                                                   |
| 1/12       |      1 | `0.08<3>`                                                 |
| 1/7        |      6 | `0.<142857>`                                              |
| 22/7       |      6 | `3.<142857>`                                              |
| 1/37       |      3 | `0.<027>`                                                 |
| 1/137      |      8 | `0.<00729927>`                                            |
| 1/9999     |      4 | `0.<0001>`                                                |
| 1/121      |     22 | `0.<0082644628099173553719>`                              |
| 1/49       |     42 | `0.<020408163265306122448979591836734693877551>`          |
| 1/257      |    256 | `0.<00389105058365758754863813229571984435797665369...>`  |
| 1/541      |    540 | `0.<00184842883548983364140480591497227356746765249...>`  |
| 1/24001    |   1000 | constructed: exactly the cap                              |
| 1/2003     |   1001 | `Failure`: longer than 1000 digits                        |
| 1/999983   | 999982 | `Failure`: longer than 1000 digits                        |
| 4/5        |      — | `Failure`: terminates                                     |

---

## History

Until #733 the period was found by searching. `findRepeatingSequence` took the denominator's
prime factors as a third argument (bounded by `MAX_PRIME_FACTORS`), derived candidate period
lengths from `Prime.reciprocalPeriods` -- a table for the first hundred primes -- by way of
`getPeriods` and `expandProducts`, rendered about 1000 digits of the quotient through
`BigNumber`, and looked for a pattern of each candidate length within half of them. It inherited
a limit from every step of that route, and failed for:

- 1/49 and 1/121, because prime powers were never candidates;
- 1/9999, whose period is four digits;
- 1/257, which reached a `not yet implemented` in `expandProducts`;
- any numerator or denominator outside `Int`;
- any period over about 500 digits.

Issue #184 (1/137) had been fixed within that design by falling back to `d - 1` as a candidate.

This document described that design until #733, and two of its examples were wrong: it gave
1/137 as `0.00<72992700>`, where `RationalSpec` asserts, and the mathematics requires,
`0.<00729927>` -- 137 is coprime to 10, so there is no pre-period -- and it gave the period of
1/541 as 20, where it is 540.

---

*Document created: February 2026; rewritten for #733, December 2026*
