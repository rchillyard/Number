[![Sonatype Central](https://maven-badges.sml.io/sonatype-central/com.phasmidsoftware/number_3/badge.svg?color=blue)](https://central.sonatype.com/artifact/com.phasmidsoftware/number_3)
[![API Docs](https://img.shields.io/badge/api-docs-blue)](https://rchillyard.github.io/Number/latest/api/)
[![Codacy Badge](https://api.codacy.com/project/badge/Grade/bb7de1b3ea4e4256997e6b1fac66281b)](https://app.codacy.com/gh/rchillyard/Number/dashboard)
[![Codacy Coverage](https://app.codacy.com/project/badge/Coverage/bb7de1b3ea4e4256997e6b1fac66281b)](https://app.codacy.com/gh/rchillyard/Number/dashboard)
[![CircleCI](https://dl.circleci.com/status-badge/img/gh/rchillyard/Number/tree/main.svg?style=shield)](https://dl.circleci.com/status-badge/redirect/gh/rchillyard/Number/tree/main)
[![GitHub Top Languages](https://img.shields.io/github/languages/top/rchillyard/Number)](https://github.com/rchillyard/Number)
[![GitHub](https://img.shields.io/github/license/rchillyard/Number)](https://github.com/rchillyard/Number/blob/main/LICENSE)
[![GitHub last commit](https://img.shields.io/github/last-commit/rchillyard/Number)](https://github.com/rchillyard/Number/commits/main)
[![GitHub issues](https://img.shields.io/github/issues-raw/rchillyard/Number)](https://github.com/rchillyard/Number/issues)
[![GitHub issues by-label](https://img.shields.io/github/issues/rchillyard/Number/bug)](https://github.com/rchillyard/Number/issues?q=is%3Aissue+is%3Aopen+label%3Abug)
![Logo](docs/images/%20logo.png)
# Number

This project provides exact and fuzzy numeric computation with lazy evaluation in Scala.

## Key Features

* **Exact arithmetic wherever possible** - including π, e, and √2
* **Tracked error bounds** - inexact numbers carry their uncertainty
* **Lazy evaluation** - expressions optimize away precision loss
* **Multiple numeric domains** - angles, logarithms, roots, complex, and more
* **Quantities** which are based on (eager or lazy) numeric values together with their respective units.
* **Cats integration** - leverages typelevel algebra for abstract algebra

## Design Philosophy

For a comprehensive explanation of how Number maintains exact arithmetic and when to use approximate values, see:

📖 **[Exact vs Approximate Arithmetic](docs/EXACT_VS_APPROXIMATE.md)** - Understanding materialization, symbolic
computation, and the `fuzzy` method

## Project Structure

Number is organized into multiple modules:

* **`algebra`** - Algebraic structures based on Cats typeclasses
* **`dimensions`** - Typesafe dimensional quantities and units
* **`parse`** - Parsing of physical units into the `dimensions` module's `Unit`s
* **`expression`** - Lazy expression evaluation (being migrated to algebra), and its parsers, including the `puremath` and `lazymath` interpolators
* **`core`** - Legacy numeric types (FuzzyNumber, Field, Rational, Complex, Representation, Fuzz, ****etc.)
* **`top`** - Top level example code

#### Current Version

This version is 1.16.0 (see [HISTORY](docs/HISTORY.md) for what changed in each version).

To use Number in your project, add the following dependency, where `x.y.z` is the latest version on Maven Central: it's shown on the [Sonatype Central](https://central.sonatype.com/artifact/com.phasmidsoftware/number_3) badge at the top of this page.

**SBT (Scala 3):**

```scala
libraryDependencies += "com.phasmidsoftware" %% "number" % "x.y.z"
```

**Maven:**

```xml

<dependency>
    <groupId>com.phasmidsoftware</groupId>
    <artifactId>number_3</artifactId>
    <version>x.y.z</version>
</dependency>
```

Number 1.10.6 and later need Scala 3.9 or later; for Scala 3.7 or 3.8, use 1.10.5.

**Migration Note**: The `algebra` module is replacing `core.Number` and `core.Field` with a cleaner type hierarchy based on algebraic structures.
**Migration Note**: For version history and more detail regarding migration, see the [HISTORY](docs/HISTORY.md).

Full Scaladoc is at <https://rchillyard.github.io/Number/latest/api/>.

## Quick Start

### Using the Top Module (Recommended)
For more detail see ExampleMainProgram.scala in the Top module.
```scala

import com.phasmidsoftware.number.algebra.eager.Eager
import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps

@main def exampleMainProgram(): Unit =
import expr.*

// Method 1: Start with identity operator
val expr0 = ∅ + 1 + 2 * 3
val expr1 = ∅ * 1 * 2 * 3

// Method 2: String interpolators (Note that they all understand LaTeX syntax)
val expr2 = math"1 + 2 * 3" // resulting type is Eager
val expr3 = lazymath"$expr1∧2 + 3 * $expr1 - 5" // resulting type is a simplified Expression
val expr4 = puremath"1 + 2 * 3" // resulting type is Expression

// Method 3: Predefined constants
val expr5 = one + 2 * 3
val expr6 = π / 2

// Method 4: Explicit type annotation
val expr7: Expression = 1 + 2

```
The key import here is `import expr.*` such that as many `Expression` methods and constants are available as possible,
including the various interpolators.
For more examples, see the `GettingStarted.sc` worksheet in the `top` module.

#### Sources
Wikipedia has been my constant reference for basic mathematical relationships.
I'm also indebted to Claude (by Anthropic) for her excellent advice regarding the restructuring in versions 1.3.2 and beyond.
**Note**: While "Claude" is typically a male name in the English-speaking world, in France it is also common as a female
name. I'm particularly honoring poor Claude-Emma Debussy ("Chouchou") here.

However, many of the specific ideas and much of the theory behind this project derives from the following book:

- Abramowitz and Stegun, (1970). *Handbook of Mathematical Functions with Formulas, Graphs and Mathematical Tables, 9th printing*. Dover Publications.

You can also find the 7th printing free online:

- <cite>[Abramowitz and Stegun][1]</cite>

Many of the numerical expectations in unit tests have been derived from Wolfram Mathematica.

[1]: https://archive.org/details/handbookofmathem00abra

### Overall type hierarchy

All objects that have a "value" in `Number` are instances of `Valuable`, which in turn extends `Renderable`, `Numeric`,
, `Exactitude`, `Normalizable`, and `TypeSafe`.

Valuable has two subtypes: `Eager` and `Lazy`.
`Eager` values are evaluated and can be rendered as `String`s or converted to `Double` (or even Java Numbers).
`Lazy` values are not evaluated (they're lazy) and represent numerical expressions.

The purpose of the lazy values is that often, composing a value with another value might not be renderabl
exactly.
In such a case, eager arithmetic would be forced to evaluate the expression as a fuzzy value.

Yet, sometimes, that loss of precision is premature. For example, in the expression
$$(\sqrt{3} + 1)(\sqrt{3}-1)$$
the value should be exactly 2.

Fuzz is the other reason to stay lazy.
Eager arithmetic sees only two values, so it must assume that their uncertainties are independent.
If one fuzzy quantity is used twice, as `t` is in $gt^2$, eager multiplication of `g * t * t` would
treat the two `t`s as unrelated, and understate the result's uncertainty.
An expression sees the whole product: it collects the repeated factor into $t^2$, whose relative
uncertainty is twice that of `t`, before it combines the factors (#971).

## Algebra Module

The `algebra` module provides a type hierarchy rooted at `Eager` and based on mathematical structures, with full integration of Cats typeclasses.
`Eager` is extended by `Solution`, `Nat`, and `Structure`.

The `Nat` type represents the natural numbers (non-negative integers), based on Peano arithmetic.
The `Solution` type represents the set of solutions to an equation.
`Solution` is extended by `Algebraic` (for non-complex solutions) and `Complex` (for complex solutions).

### Structure Hierarchy

All algebraic types extend `Structure`, which provides:
- Type-safe conversions: `convert[T <: Structure](t: T): Option[T]`
- Java interop: `asJavaNumber: Option[java.lang.Number]`

### Imaginary Numbers

The `algebra` module supports the creation of imaginary numbers using the `i` suffix on integers.
For example, `2.i` represents the imaginary number $2i$.

```scala
import Eager.IntToImaginary

val y = 2.i // to give 2i
```

## Mermaid Diagrams

See [docs/diagrams/index.md](docs/diagrams/index.md) for all project diagrams. These are *type*
diagrams — inheritance and composition between classes, one per module — and are regenerated by
`sbt generateMermaidDiagram`.

For the *package* architecture, which is a different question, see
[docs/architecture/package-dependencies.md](docs/architecture/package-dependencies.md) and the
diagram it describes, [docs/diagrams/packages.mmd](docs/diagrams/packages.mmd). That one is
generated by `sbt packageGraphWrite` and checked in CI by `sbt packageGraphCheck`, which fails if
a new dependency cycle appears between packages.

### Monotone vs Non-Monotone Types

**`Monotone`** types have a meaningful total ordering where the order increases monotonically with the underlying value (though not always linearly):

- **`Scalar`** - Linear relationship (e.g., pure numbers)
- **`InversePower`** - Non-linear monotone (e.g., x^(-n))
- **`Transformed`** - Non-linear monotone (e.g., logarithms)

**Non-Monotone** types lack total ordering:

- **`Complex`** - No natural ordering for complex numbers
- **`Angle`** - Circular structure makes ordering meaningless

### Core Types

Some types from the legacy code (`core` module) but are still used, in particular, `Rational`, `Representation`, `Fuzziness`, and `Complex`.
The `Number` class in the legacy code (not to be confused with the class of the same name in the `algebra` module) represents a number by
specifying its value (as a `Value`), its representation (as a `Representation`), and optional fuzziness (as a `Fuzziness`).
For much more detail on these types, see below.

#### Number (algebra module)

The main numeric hierarchy supports exact and fuzzy arithmetic:
```scala
// WholeNumber - integers/naturals
val n = WholeNumber(42)

// RationalNumber - exact rationals
val third = RationalNumber(r"1/3")
val percent = RationalNumber(r"1/2", isPercentage = true)
percent.render  // "50%"

// RealField - fuzzy/uncertain numbers  
val piApprox = RealField("3.14159*")
```
For details of the parsing of fuzzy numbers like for `piApprox` (above), please see **Core Module Parsing** below.

#### Angle

Angles support both radians and degrees as display preferences:
```scala
val a1 = Angle(Number(1.5), radians = true)
val a2 = Angle(Number(1.5), radians = false)

a1.render  // displays in radians
a2.render  // displays in degrees

// But they compare equal (normalized values are the same)
a1 === a2  // true
```

Angles normalize to the range [-1, 1) where a full circle = 2.

**Important**: `Angle` has no `Order` instance because circular ordering is meaningless. It only supports `Eq` for equality testing.

#### Exponential

Transformed values, including `Exponential`, store a value which is then rendered as a pure number via a transforming function.
However, this makes the terminology slightly confusing.
For example, the value stored in a `Exponential` _is_ the logarithm.
Thus,

```scala
val natLog = NatLog(Number(2))  // represents e^2
```
...because 2 is the natural logarithm of e^2.

### Cats Typeclasses

The algebra module integrates with Cats to provide standard algebraic structures:

| Type             | Cats Typeclass(es)                | Meaning                                  |
|------------------|-----------------------------------|------------------------------------------|
| `RationalNumber` | `Field[RationalNumber]`           | All operations with inverses (strongest) |
| `RealField`           | `Ring[RealField]`                      | Addition group + multiplication monoid   |
| `WholeNumber`    | `CommutativeRing[WholeNumber]`    | No additive inverses (can't subtract)    |
| `Angle`          | `AdditiveCommutativeGroup[Angle]` | Circle group structure                   |

#### Why These Typeclasses?

- **`RationalNumber`** gets `Field` because rationals support all operations: +, -, ×, ÷
- **`RealField`** gets `Ring` (not `Field`) because fuzzy numbers don't have proper multiplicative inverses
- **`WholeNumber`** gets `CommutativeRing` because you can't subtract and stay in whole numbers
- **`Angle`** gets `AdditiveCommutativeGroup` for the circle group, but multiplication doesn't make geometric sense

### Equality and Testing

The algebra module provides both Cats `Eq` instances and ScalaTest `Equality` instances:
```scala
import cats.syntax.eq._
import com.phasmidsoftware.number.algebra.StructuralEquality._

// Using Cats Eq in production code
angle1 === angle2

// Using Scalactic Equality in tests
class MySpec extends AnyFlatSpec with Matchers with StructuralEquality {
  angle1 should === (angle2)
}
```

For `Angle` and `RationalNumber`, equality ignores display flags (radians/degrees, percentage) and compares normalized mathematical values.

Additionally, the algebra module provides both `FuzzyEq` instances for `Eager` types:
```scala
import com.phasmidsoftware.number.algebra.core.FuzzyEq.~=
import com.phasmidsoftware.number.algebra.eager.{Angle, Real}

val x: Eager = Real(scala.math.Pi)
val y: Eager = Angle(Real(1.0))
x == y // false
x ~= y // true
```
## Dimensions Module

Number includes support for dimensional quantities and units.

Although there are many pre-defined `Dimension` and `Units` available, it is extremely easy
to build new ones:

```scala
val Fortnight: Unit[Time] = Day.scaled(14, "ftn")
val Furlong: Unit[Length] = Chain.scaled(10, "fur")
val Firkin: Unit[Mass] = Pound.scaled(90, "fir")
val FurlongPerFortnight: Unit[Velocity] = Furlong / Fortnight

Quantity(1, C).in(FurlongPerFortnight) match
  case Some(q@Quantity[Velocity] (RationalNumber (x, false), units) ) =>
    println (s"${x.toDouble} ${units.symbol}") // should be 1.8026E12 fur/ftn according to Wikipedia
    println (q.renderLaTeX) // its decimal repeats every 42 digits, so it is written as the fraction \frac{2518256647200000}{1397}.
  case _ =>
    println("Speed of light cannot be converted to FFF units.")
```

### Comparison with JSR-385

JSR-385 ("Units of Measurement API") is Java's standardized approach to quantities and units. While both systems share
similar goals, this library takes a fundamentally different approach:

#### Type Safety

**JSR-385**: Uses runtime dimension checking with parameterized types

```java
Quantity<Length> distance = Quantities.getQuantity(5, Units.METRE);
Quantity<Speed> speed = distance.divide(time).asType(Speed.class); // runtime cast
```

**This library**: Uses compile-time type-level dimension arithmetic

```scala
val distance: PhysicalUnit[Length] = Meter * 5
val speed: PhysicalUnit[Velocity] = distance / time // type computed at compile time
```

### Dimension Tracking

**JSR-385**: Dimensions checked at runtime through the `Dimension` interface

**This library**: Dimensions represented as type-level rationals (`BaseDim[M, L, T, I, Θ, N, J]`) where each exponent is
computed at compile time using match types

### Compositional Design

**JSR-385**: Predefined units must be explicitly registered

**This library**: Units can be composed on-the-fly

```scala
val pressure = Newton / Meter.squared // creates Pressure dimension automatically
val myCustomUnit = Kilogram * Meter.cubed / Second.squared // any combination works
```

#### Mathematical Precision

**JSR-385**: Typically uses floating-point arithmetic

**This library**: Built on exact arithmetic (`RationalNumber`, `AlgebraicNumber`) with optional fuzzy arithmetic for
uncertainty propagation

#### Advantages of This Library

- **Stronger type safety**: Dimension errors caught at compile time, not runtime
- **Mathematical rigor**: Exact arithmetic eliminates floating-point errors
- **Composability**: Define complex units through simple operations
- **Pedagogical value**: Type-level dimension arithmetic makes the mathematics explicit
- **Scala 3 features**: Leverages match types, singleton types, and type-level computation

#### Advantages of JSR-385

- **Standardization**: Industry-standard Java API
- **Ecosystem**: Large library of predefined units and quantity types
- **Adoption**: Supported across the Java ecosystem
- **Maturity**: Well-tested in production environments

#### When to Use Each

Use **JSR-385** if you need Java interoperability or want a mature, standardized library with extensive unit
definitions.

Use **this library** if you want compile-time type safety, exact arithmetic, and are working in a Scala 3 environment
where mathematical precision and type-level guarantees are priorities.

## Parse Module

Number supports flexible parsing of numeric values from strings, with automatic detection of exact vs. fuzzy numbers.

### Algebra Module Parsing

The algebra module provides limited parsing currently:
```scala
import com.phasmidsoftware.number.algebra._

val maybeTheAnswer: Option[RationalNumber] = RationalNumber.parse("42")
val maybeHalf: Option[RationalNumber] = RationalNumber.parse("1/2")
val maybeSevenPercent: Option[RationalNumber] = RationalNumber.parse("7%")
```

For more complex expression parsing with LaTeX-style syntax, see the **Expression Module** section below, which provides the `math`, `lazymath`, `puremath`, and `mathOpt` interpolators.

### Core Module Parsing

A String representing a number with 14 or fewer decimal places is considered exact--a number with more than 14 decimal
places is
considered fuzzy, unless it ends in two zeroes, in which case it is considered exact.
Here are some examples:
* RealField("1.00"): exact
* RealField("1.0100"): exact
* RealField("1.100"): exact
* RealField("1.010"): exact

You can always override this behavior by adding "*" or "..." to the end of a number with 14 or fewer DPs,
or by adding two 0s to the end of a number with more than 14 decimal places.
* RealField("1.100*"): fuzzy

Both numbers are settings: `number.parse.exact-decimal-places` (14) and `number.parse.exact-trailing-zeros` (2;
0 turns the marker off). Set them in your `application.conf`, or pass, say, `-Dnumber.parse.exact-decimal-places=20`.

#### What the asterisk means

**On input,** an asterisk means that the last digit shown is uncertain by half a unit, as a Box (uniform)
distribution: "2.5\*" is 2.5 ± 0.05, and "1.23\*E-06" is ±5E-09. "..." means exactly the same as "\*".
The asterisk belongs after the last digit, before any exponent, but "1.23E-06\*", as some values used to be
written, is read the same way. A fuzz needs a decimal point: write "100.\*", since "100\*" does not parse.
A core `Number` holds a fuzzy value as a Double, so its fuzz is never finer than half an ULP of the value
(#666): "1.00000000000000000000\*" claims ±5E-21 but is read as ±1.1E-16. Algebra's `Real` holds a
`Rational` and keeps the fuzz as written.

A stated fuzz is one or two digits in brackets after the value, counted in units of its last place: "9.81(2)"
is 9.81 ± 0.02 as a Gaussian (the digits are one standard deviation) and "9.81[2]" is ±0.02 as a Box.
So "2.50[5]" means just what "2.5\*" means.

**On output,** a value with no mark at all is exact: exact `Real(2.5)` renders "2.5", while `Real("2.5*")`
renders "2.5\*". For a fuzzy value, the shape of its fuzz decides how it is written (#874):
* a **Gaussian** fuzz is always stated, as the GUM states it, with its standard deviation in the last
  places, in the fewest digits that state it exactly, else two (#1082): "9.810(5)" renders as it was written,
  "8.8541878128(13)E-12", and even "1.00000000000000000(44)" for a σ of 4.4E-16. A Gaussian is never written
  as a percentage: the pendulum's 67.65 with a σ of 0.61% renders "67.65(41)" (#1081);
* a **Box** (or Trapezoid) fuzz is marked with an asterisk, at the last place whose half unit is at least
  the fuzz, so an asterisk never claims less fuzz than there is. A computed 9.80665 ± 0.00035 renders "9.807\*",
  which reads back as ±0.0005; "2.50[5]" and "9.81±0.05" render "2.5\*" and "9.8\*", which state them exactly.
  The value is rounded to that place, but its rounding is not added to the fuzz, so the interval written
  can miss an edge of the true one by up to half a unit: 9.8063 lies outside "9.807\*".
  A Box whose tolerance was **written**, and which an asterisk cannot state exactly, is stated as it was written
  (#1109): "9.81[1]", "9.810[12]" and "9.80665[35]" render as they were typed, where they were "9.8\*", "9.8\*" and
  "9.807\*", which read back as up to five times wider;
  γ, which the library holds to fifty places, renders all fifty;
* a fuzz that is only **double-precision noise**, no more than four unit roundoffs of the value (4u|x|,
  about 4.4E-16 relative), is marked "≈" (#900), and the value is written as the shortest decimal within
  those four unit roundoffs. So the Double 0.1 * 3.0, which is 0.30000000000000004, renders "0.3≈"; π held as a
  Double renders "3.141592653589793≈"; 1 + π renders "4.141592653589793≈"; and 2.5 + 2.5, whose fuzz is
  about 8E-16, renders "5.≈". The mark claims four unit roundoffs, which is never less than the fuzz it
  replaces. Like an asterisk, it needs a decimal point, and goes before any exponent: 1E16 + 1, which a
  Double rounds to 1E16, renders "1.≈E+16". A Gaussian is stated however fine, as above;
* a Box too coarse to mark is stated. An asterisk needs at least a units digit, in the mantissa where the
  value is written in scientific notation, so 3 ± 1 and 50 ± 2 are stated, where marking them would write
  "0.\*E+01" and "5.\*E+01". 100 ± 0.5 is "100.\*", and 12345.678 ± 3 is "1.235\*E+04";
* a relative Box or Trapezoid fuzz of more than 0.01% is written as a percentage, as "4.0±3.5%". A ± states
  an interval, so the plain grammar reads "4.0±3.5%" and "9.81±0.005" back as a Box (#1072).

| Value | Fuzz | Renders |
|---|---|---|
| 1.0 | Gaussian, σ = 4.40E-16 | 1.00000000000000000(44) |
| 1000.0 | Gaussian, σ = 4.40E-13 | 1000.00000000000000(44) |
| 1.0E-6 | Gaussian, σ = 4.40E-22 | 1.00000000000000000(44)E-06 |
| 1.0 | Box, half-width 5.0E-16 | 1.000000000000000\* |
| 1.0 | Box, half-width 8.88E-16 | 1.00000000000000\* |
| 9.81 | Box, half-width 0.005 | 9.81\* |
| 9.81 | Box, half-width 0.01 | 9.8\* |
| 9.80665 | Box, half-width 0.00035 | 9.807\* |
| 9.80665 | Box, written as "9.80665[35]" | 9.80665[35] |
| 1.0E-6 | Box, half-width 5.0E-7 | 1.\*E-06 |
| 0.30000000000000004 | Box, half-width 2.78E-17 | 0.3≈ |
| 1.0E16 | Box, half-width 1.0 | 1.≈E+16 |

**Round trips.** Parsing a rendered value and rendering it again gives back the same string. The fuzz it
gives back is the asterisk's half unit, which is never less than the original and less than ten times it:
"9.807\*" carries 3.5E-4 but reads back as ±5E-4. "≈" reads back as four unit roundoffs of the value
written, a Box, so "0.3≈" is 0.3 ± 1.33E-16, which contains the 0.30000000000000004 it came from. The exact fuzz is lost, and so, where the place moves, is
a digit of the value: a computed 9.81 ± 0.01 renders "9.8\*", which reads back as 9.8. A written tolerance is not
lost: "9.81[1]" renders "9.81[1]" (#1109).

The asterisk is a convenience of this library, not part of the GUM (JCGM 100:2008), which always states
the uncertainty. To render that way, set `number.render.strict-gum = true` in your `application.conf`, or
pass `-Dnumber.render.strict-gum=true`. Every fuzz is then stated in brackets: "2.5\*" renders "2.50[5]"
(±5 in the last place shown, which is ±0.05 again); 2.5 + 2.5 renders "5.0000000000000000[8]" rather than
"5.≈"; 0.1 × 3.0 renders "0.300000000000000040[28]" rather than "0.3≈"; and a computed 9.80665 ± 0.00035 renders "9.80665[35]" rather than "9.807\*".
The setting changes only rendering; an asterisk and "≈" are always accepted on input.

See _RealWorksheet.sc_

The rules are a little different if you define a number using a floating-point literal such as _Number(1.23400)_,
the compiler will treat that as a fuzzy number, even though it ends with two zeroes because the compiler essentially ignores them.
However, _Real(1.23)_ will be considered exact while _Real(1.234)_ will not.
It's best always to use a String if you want to be explicit about the fuzziness.

**0.1 × 3 is exact in both modules** (#906). Core's `FuzzyNumber(0.1)` and algebra's `Real(0.1)` each read the
Double 0.1 as the decimal it was written as, 1/10, so the library's product with 3 is exactly 0.3, rendered "0.3"
in both. What renders "0.3≈" is a product that Scala has already computed: `0.1 * 3.0` is the Double
0.30000000000000004 before either module sees it, and `FuzzyNumber(0.1 * 3.0)` and `Real(0.1 * 3.0)` both mark
it as noise. So where the README says 0.1 × 3.0 renders "0.3≈", it means that Double.

In general, the form of a number to be parsed from a String is:

```ebnf
// Grammar for parsing Number strings
number ::= powerOfE | root | value? representation?
powerOfE ::= eSymbol "∧" value | eSymbol superscript | eRootSign eSymbol
eSymbol ::= "e" | "𝜀"
superscript ::= "²" | "³" | "⁴" | "⁵" | "⁶" | "⁷" | "⁸" | "⁹"
eRootSign ::= "√" | "∛" | "∜"
root ::= rootSign value
rootSign ::= "√" | "∛" | "³√"
representation ::= "%" | "°" | "pi" | "PI" | "π" | "𝛑" | "Radian" | eSymbol
value ::= fuzzyValue | sign? nominalValue
fuzzyValue ::= sign? integerPart "." fractionalPart? ( fuzz exponent? | exponent fuzz )
nominalValue ::= integerPart ( "." fractionalPart )? exponent? | rational | vulgarFraction
rational ::= digits "/" digits
vulgarFraction ::= "½" | "⅓" | "⅔" | "¼" | "¾" | ... (one Unicode fraction character)
integerPart ::= digits
fractionalPart ::= digits
fuzz ::= "*" | "..." | "≈" | "(" fuzzDigits ")" | "[" fuzzDigits "]"
fuzzDigits ::= one or two digits
exponent ::= E sign? digits
```

Note that the __pi__ symbol is, in Unicode, \uD835\uDED1 (&#xD835;&#xDED1;).
__e__ is written as the letter "e", as algebra and expression write it; until 1.15.0 core wrote the italic epsilon
"𝜀" (\uD835\uDF00), which is still read (#906). An "e" followed by digits is an exponent, which needs a decimal point
before it: "2.0e5" is 200000, and "2e" is 2e.  
A root is written the way it renders, with its sign before the radicand: "√2" is the square root of 2, and "∛5" the cube root of 5
("³√", the cube-root sign before 1.13.3, is also read).
A power of e is written the way it renders, too (#855): "e²" is e², "√e" is the square root of e, and "e∧-1", "e∧⅔" or "e∧1.5*" is e raised to that value.
A bare "e", or "1e", is e itself; any other value before "e" is that multiple of e, so "2e" is 2e (#873).
No representation holds 2e exactly, so it is the decimal 5.43656365691809, and renders as one.
A power of e renders as e∧y only while its exponent is exact; e × 2, whose exponent would be the fuzzy 1 + ln 2, is
the same decimal as 2 × e. (In an _Expression_, 2 * e is kept as it is, and renders as 2·e.)
Every other representation follows the value.
A number must have at least one of either the value or the representation components.
If no explicit representation is specified, then the number will be a _PureNumber_ (an ordinary number).
If you want to get exact trigonometric values, then it's important to specify the representation as $\pi$ (or e).

### Number creation
Parsing, described above, is really the most precise way of specifying numerical values.
But, of course, it's a lot easier to write code that uses numerical literals.
For _Int_ and _Long_, these give us no problems, of course.
Neither is there any issue with _Rational_, _BigDecimal_, and _BigInt_.
_BigDecimal_ values are represented internally by _Rational_.
There are two ways to specify _Rational_ numbers:

* one is to create a _String_ of the form _r"n/d"_ where _n_ and _d_ represent the numerator and the denominator;
* the other way is simply to write _n:/d_ (again _n_ and _d_ are as above).

Either of these methods will require importing the appropriate implicit classes from _Rational_.
It's probably the simplest just to include:

```scala
import Rational._
```

_Doubles_ are where the trickiest conversions apply.
Writing something like _FuzzyNumber(3.1415927)_ will result in a fuzzy number with error bounds of 5 * 10∧-7.
To be consistent with the _String_ representation, _FuzzyNumber(1.25)_ will result in an exact number represented internally
by a _Rational_ of 5/4.
However, if you want to force a number like 3.1415927 to be exact, then you will need to write

    FuzzyNumber("3.141592700")

For fuzzy numbers in standard scientific notation, write the standard deviation in parentheses,
counted in units of the last place. For example, the proton-electron mass ratio:

    FuzzyNumber("1836.15267343(11)")

The operator "~", which did the same following a _Double_ (`1836.15267343 ~ 11`), was deprecated in 1.14.0
(#900) and removed in 1.15.0 (#910).

### Rendering
There are three types of rendering available: _render_, _toLatex_ and _toString_.
The latter method is primarily for debugging purposes and so tends to mirror the actual structure of an object.
The _render_ method is defined in the trait _Renderable_.
Its purpose is to render a _Valuable_ object in as natural and appropriate a form as possible.
The latex renderer is defined in the trait _LatexRenderable_.
Its purpose is to render a _Valuable_ object in a form suitable for use in a LaTeX document,
that's to say as a mathematical expression.
For this to work, you will need to import com.phasmidsoftware.number.algebra.util.LatexRenderer._
A rational that is not whole is written, in _render_ as well as in LaTeX, as a terminating decimal where it
has one, 3.14 or 0.125; otherwise as a fraction, 22/7 or `\tfrac{22}{7}`, when that is at most
`number.render.fraction-width` characters (10 by default, #1024). A wider one is written as a repeating decimal,
0.00000000<3> or `0.00000000\overline{3}`, when the repeating group is at most `number.render.longest-period`
digits (10 by default), and as a fraction otherwise. The `decimal` style, the default until 1.15.2, writes every
repeating value it can as a repeating decimal, 22/7 as 3.<142857>. Set these in your `application.conf`, or pass
`-Dnumber.render.rational-style=decimal`. See [Configuration](#configuration) for the other rendering settings.
The settings are read once, so to choose a style for one rendering, use _renderInStyle_ or _toLatexInStyle_ on any
_Eager_ value, which take the style and, optionally, the other settings: `e.renderInStyle(RationalStyle.Decimal)` is
3.<142857> for 22/7, and `e.toLatexInStyle(RationalStyle.Fraction)` is `\tfrac{22}{7}` (#1024). The style applies to
a _RationalNumber_ or a _Real_ with no fuzz; any other value renders as _render_ writes it.

For a table, where every entry must fit the same space, use _render(width)_: at most _width_ characters,
everything counted, unpadded (#950).
It uses the value's own rendering where that fits; otherwise a decimal with as many significant digits as fit,
positionally or in scientific notation, whichever keeps more, marked with "\*" where it is not the exact value.
A fuzzy value is never shown to more places than its fuzz allows, and where nothing fits the result is
_width_ hash signs, as in a spreadsheet: ⅓ in 8 is `0.33333*`, 123456789 in 8 is `1.2*E+08`.
Pass `decimal = false` to allow a symbolic rendering such as `⅓𝛑` where it fits.

The rest of this section pertains to the `core` module.
including _Field_, _Number_, _Rational_, Complex, etc.
For the prettiest output, you should use _render_ rather than _toString_ (which is basically for debugging).

Generally speaking, the output _String_ corresponding to a _Number_ will be the same as the input _String_,
although that is not guaranteed.
Numeric quantities followed by "(xx)" show standard scientific notation, as in the GUM (JCGM 100:2008, §7.2.2),
where _xx_ is the standard deviation of the error in units of the last two digits: "3.1416(12)" means 3.1416 ± 0.0012.
The standard deviation is always rendered as two digits, rounded to nearest (§7.2.6).
If a number is followed by "\[x\]" or "\[xx\]" this corresponds to a "box" (i.e., truncated uniform) probability density function,
and the bracket holds its half-width: one or two digits, rounded up, since a bound must never shrink.
A trailing "\*" is a box whose half-width is half a unit in the last place: "1.0\*" means the same as "1.00\[5\]".
It's unlikely that you'll need to use the bracket form since box is the default shape when specifying fuzzy numbers with a _String_.
In every case, the nominal value is rounded (never truncated) to the place of the error's last digit.

For _Rational_ numbers, it is most likely that the number will be rendered as exactly as possible.
For values which are exactly renderable using decimal notation, that will be the result.
For values which have a repeating sequence in decimal notation, the repeating sequence will be enclosed within &lt; and &gt;.
If the repeating sequence is too long (or too hard to identify), and if the denominator is less than 100,000,
the number will render as a rational, i.e., numerator/denominator.
Otherwise, the number will render as many digits as possible, with "..." added to the end.

### Fuzzy
The _Fuzzy[X]_ trait defines a typeclass which adds fuzziness to any object type.
There is exactly one method defined and that is _same_:

```scala
def same(p: Double)(x1: X, x2: X): Boolean
```

Given a confidence value _p_ (a probability between 0 and 1: see _Confidence_, below), this method will determine if any two objects of type _X_
can be considered the same.
If _p_ is 0, then all _Fuzzy_ quantities will be considered the same (i.e. _same_ returns true).
If _p_ is 1, then _Fuzzy_ quantities will only be considered the same if the numbers actually are exactly the same
(in practice, this generally means that passing 1 for _p_ will result in a false return).

The _fuzzyCompare_ method of _FuzzyNumber_ does use the _same_ method.

#### Confidence
Every fuzzy comparison takes a _confidence_ (called _p_ in algebra's _FuzzyEq_).
The terms are defined in the scaladoc of _Shape_, and were settled in [#870](https://github.com/rchillyard/Number/issues/870):
* The fuzz has a size _l_: the standard deviation of a _Gaussian_, the half-width of a _Box_, the support of a _Trapezoid_.
* The _coverage_ _P(x)_ = _shape.probability(l, x)_ is the probability that the error lies within ±_x_.
* The _tail_ is _T(x)_ = 1 − _P(x)_.
* The confidence _c_ is a tail, that is, a significance level: a larger _c_ is stricter.
  The usual value is _oneSigma_ = 0.317, the tail of a _Gaussian_ at one standard deviation.
* _wiggle(c)_ is the inverse of the tail: _T(wiggle(c))_ = _c_, so _wiggle(0)_ is infinite and _wiggle(1)_ is 0.
* _thresholdConfidence_ of a fuzzy number _x_ is _T(|x|)_, a p-value.
  _isProbablyZero(c)_ holds exactly when _c_ ≤ _thresholdConfidence_.

Each _Shape_ defines only _probability_ and its inverse, _wiggle_; everything else is derived from those two.

Note that the _Fuzzy_ trait assumes nothing at all about the representation of _X_, or even if _X_ is numeric.
The spec file shows an example where _X_ represents a color.
In the vast majority of cases, the _X_ of _Fuzzy_ will be _Double_.

### Comparison
Comparison between _Numbers_ is based on their values, providing that they belong to the same domain (see _Representation_, below).
If they are from different domains, one number will be converted to the domain of the other.
If, after any conversion is taken into account, the two values compare equal, then the _Numbers_ are equal.
For _ExactNumber_, comparison ends there.

However, for _FuzzyNumber_, it is then determined whether there is a significant overlap
between the fuzz of the two numbers.
See _Fuzzy_, above.
The _FuzzyNumber_ object has a method _fuzzyCompare_, which invokes _same_ for two fuzzy numbers, given a confidence value.
This, in turn, is invoked by the _fuzzyCompare_ method of a _FuzzyNumber_, which compares it with another.

If the difference of the two numbers is probably zero at the given confidence (see _Confidence_, above),
then the comparison yields 0 (equal).
Each of the comparison methods involved has a signature which includes a confidence.
The _compare_ method of _FuzzyNumber_ uses _oneSigma_.
In algebra, `x ~= y` uses _p_ = 0.5 and `x ~= (y, p)` takes it explicitly.

### Mill
The _Mill_ trait (in `algebra.grammar.mill`) allows expressions to be evaluated using RPN (Reverse Polish Notation).
It evaluates through a _MathAlgebra_, so the same mill can build whatever the algebra builds.
For example:

```scala
val eo: Option[Expression] = Mill.parse("42 37 + 2 *").toOption.flatMap(_.evaluate[Expression])
```

yields the optional _Expression_ with a materialized value of 158,
while `evaluate(using MathAlgebra.double)` yields `Some(158.0)`
and `evaluate(using PlainRendering)` renders it as "(42 + 37) * 2".
See the code for other methods for defining _Mill_ operations.

The _Mill\.parse_ method in turn invokes methods of _MillParser_.

The _Mill_ offers two parsers: one is a pure RPN parser (as described above).
The other is an infix parser that uses
[Dijkstra's Shunting Yard algorithm](https://en.wikipedia.org/wiki/Shunting-yard_algorithm)
to build a _Mill_.

Some of the operators of _Mill_ are as follows:

    ∧: Power (also ^)
    +: Add
    -: Subtract
    *: Multiply (also ×)
    /: Divide (also ÷)
    v: Sqrt
    <>: Swap
    : Noop
    (: Open
    ): Close

Additional operators include _clr_, _chs_, _inv_, _ln_, _exp_, _sin_, _cos_.

### (core) Field
The most general form of mathematical quantity is represented by a _Field_.
See [Field](https://en.wikipedia.org/wiki/Field_(mathematics)).
A field supports operations such as addition, subtraction, multiplication, and division.
We also support powers because, at least for integer powers, raising to a power is simply iterating over a number of multiplications.

_Field_ extends _Numerical_ which, in turn, extends _NumberLike_ (see definitions below).

The three types of _Field_ supported are _Real_, _Algebraic_, and _Complex_.
_Real_ is a wrapper around a _Number_ (see below) while _Complex_ (see below) is a wrapper around two _Number_s (more or less).

### (core) FuzzyNumber
_FuzzyNumber_ is the one number class in core: a case class that extends _Numerical_ (but not _Field_).
It has three members:
* value (type _Value_): the numerical value of the number;
* representation (type _Representation_): the domain of the value (scalar, radian, log, root, etc.);
* (optional) fuzz (type _Fuzziness\[Double]_): the fuzziness of the number, which is _None_ for an exact number.

Until 1.14.0 there was a trait _Number_ with two subtypes, _ExactNumber_ and _FuzzyNumber_, under an abstract class _GeneralNumber_ (#330, #251, #823).
_Number_ and the object _ExactNumber_ remain through 1.14.x as deprecated aliases, and go in 1.15.0.

### Value
The "value" of a _FuzzyNumber_ is represented by the following type (see _com.phasmidsoftware.number.package.scala_):

```scala
type Value = Either[Either[Option[Double], Rational], Int]
```

Thus, an integer _x_ is represented by _Right(x)_.
A _Rational_ _x_ is represented by a _Left(Right(x))_.
A _Double_ _x_ is represented by a _Left(Left(Some(x)))_.
There is also an invalid _Number_ case (_NaN_) which is represented by _Left(Left(Left(None)))_.

This _Value_ is always of the rightmost type possible: given the various possible specializations.
Thus, an _Int_ _x_ which is in range will be represented by _Right(x)_.
Thus, a _Rational_ with numerator _x_ and unit denominator, where _x_ is in the range of an _Int_, will be represented by _Right(x)_.
It is also possible that a _Double_ _x_ will be represented by a _Left(Right(Rational(x)))_.
For this to happen, the value in question must have fewer than three decimal places (similar to the parsing scheme).

### RealField
_Real_ is a wrapper around a _Number_ and implements _Field_.
Most of the things you can do with a _Number_, you can also do with a _Real_.
In general, a RealField will be part of the domain $\mathbb{R}$ but specific instances might belong to $\mathbb{N}$, $\mathbb{Z}$, or $\mathbb{Q}$.
It's even possible to have a _Real_ which belongs to $\mathbb{C}$, in the case of a root of a negative quantity.

In addition to the properties of _Field_, the following methods are defined:

```scala
def sqrt: Field
def sin: Field
def cos: Field
def tan: Field
def atan(y: RealField): Field
def log(b: RealField): Field
def ln: Field
def exp: Field
def toDouble: Double
```

For examples of usage, especially constructing _Real_ objects, please see _RealWorksheet.sc_.

### Complex
There are two types of _Complex_: _ComplexCartesian_ and _ComplexPolar_.
Complex numbers support all the _Field_ operations, as well as _modulus_, _argument_, _rotate_, and _conjugate_.
It is easy to convert between the two types of _Complex_.

The _ComplexPolar_ object has an additional member (as well as the real and imaginary parts):
the number of branches.
For example, the square root of 2 should have two branches, yielding: $±√2$.

There are two ways to parse a _String_ as a _Complex_ (in each case, the parsing of the _String_ is identical):
* _Complex.parse(String)_: will return a _Try\[Complex]_;
* **C**"...": will return a Complex (or throw an exception).

For example (see also _Complex.sc_).

    C"1i0" : ComplexCartesian(1,0)
    C"1-i1" : ComplexCartesian(1,-1)
    C"1ipi" : ComplexPolar(1,pi)
    C"1-i" : ComplexCartesian(1,-1)
    C"-i3" : ComplexCartesian(0,-3)

A coefficient of one may be left out after a sign or on its own (_i_, _-i_, _1+i_), and this is how
_render_ writes it: ComplexCartesian(1,-1) renders as "(1-i)", and ComplexCartesian(0,-3) as "-i3".

Additionally (see below), it is possible to define imaginary values on their own using the following syntax:

```scala
val x = FuzzyNumber.i
import SquareRoot.IntToImaginary
val y = 2.i // to give 2i
```

See under Algebra/Imaginary Numbers for the new way of defining imaginary values.

### Algebraic
An _Algebraic_ is a particular root of some polynomial function.
It has an equation attribute (of type _Equation_) and a branch attribute (where the number of branches is the degree of the polynomial).
In order to realize an _Algebraic_ as an actual numerical value (or _String_), you must solve it and thus create s
_Solution_.
A _Solution_ typically has two parts: the base value (a _PureNumber_) and the offset (which depends on the branch).
The offset will typically have a different representation such as _SquareRoot_.
An example of an _Algebraic_ is _phi_, the Golden Ratio.
An _Algebraic_ is considered an exact value, although rendering it in decimal form may result in an approximation.

An _Algebraic_ extends _Field_ so can be operated on as any other field.
Additionally, there are other operations, unique to _Algebraic_, that allow exact transformations.
Examples include scale, negate, add, multiply, etc.

_Algebraic_ is a parallel concept to _Complex_ (and _Real_).

The hierarchy of _Algebraic_ is (currently) as follows:
* _Algebraic_
    * _Algebraic_Linear_ (case class representing a Rational number defined as the root (solution) of a monic linear equation)
    * _Algebraic_Quadratic_ (case class representing a quantity defined as the root (solution) of a monic quadratic equation)

### Representation
Representation (called Factor before version 1.11.0) represents the domain in which a numerical quantity exists.
We are most familiar with the pure-number domain, including all the counting numbers,
the decimal numbers, and the so-called "real" numbers.

Slightly less familiar are numbers like $2\pi$ (we call the domain of such numbers "radians"), $\log_e 2$, $e∧2$, and $√2$.
All these numbers can be represented exactly by judicious use of the following classes.

The hierarchy of _Representation_ is as follows:
* _Representation_ (trait: the domain of representations)
    * _Scalar_ (trait: the domain of ordinary numbers)
        * _PureNumber_ (object: the domain of pure numbers)
        * _Radian_ (object: the domain of radians)
    * _Exponential_ (trait: the domain of exponential quantities where the corresponding value is a logarithm)
        * _NaturalExponential_
        * _BinaryExponential_
        * _InversePower_ (trait: all the roots)
            * _NthRoot_ (abstract class)
                * _SquareRoot_ (object: the domain of square roots)
                * _CubeRoot_ (object: the domain of cube roots)
            * _AnyRoot_ (case class: a generalized root based on a _Rational_)

As of V 1.0.2, _NthRoot_ is a subclass of _InversePower_.
The inverse power (which root) is a _Rational_ in the case of _InversePower_ but an _Int_ in the case of _NthRoot_.

These allow certain quantities to be expressed exactly, for example, $sin(\frac{\pi}{3})$ is the square root of $\frac{3}{4}$.
The true (_Scalar_) values of the logarithmic numbers are
$e∧x$, $2∧x$, and $10∧x$ respectively, where $x$ is the "value" of the _Number_.

Trigonometrical functions are designed to work with _Radian_ quantities.
Such values are limited (modulated) to be in the range $-\pi...\pi$.
However, this modulation typically happens inside operations or as part of _render_, so it is still possible to define a value of $2\pi$.
For example, if you want to check that the sine of $\frac{\pi}{2}$ is equal to 1 exactly, then you should write the following:

```scala
val target = (FuzzyNumber.pi/2).sin
target shouldBe FuzzyNumber.one
```
Similarly, if you use the _atan_ method on a _Scalar_ number, the result will be a number (possibly exact) whose representation is __Radian__.

The e (__NatLog__) representation works quite differently.
It is not a simple matter of scaling.
A _Number_ of the form _Number(x, NatLog)_ actually evaluates to $e∧x$ rather than $e x$.

It would be possible to implement $\pi$ values similarly to e values (as evaluations of $e∧{ix}$).
However, this is not currently done (future enhancement?).
See Complex numbers.

Negative values associated with _SquareRoot_ are imaginary numbers.

### Constants
Constant values of fields are defined in the _Constants_ object.
Many of the values are dependent on constants in the _Number_ class which defines values for _pi_,
$\pi$, _e_, _one_, _zero_, _i_, etc.

The _Constants_ object also contains a number of fundamental (physical and mathematical) constant definitions, in addition to those defined by _Number_.
For example, _c_ (speed of light), _alpha_ (fine structure constant), etc.

### NumberLike (obsolete)
_NumberLike_ is a trait that defines behavior which is of the most general number-like nature.
The specific methods defined are:

```scala
def isExact(maybeRep: Option[Representation]): Boolean // determines if this object is exact in the domain of the (optional) representation
def isExact: Boolean = isExact(None)
def asNumber: Option[FuzzyNumber]
def render: String
```

Additionally, there are two methods relating to the Set of which this _NumberLike_ object is a member, such as
the integers ($\mathbb{Z}$)

```scala
def memberOf: Option[NumberSet]
def memberOf(set: NumberSet): Boolean
```

### Numerical
_Numerical_ extends _NumberLike_.
Additional methods include:

```scala
def isSame(x: Numerical): Boolean // determines if this and x are equivalent, numerically.
def isInfinite: Boolean
def isZero: Boolean
def isUnity: Boolean
def signum: Int
def unary_- : Field
def invert: Field
def normalize: Field
def asComplex: Complex
def asReal: Option[RealField]
```

### NumberSet (obsolete)
_NumberSet_ is a trait that recognizes the following sets:
* N: $\mathbb{N}$ (the counting numbers);
* Z: $\mathbb{Z}$ (the integers);
* Q: $\mathbb{Q}$ (the rationals);
* R: $\mathbb{R}$ (the reals);
* C: $\mathbb{C}$ (the complex numbers);

The most important method is:

```scala
def isMember(x: NumberLike): Boolean
```

which will yield the most exclusive set that x belongs to.

### Lazy Evaluation
`Number` lazy evaluation via a trait called _Expression_.
The advantage of lazy evaluation is not so much performance.
That's going to be neither here nor there.
But it is in avoiding precision loss in some circumstances.
The simplification mechanism which is invoked when materializing an expression goes to great lengths to cancel out any loss of precision.

An example of this is the expression _(√3 + 1)(√3 - 1)_.
It is clear that this should have a value of exactly 2.
However, it is not trivial to do the appropriate matching to achieve this simplification.
This is why _Number_ uses the **Matchers** package (https://github.com/rchillyard/Matchers).

The simplification mechanism uses its own _ExpressionMatchers_, which is an extension of _Matchers_.
The current set of expression optimizations is somewhat limited, but it catches the most important cases.

For example, suppose an expression you are working on involves the square root of, say, 7.
However, you don't particularly pay attention to the fact that later on in the calculation, you square everything.
If you don't use lazy evaluation, your final result will have an error bound, even though the true value should be
proportional to exactly 7.

It's important to realize that, to get the benefit of this behavior, you must use the _Expression_ mechanism (not a pure _Number_).

      it should "give precise result for sqrt(7)∧2" in {
        val x: Expression = Number(7)
        val y = x.sqrt
        val z = y ∧ 2
        z.materialize shouldBe Number(7)
      }
      it should "show ∧2 and sqrt for illustrative purposes" in {
        val seven = Number(7)
        val x = seven.sqrt
        val y = x ∧ 2
        y shouldEqual Number(7)
        y shouldBe Number(7)
      }

The second test fails with "7.000000000000001 was not equal to 7," although if we do a fuzzy comparison,
using a custom equality test, we can at least make _y shouldEqual 7_ work.

NOTE: from V 1.0.12 onwards, there are more special cases implemented in the _Number_ code, and so many of these issues
which required the use of _Expressions_ will now work just using _Numbers_.
This is particularly true of the example above involving the square root of 7.

There is an implicit class _ExpressionOps_ which provides methods which allow _Number_ operations to behave as expressions.
So, for example, you can write:

```scala
val x = Number(1) + 2
```

For this to compile properly, you will need to import the _ExpressionOps_ class.

The one drawback of the _Expression_ mechanism is that, when you want to convert back to a _Number_, it is a little awkward.
You can use the _asNumber_ method (which returns an _Option\[Number\]_), or you can use an implicit converter
(in which case, you will need to ensure that you have _Number.__ imported).
If you use the latter mechanism, keep in mind that it's possible that an exception will be thrown.

See below for the different types of _Expression_.

### Context
When evaluating an _Expression_, we need to know what are the acceptable contexts for the evaluation.
For instance, if we are going to try to print a number as a decimal representation (of a binary representation),
we will need to evaluate the number in the _RestrictedContext(PureNumber)_ context.
Often, this will require an approximation (i.e., the generation of a _FuzzyNumber_).

The _hierarchy_ of Context is as follows:
* _Context_ (trait: closely related to Representation: it is used to determine which domains are acceptable in a particular context)
    * _RestrictedContext_ (case class accepts only a specific _Representation_)
    * _AnyContext_ (object: accepts any _Representation_)
    * _ImpossibleContext_ (object: accepts no _Representation_)

### Transcendental Numbers
Transcendental numbers are declared as subtypes of _Transcendental_, although $\pi$ and e are, additionally, declared as _Number_, _Real_, and _Expression_.
A transcendental is declared as a (named) _Expression_, where the expression might simply be a constant.
For example, L2 is defined as the natural log of 2 and has a name: "ln(2)".
Another example is $\gamma$, the Euler-Mascheroni constant.
See the _Introduction.sc_ worksheet for examples of usage.
The current list of transcendental numbers includes: $\pi$, e, $\gamma$, _ln(2)_, _lg(e)_, where _lg_ represents log to the base 2.

### Error Bounds (Fuzziness)
The error bounds are represented by the _Fuzz[Double]_ class.
A _Number_ with _None_ for the _fuzz_ is an _ExactNumber_, otherwise, _FuzzyNumber_.
There are three major attributes of fuzz: shape, style (either relative or absolute), and the value
(called _magnitude_ when absolute, and _tolerance_ when relative).
Shape describes the probability density function (PDF) of values compared to the nominal value.
There are three types of shape:
* _Box_: a truncated uniform probability density function--magnitude/tolerance relate to half the width of the non-zero probability section.
* _Gaussian_: a normal probability density function: the nominal value is at the mean, and _magnitude/tolerance_ is the standard deviation.
* _Trapezoid_: the convolution of two boxes of half-widths _a_ ≤ _b_, with a flat top and two ramps; its size is the support _a_ + _b_.

It's easy to convert between these four different possibilities.
Generally speaking, when doing addition (or when a _Number_ is first defined), it's convenient for the fuzz to be absolute.
When performing any other operation, it's most convenient for the fuzz to be relative.
Two _Box_-shaped fuzzes convolve to a _Trapezoid_.
Every other combination (using convolution) is done on _Gaussian_ PDFs of the same standard deviations, which can easily be combined.
Likewise, the zero tests (_isProbablyZero_, _thresholdConfidence_) treat a _Box_ or _Trapezoid_ as the _Gaussian_ of the same standard deviation.

So, why is relative fuzz usually the best? Well, consider scaling--multiplying by a constant.
The relative fuzz doesn't change at all.
In the following, $f$ is a constant factor.
Let's assume that $y=fx$.

Differentiating, we get,

$$Δy=fΔx$$

Dividing both sides by _y_, yields

$$\frac{Δy}{y}=\frac{Δx}{x}$$

Thus, the relative fuzz of _y_ is equal to the relative fuzz of _x_.

When we multiply two fuzzy numbers together, we add the relative fuzzes together:

$$z+Δz=(x+Δx)(y+Δy)$$

Therefore, (ignoring the term which is $ΔxΔy$),

$$Δz=yΔx+xΔy$$

Dividing both sides by $z$:

$$\frac{Δz}{z}=\frac{Δx}{x}+\frac{Δy}{y}$$

Thus, the relative fuzz of _z_ is equal to the sum of the relative fuzzes of _x_ and _y_.

But, when _Δx_ and _Δy_ are taken from a _Gaussian_ probability density function, the convolution of those two PDFs,
is given by slightly different expressions depending on whether the PDFs are independent or correlated.
See the code (_Fuzz_) for details.

Things get only slightly more complex when applying monadic (single operand) functions or applying a function such
as $z=x∧y$:

In general, when we apply a monadic operator $y=f(x)$ (such as constant factor, as above, or power, or one of the trigonometric operators),
the formula for the relative fuzz of the result $\frac{Δy}{y}$ based on the relative fuzz of the input $\frac{Δx}{x}$ is:

$$\frac{Δy}{y}=\frac{x \frac{dy}{dx}(x)}{f(x)}\frac{Δx}{x}$$

Constants cancel, powers survive as is and so on.

For example, if $y=e∧x$ then

$$\frac{Δy}{y}=x\frac{Δx}{x}$$

Again, these formulas can be looked up in the code.

That is the first-order term. Where $f'(x)$ is zero, as for sin at π/2, cos at 0 or cosh at 0, it is zero too, and the
spread of the result is second-order: $\frac{1}{2}f''(x)Δx^2$. So each operation also gives its relative curvature,
$x^2 f''(x)/f(x)$, and the result's fuzz includes that term (#896): sin(π/2 ± 0.01) is 1 ± 7.1E-5, which is
$0.01^2/\sqrt{2}$, the standard deviation of $1-X^2/2$. For a Gaussian the two terms are added in quadrature; for a Box
they are added, so that the Box holds every value of $f(x ± a)$. Elsewhere the second term is negligible.

At $x = 0$ a relative fuzz says nothing, so the fuzz of a fuzzy zero is carried through the function itself:
sin(0 ± 0.1) is 0 ± 0.0998 (#902).

Sine, cosine and tangent are computed by _Math.sin_, _Math.cos_ and _Math.tan_ on the value in radians (#893, #897),
which are within one ULP; the result claims that, plus the fuzz of its argument carried through the derivative.
An exact rational multiple of π, in Radian, keeps its exact value where it has one: sin(π/6) is ½.

Comparing two fuzzy numbers involves subtracting the two numbers and then determining if zero lies
within the wiggle room of the difference.
If the difference's _thresholdConfidence_ (the tail beyond its nominal value) is at least the confidence asked for
(_oneSigma_ by default--although there are method signatures that allow for different values),
then we consider that the difference is zero (method _isProbablyZero_) or that it has a signum of 0.

### Numeric Operations
Numeric operations (i.e., eager operations) are performed using a set of subtypes of _Operation_.
The common feature of these _Operation_ types is that they provide a set of functions
each of which can be applied to a different type of _Value_ (viz., _Int_, _Rational_, _Double_).

The hierarchy of Operation is as follows:
* _Operation_ (trait)
    * _MonadicOperation_ (trait)
        * _MonadicOperationAtan_
        * _MonadicOperationNegate_
        * _MonadicOperationLog_
        * _MonadicOperationModulate_
        * _MonadicOperationScale_
        * _MonadicOperationSin_
        * _MonadicOperationFunc_
        * _MonadicOperationSqrt_
        * _MonadicOperationInvert_
        * _MonadicOperationExp_
    * _DyadicOperation_ (trait)
        * _DyadicOperationPlus_
        * _DyadicOperationTimes_
        * _DyadicOperationPower_

### Approximation
The _Approximation_ object provides a method _solve_ which will implement the Newton-Raphson method of approximation
and also Halley's method (if you need it).
See Newton.sc for examples.

### Continued Fractions
This library includes a facility to create continued fractions which can be used to define (or approximate)
constant values.
See the worksheet _ContinuedFractions.sc_.

For example, the golden ratio ($\phi$) can be evaluated using an infinite continued fraction where
the coefficients are all 1.
Continued fractions can be used to generate "convergents" which are rational numbers and which
approximate a value.
For example, the convergents for $\pi$ include with the familiar 22/7, 355/113, etc.

### Expressions
The lazy mechanism (see above) is based on _Expressions_.
Expressions are simplified (essentially, normalization) before being materialized.
The simplification mechanism is based on the _ExpressionMatchers_ package and is described
in the following document:

- **[Expression Simplification Pipeline](docs/testing/SimplificationPipeline.md)** - Detailed guide to the multi-phase simplification system

In the following, by "exact," we mean a quantity that is exact (like $\pi$ or $√2$),
even though it might not be possible to represent it exactly using
base-10 (or base-2) notation.
Obviously, we could represent $\pi$ exactly if we wrote it in base-$\pi$ notation.

The hierarchy of _Expression_ (i.e., lazy) types is as follows (as of version V 1.2.8):
* _Expression_ (trait: all lazy _NumberLike_ objects)
    * _AtomicExpression_ (trait: a single exact number)
        * _FieldExpression_ (abstract class)
            * _Literal_ (case class: defined as a _Field_ and an optional name)
            * _NamedConstant_ (abstract class)
                * _ScalarConstant_ (abstract class)
                    * _Zero_
                    * _One_
                    * _Two_
                    * _Half_
                    * _MinusOne_
                    * _ConstPi_
                * _Infinity_
                * _ConstE_
                * _ConstI_
        * _Transcendental_ (trait) defining exact numbers with no other definition
        * _Root_
            * _phi_ (object: $\phi$, the Golden Ratio)
            * _psi_ (object: $\psi$, the conjugate of $\phi$)
        * _Noop_ (object: not an expression)
    * _CompositeExpression_ (trait for any Expression that is defined by a tree of functions)
        * _BiFunction_ (case class: two expressions combined by a dyadic function--see below)
        * _Function_ (case class: one expression modified by a function--see below)
        * _Aggregate_ (case class: similar to _BiFunction_ but with multiple expressions all combined by the same dyadic function)
* _ExpressionFunction_ (trait)
    * _ExpressionBiFunction_ (trait used in _BiFunction_ (above))
        * _Atan_
        * _Log_
        * _Sum_
        * _Product_
        * _Power_
    * _ExpressionMonoFunction_ (trait used in _Function_ above)
        * _Cosine_
        * _Sine_
        * _Exp_
        * _Ln_
        * _Negate_
        * _Reciprocal_

### Other Types
Other types (for reference):
* _Representation_ (see above)
* _Context_ (see above)
* _Multivalued_
    * _Equation_ (trait defining an equation to be used in an _Algebraic_ quantity)
        * _Quadratic_ (case class defining a monic quadratic equation)
        * _LinearEquation_ (case class defining a monic linear equation)
* _Fuzz_
    * _GeneralNumber_
    * _Number_
    * _FuzzyNumber_
* _Fuzziness_
    * _RelativeFuzz_ (case class to represent relative values of fuzziness)
    * _AbsoluteFuzz_ (case class to represent absolute values of fuzziness)
* _Shape_
    * _Box_ (a probability density function for errors which is in the shape of a box)
    * _Gaussian_ (a probability density function for errors which is in the shape of a "normal" (Gaussian) distribution)
    * _Trapezoid_ (the convolution of two boxes)
* _Valuable_ (type-class trait used in fuzzy arithmetic and which extends _Fractional_ from the Scala library)
    * _ValuableDouble_
* _NumberSet_
    * _N_ (the natural, i.e., counting numbers)
    * _Z_ (the integers, i.e., whole numbers)
    * _Q_ (the rational numbers)
    * _R_ (the real numbers)
    * _C_ (the complex numbers)
* _Approximation_ (object with methods for solving functions using the Newton-Raphson method or, more generally, Householder's method)
* _Approximatable_ (supertype of _Field_ and _Expression_)
* _Numerical_ (super-trait of _Field_ and _Number_)
* _Operation_ (see above)
* _Prime_ (case class)
* _ContinuedFraction_ (case class)
* _Evaluatable_ (trait)
    * _ConFrac_ (class)

## Expression Module

Expressions are lazily evaluated and so can be used to avoid any unnecessary computation and,
especially, any approximation of what should be an exact value.

**Note** The expression module has been cloned and restructured from the `core` module. Although the expression package
still exists in core, it should not be used directly.

The Expression trait supports the following operations:

* **`materialize`** - Simplifies and evaluates the expression (as an `Eager`) by applying rules of arithmetic.
* **`simplify`** - Simplifies the expression by applying rules of arithmetic, returning a new `Expression`.
* **`approximation`** - Approximates the expression as an `Option[eager.Real]` value, but only if the expression is not exact.
  An exact expression can be approximated by passing the parameter `force=true` into this method.
* **`approximate`** - Approximates the expression as an `eager.Real` value always.
* **`evaluateAsIs`** - Evaluates the expression to an `Option[Eager]` value, which will be defined providing that the
  expression is exact (i.e., it can be evaluated in the natural context of the expression).
* **`evaluate(Context)`** - Evaluates the expression to an `Option[Eager]` value, in the given context.

There is additionally, an implicit conversion from `Expression` to `Eager`, provided that you have used the following
import, for example:

```scala
import Expression._

val expression = ∅ + 6 :* Literal(RationalNumber(2, 3)) :+ One
val eager: Eager = expression // yields 5
```

The best way to define expressions (or the eager values) is to use the LaTeX-like syntax which you can invoke
using one of the following interpolators (defined in `com.phasmidsoftware.number.expression.parse.ExpressionParser`):

* **`puremath`** - Parses an infix expression resulting in an `Expression` but without any simplification.
* **`lazymath`** - Equivalent to `puremath` but with simplification.
* **`mathOpt`** - Parses, simplifies, and evaluates an expression, returning an `Option[Eager]` rather than an
  `Expression`.
* **`math`** - Parses, simplifies, and evaluates an expression (same as `mathOpt`), but returns an `Eager` rather than
  an `Option[Eager]`. Note that an exception may be thrown if the expression given cannot be parsed.

The following examples illustrate the use of the `math` interpolator:

```scala
val theAnswer: Eager = math"6*(3+4)"
val seven: Eager = math"""\frac{42}{6}"""
val rootTwo: Eager = math"""\sqrt{2}"""
val rootTwoAlt: Eager = math"√2"
val pi: Eager = math"""\pi"""
val twoPi: Eager = math"""2\pi"""
```

You just need to import the interpolators as follows:

```scala
import com.phasmidsoftware.number.expression.parse.ExpressionParser.*
```

Another way to define expressions is to use the empty expression symbol `∅`.
For example:

```scala
val theAnswer0: Expression = ∅ + 42 // Defines an expression which will evaluate to 42
val theAnswer1: Expression = ∅ * 42 // Also defines an expression which will evaluate to 42
val theAnswer2: Expression = ∅ + 𝛑 + 42 - 𝛑 // Also defines an expression which will evaluate to 42 (exactly)
```

The empty expression ∅ evaluates to the identity for either additive or multiplicative operations.

### Cell references

A formula may refer to a value defined outside it, such as a spreadsheet cell: `A2`, or `Sheet2!A2` with a sheet
(in LaTeX, `\mathrm{A2}`).
The library does not know what a reference refers to.
Whoever parses the formula supplies a `CellReference.Resolver`, a function from a `CellReference` to an
`Option[Valuable]`, and the formula asks it for the value when it is evaluated.
The value may be eager, or lazy, such as the formula in another cell.

```scala
val cells: CellReference.Resolver = r => Map("A1" -> WholeNumber(2), "B2" -> WholeNumber(5)).get(r.render)
val formula: Expression = new PlainParser(cells)("A1 * B2 + 1").get
formula.references  // Set(A1, B2)
formula.materialize // 11
```

A reference is kept when a formula is simplified: its value is used only when the formula is evaluated.
`references` lists the references in a formula without evaluating anything, so a spreadsheet can tell which cells
depend on which.
Where a reference has no value, `materialize` fails with a message that names it.
An `Expression` computes its value once, so to recalculate, parse the formula again.
The library does not detect a circular reference: a resolver that can meet one must keep track of what it is
resolving and answer `None`.

## Core Module

**Note**: This section describes the legacy `core` module (as of version 1.2.11). New code should use the `algebra` module (see above). The `core` module is being gradually superseded as we migrate to a cleaner type hierarchy based on mathematical structures.

The core module provides the original implementation of fuzzy, lazy numbers with the following features:
* Exact arithmetic using Value types (Int, Rational, or Double)
* Representation-based domains for different numeric types
* Expression-based lazy evaluation
* Comprehensive fuzzy number support with error tracking

There is no such thing as accidental loss of precision (at least, provided that code follows the recommendations).
For example, if you write:

```scala
val x = 1 / 2
```

your _x_ will be an _Int_ of value 0, because of the way Java-style operators work (in this case, integer division).

However, if you write the idiomatically correct form:

```scala
import com.phasmidsoftware.number.core.Number.NumberOps
val x = 1 :/ 2
```

then _x_ will be a _Number_ with value __exactly__ one half.

Even better is to use the lazy expression mechanism:

```scala
val half: Expression = One / 2
half.materialize
```

You probably want to see some code: so go to the _worksheets_ package and take a look, starting with
NumberWorksheet.sc, Foucault.sc, Newton.sc, and so on.

### Introduction
There are three articles on Medium regarding this library.
They are [Number (part 1)](https://medium.com/codex/number-part-1-c98313903714),
[Number (part 2)](https://scala-prof.medium.com/number-part-2-7925400624d5), and
[Fuzzy, lazy, functional numeric computing in Scala](https://medium.com/codex/fuzzy-lazy-functional-numeric-computing-in-scala-4b47588d310f)

The _Number_ project provides mathematical utilities where error bounds are tracked (and not forgotten).
All functions handle the transformation or convolution of error bounds appropriately.
When the error bound is sufficiently large compared to a number, that number is considered to be zero (see **Comparison**).
This implies that, when comparing numbers, any significant overlap of their error bounds will result in them testing
as equal (according to the _compare_ function, but not the _equals_ function).

The values of Numbers are represented internally as either _Int_, _Rational_, or _Double_.
_Rational_ is simply a case class with _BigInt_ elements for the numerator and denominator.
It is, of course, perfectly possible to use the _Rational_ classes directly,
without using the _Number_ (or _Expression_) classes.

There are four domains of values, each identified by a domain or representation (see _Representation_ below).
These allow the exact representation of roots, logarithmic numbers, radians, and pure numbers.

#### Operators

The most important operators are those defined in _Expression.ExpressionOps_.
That's because you should normally be using the (lazy) expressions mechanism for arithmetic expressions.
These are the usual operators, except that the power operator is ∧ (not ^ or **).

### Java API
In addition to the Scala API, version 1.0.14 introduces a Java API where it is harder to invoke the
Scala classes directly from Java.
These situations involve classes which have similar names (or have no Java equivalent).

Here are the current API specifications:

#### RationalJ:

    def bigDecimalToRational(x: java.math.BigDecimal): Rational
    def rationalToBigDecimal(r: Rational): java.math.BigDecimal
    def bigIntegerToRational(x: BigInteger): Rational
    def rationalToBigInteger(r: Rational): BigInteger
    def longToRational(l: java.lang.Long): Rational
    def rationalToLong(r: Rational): java.lang.Long
    def doubleToRational(x: java.lang.Double): Rational
    def rationalToDouble(r: Rational): java.lang.Double
    def stringToRational(s: String): Rational

#### NumberJ

    def bigDecimalToNumber(x: java.math.BigDecimal): Number
    def numberToBigDecimal(x: Number): java.math.BigDecimal
    def bigIntegerToNumber(x: BigInteger): Number
    def numberToBigInteger(x: Number): BigInteger
    def longToNumber(l: java.lang.Long): Number
    def numberToLong(x: Number): java.lang.Long
    def doubleToNumber(x: java.lang.Double): Number
    def stringToNumber(s: String): Number

#### ExpressionJ

    def add(x: Expression, y: Expression): Expression
    def multiply(x: Expression, y: Expression): Expression

## Top Module

The `top` module is where `Quantity` is defined for representing a `Valuable`/`PhysicalUnit` pair.
Additionally, various physical constants are defined for convenience.

It also contains high-level example code and practical demonstrations of the Number library.
Perhaps most importantly, it houses the worksheets (listed below) and also Specification (unit tests) for high-level constructs.

### Contents

This module includes:

- **Worksheets** - Interactive Scala worksheets demonstrating library features:
    - `Introduction.sc` - Introduction to the library.
    - `ExpressionWorksheet.sc` - Working with expressions
    - `NumberWorksheet.sc` - Basic number operations and type conversions
    - `RationalWorksheet.sc` - Basics of rational numbers
    - `Foucault.sc` - Physics calculations (Foucault pendulum)
    - `Newton.sc` - Numerical approximation methods
    - `TaylorSeries.sc` - A Taylor series for sine, and how its sum compares with the function
    - `RealWorksheet.sc` - Working with fuzzy/uncertain numbers
    - `ContinuedFractions.sc` - Continued fraction demonstrations
    - `Complex.sc` - Complex number examples
    - `Algebraic.sc` - Algebraic number examples (from the `core` package)
    - and others (to be added here).

    - `Flog template.sc` - Template for how to use functional logging

See the worksheets for hands-on examples of the library in action.

Every worksheet is compiled by the build (the `worksheets` module), so one that stops compiling
fails CI rather than waiting to be opened. That checks that a worksheet still *builds*, not that
it still gives the right answer; for that, a worksheet needs a mirror spec in `top/src/test`,
as seven of them have. See `worksheets/README.md`.

For version history and migration notes, see the [HISTORY](docs/HISTORY.md).

## Configuration

Every setting of the library has its default in core's `reference.conf`, which says what each one does.
Override any of them in your own `application.conf`, or with a system property such as
`-Dnumber.render.strict-gum=true`. Each is read once, when first needed.

| Setting | Default | What it decides |
|---|---|---|
| `number.render.strict-gum` | `false` | State every fuzz, GUM-style, rather than mark it with an asterisk |
| `number.render.rational-style` | `auto` | `auto` writes a terminating decimal, else a short `n/d`, else as `decimal`; `decimal` writes a rational as a decimal where it can; `fraction` always as `n/d` |
| `number.render.fraction-width` | `10` | The widest `n/d` that `auto` writes in place of a repeating decimal |
| `number.render.longest-period` | `10` | The longest repeating group written as a repeating decimal; longer is `n/d` |
| `number.render.vulgar-fractions` | `true` | Write ½, ⅓, ¾ and the other glyphs; `false` avoids them |
| `number.render.scientific-at-least` | `10000` | Magnitudes at least this are written in scientific notation |
| `number.render.scientific-below` | `0.001` | Magnitudes below this (but not zero) are written in scientific notation |
| `number.render.stated-digits` | `2` | Significant digits of a stated uncertainty, "(13)" |
| `number.render.percentage-above` | `0.0001` | A relative fuzz wider than this is written as a percentage |
| `number.render.continued-fraction-terms` | `5` | Terms a continued fraction's toString shows |
| `number.fuzzy.comparison-confidence` | `0.317` | How sure a fuzzy comparison must be: a tail probability, so smaller is looser |
| `number.fuzzy.negligible-ratio` | `10` | Combining two fuzzes, one more than this many times the other leaves the other out |
| `number.fuzzy.negligible-ratio-linear` | `200` | The same for two Boxes, whose half-widths add, so the smaller matters longer |
| `number.rational.tolerance` | `1E-14` | How close the Rational made from a Double must be |
| `number.rational.max-denominator` | `1000000000` | The largest denominator of that Rational |
| `number.parse.exact-decimal-places` | `14` | A parsed decimal with up to this many places is exact |
| `number.parse.exact-trailing-zeros` | `2` | Trailing zeros that mark a longer decimal as exact; 0 turns the marker off |
| `number.logging.expression-matchers` | `off` | Trace the expression matchers: `off`, `info` or `debug` |
| `number.logging.core-parsers` | `off` | Trace core's parsers: `off`, `info` or `debug` |

## Logging

The library logs through SLF4J and writes nothing to the console, so your own backend configuration
(a `logback.xml`, for example) decides where its messages go and which levels appear. It publishes no
backend of its own. Two tracers, off by default, are switched on in your `application.conf`, each with
`off`, `info` or `debug`:

```
number.logging.expression-matchers = debug   # the matchers that simplify an Expression
number.logging.core-parsers = info           # the parsers that read numbers and rationals
```

Before 1.14.0 the first was `number.expression.match-log-level`, which 1.15.0 no longer reads. The defaults, with every other setting of the library, are in core's `reference.conf`.

## Testing
See [Testing Conventions](docs/testing/TESTING_CONVENTIONS.md) for comprehensive testing guidelines.

Quick reference: [Testing Quick Reference](docs/testing/TESTING_QUICK_REFERENCE.md)
