# Migration and Version History

## Versions
* Version 1.16.1 (in progress; a patch release, binary-compatible with 1.16.0). MiMa checks it against 1.16.0 with no filters. So far:
  - **Sequences in the plain grammar** (#1101). A formula can hold a lazy, possibly infinite sequence of exact rationals: `primes`, `fibonacci` (from F(1)), and `convergents(x)`, where x is an exact rational or a value whose continued fraction Number knows (𝛗, e, 𝛑, √2, √3, √19). `term(s, n)` is the nth term from 1, `sum(s, n)` the sum of the first n, `take(s, n)` the first n as a sequence, `bound(s, n)` the error bound of the nth convergent, and `convergent(x, n)` is `term(convergents(x), n)`. So `term(primes, 10)` is 29, `convergent(pi, 4)` is 355/113 and `bound(convergents(pi), 4)` is 1/3740526. Either argument may be a cell reference, which the formula keeps in its `references`: `term(A1, B1)`, with A1 holding `primes`, is looked up when it is evaluated. A sequence renders as its formula, which reads back; `Sequence.of` gives its terms, and `Sequence.render(width)` as many as fit, as "2, 3, 5, 7, …". It does not materialize, since it has no single value. The convergents of another quadratic irrational, such as √7, or of a cell's value, are #1108. Not a binary break: `MathAlgebra` gains `sequence`, `convergents` and `sequenceFunction`, each defaulting to `invalid`, and `expression.expr` gains `Sequence`, `SequenceExpression` and `SequenceFunction`.
  - **A written box tolerance renders as written** (#1109). **Rendered strings change.** A Box whose tolerance was written, and which an asterisk cannot state exactly, is stated as written, where #874 marked it with a wider asterisk: `9.810[12]` renders `9.810[12]`, where it was `9.8*`, which reads back as ±0.05; `9.81[1]` and `9.80665[35]` render as written, where they were `9.8*` and `9.807*`. An asterisk still renders a tolerance it states exactly (`9.810[5]` is `9.81*`), and a computed Box, which has no written tolerance, is still marked. `render(width)` shows the written form where it fits and the asterisk where it does not.
* Version 1.16.0 (no package cycle, exact complex arithmetic, formulas with units, parse errors that say where): a minor release that breaks binary compatibility with 1.15.6 deliberately. MiMa checks it against 1.15.6, with each break filtered under a heading naming its issue (152 filters: #1026, #1027, #1089, #1018, #1088). **In brief:**
  - **No package cycle:** algebra.core no longer names an eager type, and expression.algebraic no longer depends on expression.expr (#1026, #1027). Code that imports `Approximate` or the `Can` traits from `algebra.core` imports them from `algebra.eager`.
  - **More is exact:** arithmetic into the complex plane (`ExactComplex`: i·√3 is i√3, 1/(1 + i) is ½ - ½i, #1089), every negation of a quadratic value (#1018), a stated fuzz (0.005 is 1/200, #1088), and a quadratic value plus a rational with a fuzzy base (#521).
  - **Formulas with units:** `QuantityFormulaParser` evaluates `9.810(5) m/s² * (16.50(5) s / (2*pi))^2` to 67.65(41) m (#1074).
  - **What render writes, the parsers read:** `Eager.parse` reads `67.65±0.61%` (#201); a formula reads `9.810[5]` (#1092) and `(123 + 55√5)/2` (#1085).
  - **Parse errors say what is wrong, and where,** with a caret under the fault (#1087).
  - **Results that change:**
    - A quadratic value renders over one denominator: 𝛗¹⁰ is `(123 + 55√5)/2`, where it was `(61.5 + √3781.25)`; 1/𝛗 is `(-1 + √5)/2`, where it was `(-½ + √1.25)` (#1085).
    - An exact imaginary value is an `ExactComplex`: √-3 materializes as i√3, where it stayed an `InversePower` (#1089).
    - A stated percentage renders as written: `67.65±1.234%`, where it was `67.65±1.2%` (#1088).
    - A logarithm to a base of 1, 0 or below fails with "a logarithm to base 1 is undefined", where it was NaN (#443).
    - An angle in degrees stays in degrees when normalized: 450° is 90°, where it was ½𝛑 (#529).
    - A parse error's message is the formula with a caret line, where it named the last alternative tried and gave an offset (#1087).

    Every issue closed in 1.16.0, with a line on its fix, is listed in [the 1.16.0 release notes](releaseNotes/1_16_0.md).

  What changes for code written against 1.15.6, by issue:
  - **algebra.core no longer names an eager type** (#1026), which removes the package cycle {algebra.core, algebra.eager}. For code written against 1.15.6:
    - `Approximate`, `Can`, `CanAdd`, `CanNegate`, `CanAddAndSubtract`, `CanMultiply`, `CanMultiplyAndDivide`, `Scalable`, `CanPower` and `DyadicOps` moved from `algebra.core` to `algebra.eager`: import them from there. Their members are unchanged.
    - `Valuable.materialize` gives a `Valuable`. `Eager` and `Expression` narrow it to `Eager`, so code that holds either is unchanged; for a value known only as a `Valuable`, such as `Quantity.value`, use `Eager.materialize(v)`.
    - `maybeStructure` and `asNumber` are members of `Eager`, not of `Valuable`. `Valuable.valuableToMaybeField` and the extractor `case Valuable(field)` are `Eager.valuableToMaybeField` and `case Eager(field)`.
    - `Lazy.unit` takes a `Valuable`; `Context.qualifyingEagerValue` takes and gives an `Option[V]` for any `Valuable` `V`.
    - Values do not change. `render(width)` is unchanged for every eager value and every `Expression`; `Renderable`'s own default, for any other `Renderable`, shows `render` where it fits.
  - **No package cycle remains** (#1027): `expression.algebraic` no longer depends on `expression.expr`. An `Equation` is a `Branched[Solution]`: `branched(i)` gives the solution itself, where it gave a `Literal` of it, so wrap it in `Literal(...)` where an `Expression` is wanted. The equations throw `AlgebraException`, where they threw `ExpressionException`.
  - **Arithmetic into the complex plane stays exact** (#1089). `algebra.eager.Complex` is a trait, with two kinds:
    - `FuzzyComplex` is the case class that was `Complex`: it wraps core's `Complex`. `Complex(c)` and `case Complex(c)` still construct and match it; write `FuzzyComplex(c)` where the case class's own `apply(c)(name)` or `copy` was used.
    - `ExactComplex(real, imaginary)` holds exact real parts in a quadratic field ℚ(√p): rationals, square roots and real quadratic values. Its sums, products, quotients, negation and whole powers are exact, so i·√3 is i√3, 2·√-3 is 2i√3 and 1/(1 + i) is ½ - ½i, where they were 1.732…i and the like. Parts in two different fields, such as i√2 + i√3, fall back to core's arithmetic.
    - An exact imaginary value normalizes to an `ExactComplex`: √-3 materializes as i√3, and 1 + √-3 as (1+i√3), where they stayed an `InversePower` and a `QuadraticSolution`. Each renders as the plain grammar reads it.
  - **A quadratic value's base is a `Scalar`** (#1018). `QuadraticSolution.base`, and the base taken by its constructor, its `apply` and `Algebraic.apply`, are typed `Scalar`, where they were any `Structure`; the library never built one with another kind. A base such as √2 no longer compiles, and `negate` is exact in every case: 1.15.1 to 1.15.6 negated a surd base through its approximation (#1011). `Scalar` is `Negatable[Scalar]`, so `negate` on a `Scalar` (an `Angle`, a `WholeNumber`, a `RationalNumber`) is typed `Scalar`, where it was `Structure`.
  - **A stated fuzz is held exactly** (#1088). `AbsoluteFuzz` and `RelativeFuzz` have a third field, `stated: Option[Rational]`, defaulting to `None`: the fuzz exactly as written, 0.005 as 1/200 and 0.61% as 61/10000. The parsers and `halfLastPlace` set it, rendering uses it in place of the `Double`, and every computed fuzz drops it. It takes no part in equality, hashing or `toString`, and the extractors still match two fields, so `AbsoluteFuzz(m, shape)` builds and matches as before. What changes: a stated percentage renders as written, so `67.65±1.234%` is `67.65±1.234%`, where it was `67.65±1.2%`, which read back as a narrower interval; and render(10) of it is `7.*E+01`, where `67.65±1.2%` fitted by understating it. Holding every fuzz as a `Rational` is #1102.
  - **Two exact operations are done in algebra, not through core's number model** (#521). `QuadraticSolution.add(Rational)` adds to the base with algebra's arithmetic, where it went through core's `Field`, `Value` and `Operations`; a `Real` base now keeps its fuzz, which that path dropped. `Angle.normalize` reduces a multiple of 𝛑 with `Modulo.normalize` on the `Rational`, where it wrapped it in a core `Value` for `Radian.modulate`; the results are the same.
  - **A logarithm to a base of 1, 0 or below fails, saying why** (#443). `log(8, 1)`, `log(8, 0)` and `log(8, -2)` simplify to a `Noop` whose message is "a logarithm to base 1 is undefined", as ∞ − ∞ does since #1071, where they materialized to NaN. A base that holds a cell reference is judged once its value is substituted. Core's `FuzzyNumber.log` still gives NaN, as its scaladoc promises (#935).
  - **A quadratic value renders as whole numbers over one denominator** (#1085). 𝛗¹⁰ is `(123 + 55√5)/2`, where it was `(61.5 + √3781.25)`; 1/𝛗 is `(-1 + √5)/2`, where it was `(-½ + √1.25)`; 1 + 2√2 is `(1 + 2√2)`, where it was `(1 + √8)`. The radicand is square-free. The plain grammar reads each form back. A zero base (`-√¾`), a fuzzy part and an imaginary value render as before.
  - **A parse error says what is wrong, and where** (#1087). The message of a `PlainParserException`, of the LaTeX parser's `Noop` and of a `QuantityFormulaException` is the formula with a caret under the fault and the fault in the user's terms: `7.` is "expected a digit after the decimal point", `7 * E+01` and `7*E+01` are both "unknown name E", `(1 + 2` is "the formula ends too soon: expected )". Until 1.16.0 it named the last alternative the grammar tried (`'^' expected`) and gave an offset. The caret's column counts characters, so a 𝛑 before it is one. `PlainGrammar.diagnose` and `LaTeXGrammar.diagnose` give the same `Diagnosis` (problem, column, display) to a caller that shows it its own way.
  - **A normalized angle in degrees stays in degrees** (#529). `Angle.normalize` keeps the `degrees` flag, so 450° normalizes to 90°, where it gave ½𝛑, and 540° to 180°, where it gave 𝛑. A radian result is still the named instance (`Angle.pi`, `piBy2`, `negPiBy2`). Equality includes the flag, as it always has, so a degree angle that normalizes to 𝛑 is no longer `==` to `Angle.pi`; `eqv` and `compareExact` still say they are the same angle.

  New, and breaking nothing:
  - **Formulas with units** (#1074). `top.QuantityFormulaParser` reads a plain-grammar formula whose numerals may carry units and evaluates it to a `Quantity`: `9.810(5) m/s² * (16.50(5) s / (2*pi))^2` is a length, 67.65(41) m. It is built on `algebra.grammar.QuantityGrammar`, which takes a `QuantityAlgebra`. The rules:
    - Units follow a numeral, with or without a space, and end at a word boundary: `9.81m` and `3 A` are quantities, `3 A1` is not amperes. Units contain no space, so in `16.50 s / (2*pi)` the `/` divides.
    - A sum is in the unit that both operands reach with a conversion factor that has an exact decimal, and otherwise, or where both do, in the left operand's. It is judged by the factor, not the value, so the unit never depends on the numbers: `1 in + 1 mm` is 26.4 mm (25.4 one way, 5/127 the other), `2 h + 30 min` is 150 min, `2 m + 30 cm` is 2.3 m and `30 cm + 2 m` is 230 cm. Quantities of different dimensions do not add.
    - Products, quotients, square roots and exact rational powers combine the units; a product whose conversion factor is 1 is written in base units, so (m/s²)·s² is m. A product with another factor, such as km/h·h, keeps its composite unit.
    - Exponents, and the arguments of sin, cos, ln, exp, sinh and cosh, must be dimensionless. A formula with no units is a dimensionless `Quantity`, and a cell reference takes the unit of what it resolves to.
    - `Unit.power(r)` is new: a unit raised to a rational power.
  - **A Box in bracket form in a formula** (#1092). The plain grammar reads `9.810[5]` as core does, as 9.810 with a Box of half-width 0.005, and `9.810[5]E+02`. As with the round bracket, only after a decimal point: `68[1]` is a parse error.
  - **Core's number parser reads a stated tolerance** (#201). `Eager.parse`, `Eager(String)` and `FuzzyNumber.parse` read `9.81±0.005` and `67.65±0.61%` as a Box, with the tolerance held exactly, as the plain grammar does since #1072. So a value that renders as a percentage reads back; it failed at the ±.
  - **The real and imaginary parts of a core `Complex`** (#311). `Complex.realPart` and `imaginaryPart` give them in either form. `BaseComplex.real` and `imag` are unchanged: they are the coordinates, so for a `ComplexPolar` they are the modulus and the argument.
* Version 1.15.6 (exact products of roots, fuzzy numbers that read back): a patch release, binary-compatible with 1.15.5. MiMa checks it against 1.15.5 with no filters. **In brief:**
  - **More is exact:** a product of square roots (`sqrt(2)*sqrt(3)` is `√6`, #1068), powers of 𝛗 (`𝛗^3` is `(2 + √5)`, and Binet's formula for the tenth Fibonacci number is 55, #1069), sin and cos of multiples of 𝛑/6 (`sin(pi/6)` is ½, #1070), a rational plus a square root (`1 + sqrt(3)`), and the reciprocal of a quadratic value, through a cell reference too (`1/B22` with B22 = 𝛗 is `(-½ + √1.25)`, #1091).
  - **Infinity:** `-1/0` is -∞, and ∞ - ∞ fails saying it is undefined (#1071).
  - **What render writes, the plain grammar reads:** `9.81*`, `9.81±0.005`, `67.65±0.61%` (#1072), the repeating decimal `3.<142857>` (#1079), and `i`, `2i`, `(1+2i)` (#1080).
  - **Fuzzy numbers render as they were written:** `9.810(5)` renders as `9.810(5)`, not `9.8100(50)`: a standard uncertainty is stated in the fewest digits that state it exactly, else two (#1082). A Gaussian is always stated in brackets, never as ±, since ± now reads as a bound (#1081).
  - **render(width) shortens less:** a Gaussian that doesn't fit is stated in brackets to fewer places before it is starred (#1073); an exact rational is written as its exact decimal (#1079); a value with no decimal form, such as `i` or `(1+2i)`, is shown as it renders, and without its outer parentheses where that is what fits (#1080).
  - **Results that change:**
    - Exact where they were approximations: `sqrt(2)*sqrt(3)` is `√6` and `sqrt(2)*sqrt(8)` is 4; `𝛗^3` is `(2 + √5)` and `𝛗^10` is `(61.5 + √3781.25)`; `(𝛗^10 - 𝛙^10)/sqrt(5)` is 55, where it was `55.000000000000000(17)`; `sin(pi/6)` and `cos(pi/3)` are ½, `sin(pi/3)` and `cos(pi/6)` are `√¾`; `1 + sqrt(3)` materializes to the exact `(1 + √3)`; `1/B22`, `2/B22` and `1/(1+B22)` with B22 = 𝛗 are exact, as the written-out formulas were (#1068–#1070, #1091).
    - Because the old ones were wrong: `-1/0` is -∞, not ∞. `1/0 - 1/0` fails with "∞ − ∞ is undefined", where it failed with "logic error" (#1071).
    - Rendering of complex values: `i1`, `i-3` and `(1+i1)` are `i`, `-i3` and `(1+i)` in core (#1032). In algebra, `i` is `i` where it was `√-1`; `2i` and `-2i` are `2i` and `-2i` where they were `2e∧i½𝛑`; `1+2i` is `(1+2i)` where it was `(1+i2)`; `sqrt(-4)` is `2i` and `i/2` is `½i` (#1080). `C"i"`, `C"1+i"`, `C"-i"` and `C"2i"` parse, as 0 + i, 1 + i, -i and 0 + 2i (#1032).
    - Rendering of fuzzy values: a Gaussian uncertainty is stated in the fewest digits that state it exactly, else two, where 1.15.0 to 1.15.5 always used two. `9.810(5)` renders as `9.810(5)`, `1.00(5)` as `1.00(5)`, `√2.0(1)` as `√2.0(1)`; `1.2345(67)` is unchanged. A Gaussian with a relative uncertainty above 0.01% is stated in brackets: the Foucault pendulum, 67.65…±0.61%, renders as `67.65(41)`, where it wrote every digit and `±0.61%`. A Box or Trapezoid keeps its percentage (#1081, #1082). The setting stated-digits is now a maximum.
    - The plain grammar: an asterisk after a decimal point is a mark of fuzz where it ends the operand or comes before a capital E (`9.81*`, `7.*E+01`); everywhere else it is a product, as before. `9.81±0.005` and `67.65±0.61%` read as a Box; `68(1)` and `2(3)` are still products. `3.<142857>` reads as 22/7 (#1072, #1079).
    - render(width): 9.810(5) in 8 is `9.810(5)`, where it was `9.8*`; the pendulum in 7 to 20 is `67.7(4)` or `67.65(41)`, where it was `7.*E+01`; 22/7 in 20 is `3.<142857>`, where it was `3.142857142857143≈`; `i` in 20 is `i` and `1+2i` in 5 is `1+2i`, where they were hash signs (#1073, #1079, #1080).
    - A quadratic value with a zero base renders without the 0 (`-√5`, where it was `(0 - √5)`), and LaTeX writes a composite with a quadratic value as its formula: `𝛗^2` is `\varphi^{2}` (#1069).
    - An exact quadratic value compares approximately (`~=`) with a Real; before, that comparison was always false (#1069).

    Every issue closed in 1.15.6, with a line on its fix, is listed in [the 1.15.6 release notes](releaseNotes/1_15_6.md).

  - **Products and powers of quadratic values** (#1068, #1069). Two square roots multiply exactly when their product is a root (`√2·√3`) or rational (`√2·√8`). A product of quadratic values whose surds are rational multiples of one another is exact (`QuadraticSolution.surdRatio`), which makes every power of 𝛗 exact. Sum's quadratic fallback, which made a rational plus a root exact only in a sum with a cell reference (#1053), now applies to every sum: expression does not branch on whether a value is a reference.
  - **The reciprocal of a quadratic value** (#1091). `QuadraticSolution.reciprocal` is the conjugate over the norm, (b − n√p)/(b² − p), and `Reciprocal.applyExact` uses it. Written out, 1/𝛗 was exact only by a rule on the named constant.
  - **Reading fuzzy numbers** (#1072). `Numeral` reads the mark and a ± tolerance, absolute or relative, and `PlainGrammar.number` builds the `Real`. ± states an interval, so it is a Box whose half-width is the tolerance (GUM §7.2.2).
  - **Stating an uncertainty** (#1081, #1082). `Fuzziness.statedUncertainty` gives the digits, and `embed`, `Real.renderToStatedPrecision` and render(width) use it. The PDG rule was considered and dropped: it renders a given 1.2345(67) as 1.235(7), which does not read back as the same value.
* Version 1.15.5 (exact roots and angles, references that combine): a patch release, binary-compatible with 1.15.4. MiMa checks it against 1.15.4 with no filters. **In brief:**
  - **Two wrong answers fixed:** `sqrt(9)*2` was 8, and `-1/2*sqrt(3)` was the positive `√¾` (#1063).
  - **More products and quotients are exact:** a whole number times a square root (`2*sqrt(3)` is `√12`, #1060) or an angle (`2*pi` is the angle 2𝛑, #1061), and a quotient of two angles (`pi/(2*pi)` is ½, #1064). `pi/pi` is 1, not the zero angle (#1062).
  - **An angle renders the turns it holds:** `2*pi` and `pi+pi` render as `2𝛑`, not `0𝛑` (#1061).
  - **References with the same value combine:** with A5 = A6 = e, `A5 - A6` is 0 and `A5 / A6` is 1 (#1059).
  - **Results that change:**
    - Because the old ones were wrong: `sqrt(9)*2`, and a reference to an unnormalized √9 times 2, are 6, not 8. `-1/2*sqrt(3)` and `sqrt(3)*(-1/2)` are about -0.866, approximated, not the exact positive √¾. `pi/pi`, `(pi/2)/(pi/2)` and `(2*pi)/(2*pi)` are 1, not `0𝛑` (#1062, #1063).
    - Exact where they were approximations: `2*sqrt(3)`, `sqrt(3)*2` and `sqrt(3)+sqrt(3)` are `√12`; `2*pi` and `3*pi` are the angles 2𝛑 and 3𝛑, as `pi*2` and `pi*3` were; `pi/(2*pi)` is ½, `pi/(pi/2)` is 2 and `(pi/3)/(pi/2)` is ⅔; `2*sqrt(9)` is the whole number 6, where it was a `Real` (#1060, #1061, #1064).
    - Rendering: an `Angle` renders, and `show`s, the representative it holds, not the point it reduces to in (-𝛑, 𝛑]. `Angle(2)` renders as `2𝛑` where it was `0𝛑`; `pi*7/2` as `3.5𝛑` where it was `-½𝛑`; `pi*(-1)` as `-𝛑` where it was `𝛑`. `pi - pi` is still `0𝛑`. Equality on the circle (`eqv`, `Eq`) is unchanged, so two angles it calls equal can now render differently (#1061).
    - Simplification: `1·𝛑·2·(-1)` simplifies to the angle -2𝛑, where it was the product of -2 and 𝛑 (#1061).
    - With cell references: where every reference resolves, a formula materializes as its written-out form would. With A5 = A6 = e, `A5 - A6` is 0, `A5 / A6` is 1 and `A5 - A6 + 1` is 1, where they were approximations. The formula and its simplified form keep their references (#1059).

    Every issue closed in 1.15.5, with a line on its fix, is listed in [the 1.15.5 release notes](releaseNotes/1_15_5.md).

  - **A root times a rational** (#1060, #1063). `Product.matchExact` matched a root times a number with `InversePower.doScale`, which raises its argument to the root of its own radicand rather than multiplying, and a root times a `RationalNumber` with `InversePower * r`, which puts r^n under the root and so loses the sign of a negative r. A root times a whole number or a rational is now exact as the scaled root, normalized, when both are non-negative. A negative multiplier is left to approximation, since `QuadraticSolution(0, √12, -1)` has no `toField`, and a negative radicand, such as i, still goes to the complex path.
  - **A whole number times an angle** (#1061). A `WholeNumber` is matched against a `Scalable` in either order, keeping only an exact result.
  - **Rendering an `Angle`** (#1061). `render` and `show` begin from the stored number, not `normalize.number`, and write a coefficient of -1 as -. The class scaladoc now lists what sees the representative (`==`, `hashCode`, arithmetic, `render`, `show`, `compare(Functional)`) and what sees the point (`eqv`, `Eq`, `===`, `compareExact`, `signum`, trigonometry, `ComplexPolar`). The same account for every type is #1067.
  - **`pi / pi`** (#1062). The angle case of `complementaryTermsEliminatorBiFunction` applies only to a sum; a complementary product gets `Product`'s identity, 1.
  - **A quotient of two angles** (#1064). `ExpressionMatchers.angleQuotient` recognizes an angle and the reciprocal of an angle by their values, so `2·𝛑`, a literal 2𝛑 and `𝛑 + 𝛑` all qualify, and gives their quotient as a rational. It applies to a product of two terms and to any such pair in a product aggregate. A number over an angle, and an angle over a number, are unchanged.
  - **References with the same value** (#1059). Where every reference in a formula resolves, `materialize` substitutes the values into a copy (`External.substitute`), simplifies the copy and evaluates it, then falls back to the formula as it was evaluated before. Nothing is substituted when a reference does not resolve: in a copy, `A1 * B2` with A1 = 0 would simplify to 0, dropping the unresolved B2. #1053's fallback in `Sum.evaluate` is still what makes `1 + A4` exact, since a substituted root is a literal, which does not simplify as a parsed `sqrt(3)` does.
* Version 1.15.4 (cell references, continued): a patch release, binary-compatible with 1.15.3. MiMa checks it against 1.15.3 with no filters. **In brief:**
  - **Formulas with references simplify as written-out formulas do:** `(A4+1)·(A4-1)` is `A4² - 1`, and is exactly 2 for A4 = √3 (#1047). `1 + A4` is the exact `1 + √3`, as `1 + sqrt(3)` is (#1053).
  - **A reference's value stays out of simplification:** no identity rule, literal folding or cancellation uses it, so `A1 + B2` with A1 = 0 stays `A1 + B2` rather than becoming B2 (#1049, #1051).
  - **`External` reports its value:** `isExact`, `isZero`, `isUnity`, `maybeRep` and `maybeDouble` describe the value the reference has now, as a composite's do (#1051).
  - **Results that change**, all for formulas with cell references unless noted:
    - Identity rules are no longer applied by a reference's value. With A1 = 0, `A1 + B2` stays `A1 + B2`; in 1.15.3 it became `B2`, and A1 dropped out of the simplified formula's references. Likewise `A1 * B2` and `B2 ^ A1` with A1 = 1. The values are unchanged (#1051).
    - `A1 + 1 + 2` with A1 = 2 simplifies to a formula that still refers to A1, not to 5; it materializes to 5 as before (#1049).
    - `External.isExact`, `isZero` and `isUnity` were always false. They now describe the resolved value, and are false for an unresolved reference (#1051).
    - `(1+A4)*(A4-1)`, `-1 + A4^2`, `1 + A4` and similar sums with A4 = √3 are now exact, where they were approximations (#1047, #1053).
    - Without references, no materialized value changes. One simplified form does: a sum containing a product with a repeated fuzzy factor now simplifies its terms. `t·t + 1`, with t fuzzy, simplifies to `3.*`, the value it already materialized to, where 1.15.3 left `1 + 2.25±13.3%` (#1047).

    Every issue closed in 1.15.4, with a line on its fix, is listed in [the 1.15.4 release notes](releaseNotes/1_15_4.md).

  - **(x + 1)·(x - 1) with a reference** (#1047). Four causes, each fixed:
    - The flag that keeps a product with a repeated fuzzy factor (#971) from simplifying its operands propagated to every ancestor. Only the hyperbolic cases now propagate (`CompositeExpression.staysIntact`).
    - x · -1 is recognized as the negation of x (`ExpressionMatchers.negationOf`).
    - Complementary terms with references are paired by structure, not sorted by value.
    - `Power` evaluates its base in `AnyContext`, since the context is for the power: `-1 + A4^2` is exact.
  - **Literal folding** (#1049). `literalsCombiner` no longer counts a resolved reference as a literal.
  - **`External`'s properties and the rules that read them** (#1051). The rules that rewrite a formula on the strength of a value now check `references`: the `IsZero` and `IsUnity` extractors (x + 0, x·0, x·1, x^0, x^1, 1^x), `BiFunction.matchingIdentity`, the parity and angle rules, and `simplifyComplementary`, so `A1 - A1` is still 0 for an exact A1. An identity applied by a reference's value would mask a possible error in the other operand.
  - **A rational plus a reference to a square root** (#1053). `Sum.evaluate` falls back, for a sum with a reference, to adding a rational and a quadratic value exactly: a square root of a rational is taken as a `QuadraticSolution`, and a negation is handled by negating its operand's quadratic value. Written-out sums keep their path through simplification. `2·A4`, like `2 * sqrt(3)`, is still approximate, since an `InversePower` has no coefficient.
* Version 1.15.3 (cell references): a patch release, binary-compatible with 1.15.2. MiMa checks it against 1.15.2 with no filters. **In brief:**
  - **Cell references:** a formula may refer to a value defined outside it, such as the spreadsheet cell `A2` or `Sheet2!A2` (`\mathrm{A2}` in LaTeX), looked up through a resolver supplied by whoever parses the formula (#1037).
  - **Simplification respects them:** a reference survives simplification, its value is used only on evaluation, and rules that would change its sign or meaning are not applied to it (#1040, #1041, #1042).
  - **Results that change:** for code written against 1.15.2, only parsing. Plain text that matches a cell reference, such as `A1`, `ZZ100`, `PI1` or `Sheet2!A2`, and LaTeX such as `\mathrm{A1}`, now parse as references; in 1.15.2 they failed to parse. Formulas without references simplify and evaluate exactly as before.

    Every issue closed in 1.15.3, with a line on its fix, is listed in [the 1.15.3 release notes](releaseNotes/1_15_3.md).

  - **Cell references** (#1037). `CellReference(sheet, cell)` is in `algebra.core`, with `CellReference.Resolver`, a function from a reference to an `Option[Valuable]`. `MathAlgebra` has a new constructor, `reference`, which by default is `invalid`, so existing algebras are unaffected; the plain and LaTeX renderings write it, and both grammars read it, before the constants. In the expression module a reference is the leaf `External(reference)(resolve)`: the resolver is in a second parameter list, so equality sees only the reference. `ExpressionAlgebra`, `PlainParser` and `LaTeXParser` are now classes that take a resolver; their companion objects, which existing code uses, resolve nothing. `Expression.references` lists a formula's references without evaluating anything, and `materialize` names any reference that has no value, where it reported a logic error. An `Expression` computes its value once, so a spreadsheet parses a formula again to recalculate it, and the resolver, not the library, detects circular references.
  - **Simplification and references** (#1040, #1041, #1042). A reference's sign and value are not known until evaluation, so: a power is not distributed over a product with a reference, which kept `sqrt(A1 * 2)` from being exact and could give the wrong sign (#1040); a power of a power with a reference is not collapsed, since `(A1^2)^(1/2)` is the magnitude of A1 (#1041); and the repeated-factor rule (#971) and the product of two inexact operands no longer evaluate a reference during simplification (#1042).
* Version 1.15.2 (short fractions as fractions, a style chosen per call, failures that say why): a patch release, binary-compatible with 1.15.1. MiMa checks it against 1.15.1 with no filters. **In brief:**
  - **A short fraction renders as a fraction by default:** 22/7 is "22/7" and `\tfrac{22}{7}`, not 3.<142857>, under the new `Auto` style (#1024). A terminating decimal is still a decimal.
  - **A style chosen per call from algebra:** `renderInStyle` and `toLatexInStyle` on any `Eager` (#1024).
  - **Failures that say why:** a non-fuzzy series gives a `SeriesException`, not a `MatchError` (#1028), and Newton's method fails at a stationary point that is not a root, where it claimed success (#307).
  - **`Complex` LaTeX in LaTeX:** 1 - 2i, not "1 + i-2" (#577).
  - **The default that changes:** a rational that is not whole, whose decimal repeats and whose `n/d` is at most 10 characters, renders as `n/d`: 22/7, 1/12 and 4/3 where 1.15.1 wrote 3.<142857>, 0.08<3> and 1.<3>. Terminating decimals (3.14, 0.125) and the vulgar-fraction glyphs (⅓, ¾) are unchanged. Set `number.render.rational-style = decimal` to restore the 1.15.1 rendering exactly.
  - **Results that change, because the old ones were wrong:**
    - `Newton.solve` fails where the slope is zero and f is not, where it returned that point as the root (#307).
    - `Series.evaluateToTolerance` on non-fuzzy terms fails with a `SeriesException` explaining why, where it failed with a bare `MatchError` (#1028).
    - The LaTeX of a `Complex` is "1 - 2i", "-3i", "1 + i" and `\tfrac{1}{2} + \tfrac{1}{3}i`, where it was "1 + i-2", "i-3", "1 + i1" and "½ + i⅓" (#577).

    Every issue closed in 1.15.2, with a line on its fix, is listed in [the 1.15.2 release notes](releaseNotes/1_15_2.md).

  - **The `Auto` rational style, now the default** (#1024). For a rational that is not whole, after the vulgar-fraction glyphs: a terminating decimal where there is one; otherwise `n/d` when it is at most `number.render.fraction-width` characters, sign included (10 by default); otherwise the `Decimal` rule, a repeating decimal with a period of at most `number.render.longest-period` and `n/d` beyond it. A terminating decimal stays a decimal because an exact decimal is a `Rational` too: a parsed 3.14 is 157/50. `Rational.renderLossless` has a four-argument overload taking the width; the three-argument one is kept.
  - **`renderInStyle` and `toLatexInStyle`** (#1024), extension methods on `Eager`, take a `RationalStyle` and, optionally, the other settings. The style applies to a `RationalNumber` or a `Real` with no fuzz; a whole number, a fuzzy value, a percentage or a named value renders as `render` writes it. The settings themselves are still read from config once, and `render` caches its first result on each value, so these are the way to vary the style at run time.
  - **`SeriesException`** (#1028). Both implementations of `evaluateToTolerance` share `Series.withTail`, which adds the omitted tail to a `Fuzz[Double]` sum and gives a `Failure` of `SeriesException` for any other.
  - **`Newton.solve` at a stationary point** (#307). A zero slope used to return `Success` of the current estimate; it is now a `Failure` naming the point and the value of f there, unless f is already within the threshold, as at the double root of x².
  - **`Complex` LaTeX** (#577). Each part is rendered as LaTeX through its `Structure`, a negative imaginary part follows a minus sign, a coefficient of one is not written, and the coefficient comes before the i.
  - Smaller changes: the reciprocal of a `Complex` in `ValueExpression` no longer uses an unchecked cast (part of #394); `BigNumber.element` throws for a negative index rather than returning 0 (#263); `ExampleMainProgram` prints its examples in one loop (#1030).
* Version 1.15.1 (negation that does not throw, differences that read as differences): a patch release, binary-compatible with 1.15.0. MiMa checks it against 1.15.0 with no filters. **In brief:**
  - **`QuadraticSolution.negate` no longer throws** for a base that is not a `Scalar`; it negates the base's approximation (#1011).
  - **A difference renders as a difference:** 𝛑 - 1, not 𝛑 + -1, in plain text and in LaTeX (#1008).
  - **Three notes in `ExpressionMatchers` resolved** (#458, #459, #460), one of which found a wrong result.
  - **Results that change, because the old ones were wrong:**
    - A product whose terms all cancel simplifies to 1, not 0 (#460).
    - -(√2 + 1), built with a surd base, is -1.4142135623730951≈ - 1, where `negate` threw (#1011).
    - 𝛑 - 1 renders as "𝛑 - 1" and "\pi - 1"; the worksheets print (√3 - 1) where they printed (√3 + -1) (#1008).

    Every issue closed in 1.15.1, with a line on its fix, is listed in [the 1.15.1 release notes](releaseNotes/1_15_1.md).

  - **`QuadraticSolution.negate` no longer throws for a base that is not a `Scalar`** (#1011). In 1.15.0 a base such as √2 or e, which has no negation of its own kind, made `negate` throw an `AlgebraException`. The base's `Real` approximation is negated instead, so -(√2 + 1) is -1.4142135623730951≈ - 1: the right value, fuzzy in the base. The library builds every `QuadraticSolution` with a `Scalar` base (-p/2), so only one made directly, through its constructor or `Algebraic.apply`, can take this path. Narrowing `base` to a `Scalar`, so that such a value cannot be built, is a breaking change and waits for 1.16.0.
  - **`CompositeExpression.apply` builds with the function it is given** (#458). It ignored its function and always built a sum; only tests called it, all with a sum. `literalsCombiner` now uses it in place of its own dispatch on the number of terms, so a combined literal comes first in an `Aggregate` rather than last.
  - `ExpressionMatchers.matchValue` uses the Matchers library's `matches` in place of a private `matchNumber` that restated it (#459).
  - **A product whose terms all cancel is one, not zero** (#460). π·e·(1/π)·(1/e) simplified to 0, an angle zero since π came first. A sum whose terms all cancel is still zero, an angle zero when its first term is an angle.
  - **A difference renders as a difference** (#1008). `lazymath"\pi - 1"` rendered as "𝛑 + -1" and its LaTeX was "\pi + (-1)"; they are "𝛑 - 1" and "\pi - 1", and each reads back to the expression it came from. A sum's term whose rendering starts with a minus follows " - " in place of " + ".
* Version 1.15.0 (the 1.14 deprecations removed, the modules in agreement, the parsers in their modules): a breaking release. Under pvp a minor version may break binary compatibility; MiMa checks it against 1.14.2 with 124 filters, grouped by issue in `mimaSettings`. **In brief**, with the detail in the paragraphs below:
  - **Removed: everything 1.14.0 and 1.14.1 deprecated** (#910), each with its replacement named when it was deprecated: the `Number` and `ExactNumber` aliases for `FuzzyNumber`, the `~` operator, five fuzz members that restated a shape, the old logging setting, the lazy-number prototype in core, and algebra's `NoScalar`.
  - **The modules agree** (#906): e is written "e" everywhere, e² is exact in every module, exp, ln, sqrt and atan claim the error their `Math` function has, a sum has no parentheses of its own, and a product's LaTeX follows its rendering. `ModuleAgreementSpec` pins each.
  - **Methods that threw where the answer exists now give it** (#945): an exact number compares with an angle, exponentials combine across bases, a `Number` and an `Angle` combine, NaN sorts, and `Prime.primitiveRoot` works past `Int.MaxValue`.
  - **algebra's types are tidier.** `Real` and `RationalNumber` share a base, `RationalValued` (#949); there is one addition of `Number`s (#557); negation is declared only where it is defined (#497).
  - **The parsers are where their types are.** `ExpressionParser` with `puremath` and `lazymath`, `PlainParser` and `LaTeXParser` are in the expression module (#800); the units grammar is generic, beside the other grammars (#793).
  - **Wrong results corrected** in series estimates (#860, #1001), the cancellation of a fuzzy literal (#727), and a LaTeX numeral with a stated uncertainty (#906).
  - **What breaks.**
    - Removed: the 1.14.x deprecations (#910); `negate` and `unary_-` on `Exponential` and `InversePower`, which could only throw (#497); `UnitsParserException` (#793).
    - Renamed or moved: `Real.toRational` is `maybeRational` (#949); `Multivariate` is `AlgebraicField` (#321); `FuzzyEq.eqv(x, y, p)` is `eqv(p)(x, y)` (#515); `rightContext(rep)(context)` is `rightContext(context)(rep)` (#450); `Notation.sE` is "e" (#906); the three Expression parsers are in `com.phasmidsoftware.number.expression.parse`, in number-expression (#800).
    - Retyped: `LinearSolution.negate` returns an `Algebraic` (#497).

    MiMa's 124 filters, all inline in `build.sbt`, list every binary change against 1.14.2.

    Every issue closed in 1.15.0, with a line on its fix, is listed in [the 1.15.0 release notes](releaseNotes/1_15_0.md).

  - **Removed: everything that 1.14.0 and 1.14.1 deprecated** (#910). Each was deprecated with its replacement named, so code that compiled under 1.14.2 without deprecation warnings, and logged no warning about its configuration, is unaffected.
    - The old names of `FuzzyNumber` (#823, #330): `type Number` and `val Number`, and the object `ExactNumber` with its `apply`, `unapply` and `log`. Write `FuzzyNumber(2)` and `case FuzzyNumber(v, rep, None)`. A bare `Number` in a file that imports `core.numerical.*` now means `java.lang.Number`, so `summon[Numeric[Number]]` fails to compile rather than finding `FuzzyNumber`'s instance. The private helper that `ExactNumber.scala` also held is now in `NoFuzz.scala`.
    - Five fuzz members that restated a `Shape` (#870, #886): `Fuzziness.probability(l, x)`, use `shape.probability(l, x)`; `Fuzziness.probabilityOfZero(x)` and `FuzzyNumber.probabilityOfZero`, use `thresholdConfidence`; `RelativeFuzz.relativeWiggle` and `AbsoluteFuzz.absoluteWiggle`, use `relativeWiggleAt` and `absoluteWiggleAt`.
    - The `~` operator on a `Double` and on a `String` (#900): write the stated uncertainty in the String, `FuzzyNumber("1836.15267343(11)")`.
    - The logging key `number.expression.match-log-level` (#868), which is no longer read: set `number.logging.expression-matchers`.
    - The lazy-number prototype (#930): `Fuzzy`, `Exact`, `Gaussian`, `Bounded`, `FuzzyParser`, `DiFunc` and its cases, and `Valuable` in `core.misc`; `LazyNumber`, `LazyFunction` and their subclasses in `core.inner`. `Expression` does what it did. Its five specs go with it.
    - In algebra (#929): `QuadraticSolution.*(Solution)`, which could only throw, and `NoScalar`; write `Option[Scalar]` for an absent scalar.
  - **`Real` and `RationalNumber` share a base, `RationalValued`** (#949). Both hold a `Rational` value with an optional fuzz, which `RationalNumber` always has as `None`. The base defines once what depends only on the value and the fuzz: `maybeFuzz`, `nominalValue`, `maybeDouble`, `toDouble`, `maybeRational`, `compareExact`, `eqv`, `toFuzzyNumber` and `toOldFuzzyNumber`. It is a trait under `Number`, so `RationalNumber` keeps its exactness from `ExactNumber`, and `WholeNumber` stays outside. Each class keeps its own typeclass instance (ring or field), its operators, `normalize` and its rendering.
    - **Renamed: `Real.toRational` is `maybeRational`**, an `Option[Rational]` that is `Some` only for an exact value. It clashed with `Q.toRational: Rational`, and is now defined for `RationalNumber` too.
    - `RationalNumber` is now a `MaybeFuzzy`.
    - `compareExact` no longer compares exactly through an approximate `Real`. `Real(1/2).compareExact(Angle.pi)` was `Some(-1)`, from π's Double; it is `None`, and `compare` uses the approximation as it should.
  - **Methods that threw where the answer exists now give it** (#945). No signature changes. Each fix comes from the #921 audit:
    - `Number.compare(Scalar)` compares an exact number with an angle, as `Real` already did: `WholeNumber(1).compare(Angle.pi)` is -1, where it reported a "logic error".
    - Exponentials combine across bases: e^1 + 2^1 is e^(1 + ln 2), with a fuzzy exponent.
    - A `Number` and an `Angle` add, subtract, multiply and divide, the angle becoming a `Real`. Scalar's dispatcher used to fail every such pair before the operation was asked, so the cases already written for them were unreachable. `Angle.pi.sum(Real(2))` and `.product` follow.
    - `LinearSolution.add`, typed `Try`, threw a raw `ClassCastException` for an angle and a number. It now adds them.
    - NaN is ordered as `java.lang.Double.compare` orders it, last and equal to itself, so a list holding a NaN sorts. `toDouble` of a NaN is `Double.NaN`, from both `Numeric[FuzzyNumber]` and `RealField`.
    - `FuzzyNumber.doDivide` scales a percentage or a number of degrees before inverting it: 1 / 50% is 2.
    - `Rational.renderAsPercent` widens instead of throwing: 1000 renders as 100000.00% at two places.
    - `Prime.primitiveRoot` and `testPrimitiveRoot` use the factors of p - 1, and work past `Int.MaxValue`. The primitive root is now always the smallest. `Prime.primeFactors` stops at the square root of what is left, where it walked every prime up to the largest factor.
    - `Eager.parse` returns a `Try`, the one level that had no such sibling. `Real("abc")` throws `CoreExceptionWithCause`, as `FuzzyNumber("abc")` does, where a raw `NumberFormatException` escaped.
    - Kept as documented preconditions: `+` on the two solutions (their `add` returns a `Try`), `LinearSolution * Rational` where the product is not a `Structure`, and `Rational.toInt` (`maybeInt` is its sibling).
  - **A series of multiples of π stops at the right term** (#1001). `evaluateToTolerance` compared each term's coefficient of π with epsilon, so a Taylor series for sin(π/100) stopped one term early, and its estimate came back as a multiple of π. The test and the tail now use each term's value, and the estimate is a pure number. The TaylorSeries worksheet's estimate is 0.0314107589506±1.3E-10, where it printed 0.0099983551065𝛑.
  - **The modules write the same value the same way** (#906). Each difference is pinned in `ModuleAgreementSpec`:
    - e is written "e" in core, as in algebra and expression; core wrote the italic "𝜀", which is still read, so "𝜀²" and "2𝜀" parse as before. `Notation.sE` is "e", and `sEItalic` is the old spelling.
    - e² is exact in every module: `math"\e^2"`, `exp(2)` and e·e are `NaturalExponential(2)`, rendered "e²", where they were 7.38905609893065≈ or exp(2). algebra writes an exact power of e as core does, "e²", "√e", "e∧-1", where it wrote "e^2"; and both LaTeX renderers write `\mathrm{e}^{2}`.
    - exp, ln, sqrt and atan claim the error their `Math` function has, as #897 did for sin, cos and tan: 2e renders "5.43656365691809≈" in core, as in algebra, where it was "5.4365636569181*"; ln 2 is "0.693147180559945≈".
    - A sum has no parentheses of its own: 1 + π renders "1 + 𝛑", where it was "(1 + 𝛑)", and exp(1 + π) "exp(1 + 𝛑)". An operand that needs them keeps them: "2·(1 + 𝛑)".
    - The LaTeX of a product follows the order render uses: e × 2 is `2 \cdot \mathrm{e}`.
    - 0.1 × 3 is exactly 0.3 in both modules; the README says which Double renders "0.3≈".
  - **`Multivariate` is `AlgebraicField`** (#321). It is the trait under `Field` that `Complex` extends, and `isAlgebraic` is true on it because ℂ is algebraically closed; `RealField` is its sibling. Code that names `Multivariate` must name `AlgebraicField`.
  - **`FuzzyEq.eqv` takes the confidence first** (#515): `eqv(p)(x, y)`, where it was `eqv(x, y, p)`, as `Field.same(confidence)(x1, x2)` does. `FuzzyEq.instance` and the `~=` and `fuzzyEqv` extensions are unchanged.
  - **`ExpressionBiFunction.rightContext` takes the overall context first** (#450): `rightContext(context)(rep)`, where it was `rightContext(rep)(context)`, so that `rightContext(context)` is the function from the left-hand value's representation to the right-hand context. Its scaladoc no longer says the context comes from the left-hand operand: it is the overall one (#439).
  - **There is one addition of `Number`s** (#557). `NumberIsAdditiveCommutativeMonoid.plus` was a second dispatch that converted as `Number.+` does but did not normalize, so it gave ½ + ½ as `RationalNumber(1)` where `+` gives `WholeNumber(1)`. It now delegates to `+`, as `Number.*` already delegated to the multiplicative group.
  - **Negation is declared where it is defined** (#497). `Structure` is no longer `Negatable[Structure]`; `Scalar` is, and `Solution` stays `Negatable[Solution]`. So `Exponential`, `NaturalExponential`, `BinaryExponential` and `InversePower` have no `negate`, and `Exponential` no `unary_-`: each could only throw, and now the call does not compile. `LinearSolution.negate` is typed `Algebraic`, and negates a non-scalar value x exactly, as 0 + (−1)·x; `QuadraticSolution.negate` with a non-scalar base still fails, now with an error that says why (#1011).
  - **The units grammar is generic** (#793), as the others are: `UnitsGrammar[U]`, over a `UnitAlgebra[U]`, is in `algebra.grammar` beside `PlainGrammar` and `LaTeXGrammar`, and `UnitRendering` gives it a round-trip test. `UnitsParser` keeps `parseUnit`, `unitsParser` and `parse`, and is now the wiring, with `UnitsParser.unitIsUnitAlgebra` for the dimensions module's `Unit`s. An unsupported power (`m^4`) is a parse failure, so `UnitsParserException`, which nothing else threw, is gone; `parseUnit` returns a `UnitError` for it as before.
  - **The Expression parsers are in the expression module** (#800): `ExpressionParser` (with the `puremath` and `lazymath` interpolators), `PlainParser` and `LaTeXParser`, and their exceptions, move from `com.phasmidsoftware.number.parse` in number-parse to `com.phasmidsoftware.number.expression.parse` in number-expression. Change the import; code that used only these needs number-expression rather than number-parse. number-parse now holds the units parser and `ParseError`, and no longer depends on number-expression.
  - **The tail of a series is a shifted Box** (#860). `Convergence.tailInterval` gives the signed interval the omitted tail lies in, and `evaluateToTolerance` moves the estimate to its midpoint, with a Box of half the interval's width. An alternating series' tail lies between 0 and its first omitted term; a p-series' between the integral-test bounds, 1/(j+1) and 1/j for Basel. A geometric or bounded series knows only a magnitude, so it stays symmetric.
  - **x - x and x / x cancel for a fuzzy `Literal`** (#727). A new first phase of simplification, `simplifyComplementary`, recognises the pair by the shape of the tree before the operands are folded, including one level of nesting, as in (a + x) - x. It applies only to a fuzzy, finite operand, nonzero for a quotient; an exact one already cancelled by evaluation.
  - **A polar zero is valid** (#256): `BaseComplex` no longer prints a warning for it. Infinity at π/2 plus 1 is (1, ∞), because cos(π/2) is exactly 0. **`LinearSolution.conjugate` returns itself** (#527), which was right: a linear polynomial has one root.
  - **A stated uncertainty is part of a LaTeX numeral** (#906): `math"1836.15267343(11)"` is the fuzzy `Real` 1836.15267343(11), where it was 1836.15267343 × 11. 2(3) is still 6. lazymath's roots are written as their solutions are, `\sqrt{2}`.
  - **Results that change, because the old ones were wrong:**
    - A series estimate: Basel's π at tolerance 1E-3 is 3.141602838602603±0.015%, where it was 3.1111323022281687±1% (#860); the Taylor series for sin(π/100) is 0.0314107589506±1.3E-10, a pure number, where it stopped a term early and printed 0.0099983551065𝛑 (#1001).
    - A fuzzy literal less itself is exactly 0, where it carried the doubled fuzz of two independent operands (#727).
    - `math"1836.15267343(11)"`, as above (#906).
    - `Real(1/2).compareExact(Angle.pi)` is `None`, where it compared π's Double as if it were exact (#949).
    - The additive monoid of `Number` gives ½ + ½ as `WholeNumber(1)`, as `+` does, where it gave `RationalNumber(1)` (#557).

* Version 1.14.2 (fuzz that is counted once, rendering to a width, worksheets that are checked): a patch release, binary-compatible with 1.14.1. MiMa checks it against 1.14.1 with no filters. **In brief:**
  - **A fuzzy factor used twice is one quantity.** An expression collects a repeated fuzzy factor into a power before it combines the factors, so t·t has t's relative fuzz twice (2σ), not √2σ as if the two copies were independent (#971). Eager arithmetic still assumes independent operands.
  - **Rule 2 is configured.** Its ratio, ten, is the setting `number.fuzzy.negligible-ratio`. Two Boxes, whose half-widths add, use `number.fuzzy.negligible-ratio-linear`, 200 (#971).
  - **`render(width)`** renders any value in at most that many characters, for tables. It falls back to a marked decimal, and to `###` when nothing fits (#950).
  - **The worksheets are checked.** `worksheetTranscriptCheck` compares what each worksheet prints with a committed transcript (#972, #720). The key values are pinned against Wolfram and OEIS (#991).
  - **Results that change, because the old ones were wrong:**
    - g·t·t carries t's fuzz twice: the pendulum's length is ±0.66%, not ±0.25% (#971).
    - Two Boxes keep a smaller contribution down to 1/200 of the larger, where it was dropped below 1/10 and the sum was understated by up to 8% (#971).
    - Where Rule 2 drops a term, the surviving fuzz keeps its shape (#971).
    - Basel.sc's estimate of π adds the midpoint of the tail's bounds, and its Box holds π (#993).

    Every issue closed in 1.14.2, with a line on its fix, is listed in [the 1.14.2 release notes](releaseNotes/1_14_2.md).

* Version 1.14.1 (valid mathematics that threw, rendering, configuration): a patch release, binary-compatible with 1.14.0. MiMa checks it against 1.14.0 with no filters. **In brief:**
  - **Valid mathematics that threw now works.** The thrown-exception audit (#921) found many of these. Now handled:
    - roots of zero and sixth roots (#934, #936);
    - fractional powers of roots (#943) and complex powers (#941);
    - logarithms to a base below one (#935);
    - negating an Euler number (#938);
    - degrees and percentages in algebra (#940);
    - irrational unit conversion factors (#942).
  - **Methods typed `Option`, `Try` or `Either` no longer throw** (#921, #929).
  - **Rendering.** An uncertainty larger than its value renders in two digits at its own exponent (#970). A long repeating period in LaTeX becomes a fraction (#926). `approximate(digits)` gives a decimal for display (#925).
  - **Configuration.** New settings for parsing, rendering and comparison, all listed in the README's Configuration section (#927).
  - **Results that change, because the old ones were wrong:**
    - `Exponential.signum` is the sign of the value, so e^−1 has signum 1 (#939).
    - The log of 0 to base 2 is −∞ (#956).
    - The modulus of −2 + 0i is 2 (#941).
    - A fuzzy percent becomes its plain value (#940).
    - `Unit` equality compares exact conversion factors (#942).
    - Plain `approximate` writes an exact value as its 17-digit decimal (#925).
    - `render` writes 16/17 as a fraction rather than sixteen repeating digits, and a negative fraction in LaTeX puts its sign first (#927).
    - `Prime.primeFactorMultiplicity(0)` throws `IllegalArgumentException` instead of looping forever (#936).
    - `Nat` overflow is an `ArithmeticException` (#937).
  - **Deprecated for removal in 1.15.0** (#910): the lazy-number prototype (#930), `QuadraticSolution.*(Solution)` and `NoScalar` (#929).

    Every issue closed in 1.14.1, with a line on its fix, is listed in [the 1.14.1 release notes](releaseNotes/1_14_1.md).

* Version 1.14.0 (one number class, rendering by shape, fuzz that propagates): a breaking release. **In brief**, with the detail in the paragraphs below:
  - **One number class.** core's `ExactNumber`, `GeneralNumber` and `Number` are folded into `FuzzyNumber`; an exact number is a `FuzzyNumber` with no fuzz (#330, #251, #250, #823). `Number` and the object `ExactNumber` remain through 1.14.x as deprecated aliases.
  - **Rendering by the shape of the fuzz.** A Gaussian fuzz is stated and a Box is marked with an asterisk that never understates it (#874); double-precision noise is marked `≈` and reads back (#900). A setting, `number.render.strict-gum`, states every fuzz as the GUM writes it (#856). "2𝜀" is 2e (#873, #904).
  - **Fuzz that propagates.** The shapes of fuzz agree with their own definitions (#870, #886, #887, #889). sin, cos and tan get their fuzz right, computed on the value in radians, with the rounding of exact inputs recorded (#890, #892, #893, #895, #897, #898). Every monadic function adds its second-order term (#896, #902). There is one sum and one product (#885), and a cube root, or any root, propagates its fuzz when it becomes a number (#917).
  - **Wrong results corrected** in quadratic roots (#914, #915), comparisons with NaN and Euler numbers (#880, #883), sums of roots and logarithms (#879), parsed fuzz (#876), and two hangs (#877, #878).
  - **What breaks.**
    - Removed: packages and classes unrelated to numbers (#838); what 1.13.5 deprecated (#567, #866); `ExpressionBiFunction.isExact` (#852), the companion's `signum` (#355), and the unused members found in the triage (#237 and fourteen others).
    - Renamed or moved: `Z.toInt` is `toBigInt` (#555), `shiftOrigin` is `translate` (#401), `eagerToField(e)` is `e.toField` (#541), `InversePower.squareRoot(x)` is `x.squareRoot` (#503), a `Literal`'s name is in its second parameter list (#469), and the algebra type hierarchy is tidied (#326, #397, #504, #509, #511, #517, #519, #520, #526, #570, #588).
    - Configured: logging in one place, through SLF4J, and Flog is no longer a dependency of the published library (#868).
    - Deprecated for removal in 1.15.0 (#910): the `Number` and `ExactNumber` aliases, the `~` operator, five members that restated a shape's definitions, and the old logging setting.

    MiMa's 288 filters, all inline in `build.sbt`, list every binary change against 1.13.5.

    Every issue closed in 1.14.0, with a line on its fix, is listed in [the 1.14.0 release notes](releaseNotes/1_14_0.md).

  - **Removed: packages and classes unrelated to numbers** (#838). The package `com.phasmidsoftware.number.problems` (`PotHoles`) is gone from core, and `SetGame` and `Natural` from top, with their specs. So are core.misc's `Lab`, `Lab2`, `Pi` (with `PiMain`), `RNG` (with `BaseRNG` and `RandomLong`) and `XXX`, and `RandomLongSpec`; `BenchmarkSpec` now estimates π itself. Nothing in the library used them.
  - **Removed: algebra `Real.power(Rational)`** (#567), deprecated in 1.13.5. Use `pow`, which gives the same result.
  - **Removed: `Fuzziness.MinimumStatableAbsoluteFuzz`** (#866), deprecated in 1.13.5. Nothing used it after #591. The threshold is `Fuzziness.minimumStatableFuzzAt(value)`.
  - **Removed: `ExpressionBiFunction.isExact`** (#852), with the constructor argument of `Sum`, `Product`, `Power`, `Atan` and `Log`. Nothing read it, and three of its values were wrong. Exactness is decided per evaluation, from the arguments.
  - **A setting to state every fuzz, never marking one with an asterisk** (#856). `number.render.strict-gum`, in core's new `reference.conf`, is false by default, so rendering is unchanged. Set it to true in your `application.conf`, or with `-Dnumber.render.strict-gum=true`, and every fuzz is stated in brackets as the GUM writes it: `0.1*` renders `0.10[5]`, 1 + π renders `4.14159265358979300[52]`, and γ renders its fifty places followed by `0[5]`. An asterisk is always accepted on input, whatever the setting. Not a binary break: `FuzzyNumber` and `Real` gain `renderWith(strict)`, `Value.valueToString` an overload, and `Notation` gains `strictGum`, `markHalfLastPlace` and `withStatedFuzz`.
  - **There is one number class: `ExactNumber` is a `FuzzyNumber` with no fuzz** (#330). The case class `ExactNumber` is gone. The object remains through 1.14.x, deprecated: its `apply` methods build a `FuzzyNumber` whose fuzz is `None`, and it gains an `unapply`, so `case ExactNumber(v, rep)` still matches an exact number. Write `FuzzyNumber(2)` and `case FuzzyNumber(v, rep, None)` instead; the object goes in 1.15.0. **Source breaks** where `ExactNumber` was used as a type, as in `x: ExactNumber`, `isInstanceOf[ExactNumber]` or `shouldBe an[ExactNumber]`: match with `ExactNumber(_, _)` or test `isExact` instead. **A type test on `FuzzyNumber` now matches every number**, so code that used `case x: FuzzyNumber` to mean "has fuzz" must test `fuzz`; the library's own such tests are rewritten. `CatsKernel` loses `exactNumberEq` and `exactNumberOrder`: `Number`'s `Eq` and `PartialOrder` serve exact numbers. No result changes: where the two classes behaved differently, `FuzzyNumber` still does, according to its fuzz. Each such difference was then measured: `signum` and `show` give the same answer either way and now take one path; `isSame`, `simplify`, `render`, `toString`, `compare` and the arithmetic still branch on the fuzz, and the measuring found five defects, #876 to #880.
  - **`GeneralNumber` is no longer a class** (#251, #250). With `ExactNumber` gone, the abstract class had one subclass, `FuzzyNumber`, and its members now live there. The object `GeneralNumber` remains, with the arithmetic shared by exact and fuzzy numbers. **Source breaks** where `GeneralNumber` was used as a type: use `FuzzyNumber`. The two `power` methods that were to move "carefully" into `ExactNumber` (#250) are the exact branch of `FuzzyNumber.doPower`, which is where they belong now. No result changes.
  - **`Number` is a deprecated alias for `FuzzyNumber`** (#823). The trait `Number`, which only `FuzzyNumber` implemented, and its companion are merged into `FuzzyNumber`. `Number` remains through 1.14.x as a deprecated `type Number = FuzzyNumber` and a `val Number` standing for the companion, so `x: Number`, `Number(2)` and `Number.pi` compile with a deprecation warning; they go in 1.15.0. The library itself now says `FuzzyNumber` throughout, which also ends the clash with algebra's own `Number`. **Source breaks**: the two-argument extractor `case Number(v, rep)` is gone, so write `case FuzzyNumber(v, rep, _)`; and Java callers must name `FuzzyNumber`, since Java cannot see a Scala type alias. **Binary break**: every method that took or returned a `Number` now erases to `FuzzyNumber`. No result changes.
  - **Removed: the companion's `signum(x)`** (#355), which 1.13.5 had as `Number.signum(x)`. Write `x.signum`, which gives the same answer for an exact number and decides a fuzzy one with the usual confidence; `x.signum(confidence)` takes another.
  - **The shape of a fuzz decides how it renders, and an asterisk never understates it** (#874). **Rendered strings change.** Unless `strict-gum` is set, a Gaussian fuzz is always stated, however fine: a σ of 4.4E-16 on 1.0 renders `1.00000000000000000(44)`, not `1.000000000000000*`. A Box or Trapezoid is always marked with an asterisk, at the most places whose half unit is at least the fuzz, where it was stated unless it was double-precision noise, and noise was marked at the nearest decade, up to √10 too fine. So 9.80665 ± 0.00035 renders `9.807*`, not `9.80665[35]`; `9.81[1]` renders `9.8*`; ln 2 renders `0.69314718055995*`, not `0.69314718055994530[89]`; 1 + π renders `4.14159265358979*`, not `4.141592653589793*`; and 2.5 + 2.5 renders `5.00000000000000*`. The value is rounded to that place and its own rounding is not added, so the interval written can miss an edge by up to half a unit; `strict-gum` states the fuzz exactly. A Box too coarse to mark, one that would need a place before the units digit (of the mantissa, in scientific notation), is still stated, as is a relative fuzz above 0.01%, which stays a percentage. A rendered value reads back with a fuzz no less than the original and less than ten times it. The digits are rounded from the Double's value, not its shortest decimal, so e to fourteen places is `2.71828182845905*`. Not a binary break: `Fuzziness` gains `markedPlaces`, `RelativeFuzz` `rendersAsPercentage`, and `Notation` `renderMarked`.
  - **An exact `Real` normalizes to the exact `Number` it equals** (#563): a `WholeNumber` if it is integral, otherwise a `RationalNumber`, which keeps the name. A fuzzy `Real` normalizes to itself, as before. `Real.normalize` now returns `Number`, not `Real`. **Results change type:** an exact sum such as `WholeNumber(1) + Real(0.5)` was a `Real` and is now `RationalNumber(3/2)`, so code that matched or cast such a result to `Real` must accept an `ExactNumber`.
  - **Each shape of fuzz defines two things, and five members that restated them are deprecated** (#870). A `Shape` defines `probability`, the coverage, and its inverse `wiggle`; `thresholdConfidence` is now defined once in `Shape` as 1 - `probability`, where each shape had its own. Deprecated for removal in 1.15.0: `Fuzziness.probability(l, x)`, which passes to its shape and ignores the fuzz's own size, so use `shape.probability(l, x)`; `Fuzziness.probabilityOfZero(x)` and `FuzzyNumber.probabilityOfZero`, the same quantity as `thresholdConfidence`; and `RelativeFuzz.relativeWiggle` and `AbsoluteFuzz.absoluteWiggle`, which `relativeWiggleAt` and `absoluteWiggleAt` replace. Not a binary break. The README's account of comparison now uses these terms.
  - **Logging is configured in one place, and goes through SLF4J** (#868). **The setting `number.expression.match-log-level` is renamed** `number.logging.expression-matchers`; the old name is still read through 1.14.x if it is set, with a warning, and goes in 1.15.0. A new setting, `number.logging.core-parsers`, switches on the tracer of core's parsers, which was fixed at off. Both default to off, in core's `reference.conf`. The expression module no longer ships an `application.conf`, which overrode its users' own. The warnings that core wrote to `System.err`, and the parser tracer's `println`, now go through SLF4J. `SignificantSpaceParsers` loses its unused public `implicit val enabled: Boolean` and `debug` method. **Flog is no longer a dependency of the published library**: core takes it only for its tests, and algebra's `Valuable.LoggableValuable`, which nothing used, is removed. A Flog user who wants to log a `Valuable` writes the three-line instance, as `Flog template.sc` does for `Rational` and `Value`.
  - **Unused and misplaced members are removed or moved** (#237, #276, #289, #292, #298, #348, #362, #434, #440, #473, #502, #514, #533, #535, #565). Removed: `Angle.doPlus` and `Real.doPlus` (use `+`); `FuzzyNumber.doCompare` and `RealField.doCompare` (use `NumberIsOrdering.compare` or `RealFieldIsOrdering.compare`); the trait `CanNormalize`, which only `Angle` extended; the `DyadicOperator` givens for `QuadraticSolution` and `LinearSolution`, which nothing summoned; `MatchersExtras`, whose `matchOptionFunc2` is Matchers' own `matchOptionFunc` (#474); the unused extractor `ExpressionBiFunction.unapply`; `FP.power`, now local to `Polynomial`; and `Rational.hasCorrectRatio` and `ConFrac`'s `root2`, `root3`, `root19`, `phi` and `E`, which only the specs used and which now live in them. Moved: `Bumperator` from `core.misc` to `expression.expr`, beside `Aggregate`, its only user; `invert` from `Numerical` to `Field`; and `Expression.isIdentityFunction` to an instance method, `ExpressionBiFunction.isIdentity`. `createFromDouble` loses its overload with a `Representation` (#348), and `Angle.asDouble` is now its `nominalValue` (#533). `ValueExpression.evaluate` loses a branch that always gave `None`. `LazyPowerSeries` stays as an extension point, now tested (#365).
  - **`Z.toInt` is now `Z.toBigInt`** (#555). The method promised an `Int` it could not always give: `WholeNumber.toInt` threw for a value outside the range of `Int`. `toBigInt` cannot fail. The `IsInteger` extractors now give `None` for such a value, where they threw.
  - **`Equation.shiftOrigin` is renamed `translate`** (#401). There is no deprecated alias. Concrete polynomials now extend a new `BasePolynomial`, which holds their `Numeric` instance (#363).
  - **`Eager.eagerToField(e)` is now the instance method `e.toField`** (#541). There is no deprecated alias. It still throws an `AlgebraException` for a value with no `Field` form.
  - **`InversePower.squareRoot(x)` and `cubeRoot(x)` are now instance methods of algebra's `Number`**, `x.squareRoot` and `x.cubeRoot` (#503). The `Int` overloads are gone: write `WholeNumber(2).squareRoot`. There is no deprecated alias. The result is the same unnormalized `InversePower`, named √x or ∛x when `x` is exact.
  - **A `Literal`'s name is in its second parameter list** (#469), as it is for the eager types: write `Literal(x)(Some("two"))`. `Literal(x)` still makes an unnamed literal. The extractors still give the value and the name, so `case Literal(x, _)` is unchanged. Nothing else changes: equality already ignored the name.
  - **The algebra module's type hierarchy is tidied** (#326, #397, #504, #509, #511, #517, #519, #520, #526, #570, #588).
    - `CanAdd[T, U]` is `CanAdd[T]`: every implementor fixed `U` to `T`, and `+` no longer needs a `Convertible` (#509). `Can.asT` is checked by the compiler, through a self-type, where it was a cast that could throw (#511).
    - `Structure` declares `compareExact(that: Structure)`, which `Scalar`, `Exponential` and `InversePower` each declared for themselves (#504). `Scalar.apply` and `Scalar.createScalar`, which return a `Structure`, are `Structure.apply` and `Structure.createStructure` (#504, #570).
    - `offset`, `coefficient` and `maybeRep`'s offset logic belong to `QuadraticSolution`; `LinearSolution` no longer defines them as constants (#526). `isPureNumber` stays on `Algebraic`, but `LinearSolution`'s now looks at its value: it was always `true`, even for an angle.
    - `Valuable.asMonotone`, which threw for anything not a `Structure`, is `maybeStructure: Option[Structure]` (#519).
    - New: `Valuable.sum` and `Lazy.add`, beside `product` and `multiply` (#517, #520). To keep `add` meaning a sum, `Aggregate.add` and `addAll`, which append a term, are renamed `append` and `appendAll`.
    - `ExpressionMatchers.complementaryMonadic` is `ExpressionMonoFunction.isComplementary`, and `complementaryExpressions` is `ExpressionBiFunction.complementaryResult` (#397).
    - `ExpressionParser.parse` loses a branch that could not run; it never throws (#588).
    - core's `FuzzyDouble` leaves the library for the tests that used it (#326).
  - **Wrong results corrected.**
    - A quadratic's rational roots misreported themselves (#914). The roots of x² - 1 claimed to be zero and 1 did not claim to be unity, and the root 0 of x² - 2x was not zero while its root 2 was unity: `isZero` and `isUnity` took `isPureNumber` to mean the offset contributes nothing, but it is also true for an offset that `squareRoot` reduced to a number. They now test `base + coefficient * offset`. `isPureNumber` now also requires a pure base and a real offset, and `toMonotone` gives the root where it threw.
    - A `QuadraticSolution` with an imaginary offset was treated as real (#915): `normalize` turned 0 + i·1 into the real 1, and `maybeRep` and `toMonotone` described i·√2 as the square root √2. An imaginary solution now normalizes only when its offset term vanishes. `maybeRep` also called a rational root such as 2 - 1 `Composite`; it now describes it as a pure number.
    - Converting a root other than a square root to a number copied the radicand's fuzz unchanged (#917): ∛(2 ± 0.1) was 1.26 ± 0.1, where it is 1.26 ± 0.021, and an inexact cube root of an exact number had no rounding fuzz. A new `MonadicOperationRoot(n)` propagates the fuzz through any root of integral degree, as `MonadicOperationSqrt` already did for square roots; exact roots such as ∛8 stay exact. A root of non-integral degree still takes the old path.
    - Scaling a root to a non-pure scalar such as `Radian` never returned (#877): `scale` called itself with the same arguments, a loop no interrupt could stop, so comparing √3 with a fuzzy 1.5𝛑 hung. It now goes through `PureNumber`, as its neighbours do.
    - The first use of `FuzzyNumber.Infinity` deadlocked (#878): its initializer went through `specialize`, which answers `Infinity` for an infinite Double, so the lazy val waited on itself. Anything producing an infinite Double hung the first time. It is now built directly.
    - A fuzzy number compared equal to NaN (#880), where an exact one throws, and two fuzzy Euler numbers threw where exact ones are ordered by angle. Exact and fuzzy numbers now share one comparison, with the NaN and Euler checks; a NaN is recognized by its value, fuzzy or not. Its NatLog shortcut is still taken only for an exact left operand, as before.
    - Adding a fuzzy root added the radicands, and a fuzzy logarithmic number the exponents (#879): √2.000* + √2 gave √4.000*, and a fuzzy e plus e gave e². A fuzzy sum now converts such a pair to pure numbers first, as an exact one did, so √2.000* + √2 is 2.828… in either order. A fuzzy Euler sum now throws, as an exact one does, where it added the angles.
    - algebra's `Real` dropped the fuzz of a parsed string (#876): `realIsRing.parseString("2.5(1)")` gave an exact 2.5. It now keeps the fuzz the core parser read.
    - Adding two Euler numbers always threw, even where the sum is real (#883). An exact e∧ikπ for whole k now scales to PureNumber as (-1)^k, so e∧iπ + e∧iπ is -2 and e∧iπ + 1 is 0. Any other Euler number is complex: `RealField.add` now adds it as a `ComplexPolar` of modulus 1, so e∧iπ/3 + e∧iπ/3 is 1 + i√3, where it threw. A `FuzzyNumber` sum still throws for these, since no real representation can hold the result, and the message now names both representations (it read "between 𝜀ⁱ and  representations").
    - A fuzzy product of different representations multiplied the nominal values (#885): √2.000* × π gave 0.45𝛑, which is √2/π, and a fuzzy e times e gave e. A fuzzy first operand kept its fuzz unscaled, so `FuzzyNumber("1.643(1)").doMultiple(6)` was 9.858 ± 0.001, not ± 0.006, and its square root rendered `3.13975(16)` where it is `3.1397452125928944±0.03%`. There is now one sum and one product, `GeneralNumber.plus` and `GeneralNumber.times`, which send a pair with fuzz to `FuzzyNumber.plus` and `FuzzyNumber.times`; a fuzzy product keeps a scalar representation against a pure number and multiplies roots of one order, and otherwise multiplies pure numbers. As an exact operand did already, a fuzzy x + 0 and x × 1 are now x, and x × 0 is an exact 0.
    - **The shapes of fuzz now agree with themselves** (#870, #886, #887, #889). The terms are defined once, in the scaladoc of `Shape`: a confidence is a tail, so `probability(wiggle(c))` is 1 - c for every shape, and `ShapeSpec` checks it. **Values change:**
      - A Box's wiggle is l (1 - c), where it was l / 2 for every confidence. At `oneSigma` it is 0.683 l. A Trapezoid's flat top is b (1 - c), where it was b - a. The zero tests are unaffected, since they treat a Box as its Gaussian equivalent, but a strict-gum threshold and the significant figures of a percentage read the wiggle.
      - `thresholdConfidence` is the tail beyond the value, 1 - erf for a Gaussian, where it returned the coverage. So `isProbablyZero(c)` is true exactly when c is below it. Every figure from it is replaced by 1 minus the old one: 0.064 becomes 0.936.
      - `probabilityOfZero` is the same tail, where it passed the value as the size of the fuzz and so ignored the fuzz altogether: 1 ± 0.01 and 1 ± 100 both gave 0.2489.
      - `isProbablyZero` makes a relative fuzz absolute at the value before comparing, where it compared the ratio itself with the value: 0.0005 ± 0.1% was probably zero, 1000 σ out. Fixing this exposed #890: sin and tan next to π claim a fuzz about 10¹⁵ times too fine, which the old comparison hid. It is fixed in this release too.
    - The fuzz of sin, cos and tan was wrong at every argument (#890, #892), from two defects that compounded. sin takes its argument in units of π, but took the derivative at that number itself, so at π, held as 1.0, its factor was 1/tan 1 = 0.64 where π cot π is about −2.6E16. And scaling between scalar representations (PureNumber, Radian, Percent, Degree) copied an absolute fuzz unchanged, so π ± 2.2E-16 became 1𝛑 ± 2.2E-16, π times too wide, and 0.5 ± 0.1 became 50% ± 0.1. **Values change:** sin(π) claimed ± 1.6E-31 and is ± 3.5E-16 (the input's half ULP, as held in units of π); sin(0.5 ± 0.1) claimed ± 0.30 and is ± 0.088, cos 0.5 × 0.1; cos(2/3) widens from 1.28E-15 to 1.2953E-15 relative, the rounding of 2/3 into units of π now reaching the result. The four tests pending since #889 pass. Still open: #893, tan combining its sine and cosine as independent.
    - An exact number scaled into Radian or Degree is rounded, and now carries that rounding: half an ULP of the result, a Box (#895). It carried none, so the Doubles nearest π/2, π and 2π, whose quotients by π round to exactly 0.5, 1 and 2, were taken for those multiples: sin(3.141592653589793) was an exact 0 where it is 1.2246E-16, and tan(1.5707963267948966) was infinite where it is 1.6E16. A quotient that did not round to a simple value was given the fuzz of its sixteen printed digits instead of its rounding. **Values change:** π as a Double, `FuzzyNumber.pi.scale(PureNumber)`, has a fuzz of 2.22E-16, half an ULP, where it had 5E-16; so 1 + π renders `4.14159265358979300[52]` when strict, where it rendered `[68]`.
    - Sine, cosine and tangent are computed by `Math.sin`, `Math.cos` and `Math.tan` on the value in radians (#893, #897), with `MonadicOperationSinPure`, `MonadicOperationCosPure` and `MonadicOperationTanPure`, each claiming its one ULP (3.2E-16 relative) where `MonadicOperationSin` claimed 1.28E-15. An exact rational multiple of π in Radian keeps its exact value where it has one. **Values change:**
      - tan is one operation: as sin / cos its fuzz combined the two as independent, though both come from the same x, and understated tan's fuzz by up to 1 - 1/√2. tan(0.5 ± 0.1) claimed 0.1913 relative and claims 0.2384 (0.2377 to first order).
      - cos was the sine of (½ - x/π) π, which rounds twice: cos(1E6) was wrong by 1.95E-11 and cos(2/3) by one ULP; both are now correct to the ULP. sin(1E6) claimed 8.5E-11 where its error is 1.6E-17, and claims 3.2E-16.
      - An exact rational angle that is not a special one was sometimes exact: cos(1/7 π) was the Rational 9009688679024191/10^16. `MonadicOperationSin` no longer converts sin's Double back to a Rational.
      - An exact Rational given to a function that needs a Double now carries the rounding of the conversion, half an ULP (#897). Near a zero of the function that is most of the fuzz: sin(355/113), within 2.7E-7 of π, claims 2.2E-16 absolute, which covers its true value.
      - Scaling an exact number by π also owes the error of π as a Double, half a unit roundoff relative, in addition to the rounding of the product (#895's half ULP): sin of an exact 0.9999 in Radian was wrong by 2.26E-16 and claimed 2.22E-16. A product that does not round, such as 1 × π, is unchanged.
      - sin(3.141592653589793) and tan of the same are fuzzy by that Double's half ULP, 2.22E-16, where they were taken from 1.0 in Radian with a fuzz of π 2^-53, 3.49E-16; so their threshold confidence against zero is 0.339 where it was 0.543.
    - The product or sum of two exact Doubles was exact even when it rounded (#898): 0.1 × 3.0 was an exact 0.30000000000000004, and 1E16 + 1 an exact 1E16. Where the exact rational result differs from the Double, the result now carries half an ULP, a Box, as the rounding of any other operation does. A result the Double holds exactly, such as 0.5 × 3 or 0.5 + 0.25, stays exact.
  - **Double-precision noise is marked "≈"** (#900). **Rendered strings change.** Unless `strict-gum` is set, a fuzz no wider than four unit roundoffs of its value, `Fuzziness.minimumStatableFuzzAt`, which is the threshold #591 introduced, is no longer marked with an asterisk at its places; the value is written as the shortest decimal within four unit roundoffs, followed by `≈`. So 0.1 × 3.0 renders `0.3≈`, π as a Double `3.141592653589793≈`, 1 + π `4.141592653589793≈` (it was `4.14159265358979*` under #874), 2.5 + 2.5 `5.≈`, and 1E16 + 1 `1.≈E+16`. A Gaussian is still stated, however fine. The parser reads `≈` as a Box of four unit roundoffs of the value written, so every such string round-trips, and the value read back contains the one rendered. Not a binary break: `Notation` gains `Approximately` and `renderApproximately`.
  - **Deprecated: the `~` operator** (#900), `1836.15267343 ~ 11` on a Double and `"1836.15267343" ~ 11` on a String, for removal in 1.15.0. Write the stated uncertainty in the String, `FuzzyNumber("1836.15267343(11)")`, which the parser reads as the same Gaussian. `Constants.alpha` and `Constants.mu` are now written that way.
  - **The fuzz of a monadic function includes its second-order term** (#896), and **a fuzzy zero keeps its fuzz** (#902). **Values change.** Each `MonadicOperation` now states `relativeCurvature`, t² f''(t) / f(t), and `monadicFuzziness` adds ½ |f''| σ², as the standard deviation of a Gaussian (× √2) or the half-width that holds every value of a Box. Where f' vanishes the result claimed only the operation's own rounding: sin(π/2 ± 0.01) claimed 7.4E-16 and is ± 7.1E-5; cosh(0 ± 0.01) likewise. Elsewhere the term is small: sin(1.0 ± 0.1) widens from 0.05403 to 0.05436 (the true spread is 0.05409), and the inverse of 9.5 ± 0.05 as a Box widens from r to r + r², to cover 1/9.45. A Box's two terms are added and a Gaussian's added in quadrature, not by the product rule, which would add a cross term. At t = 0, where a relative fuzz is infinite, the fuzz is propagated through the function itself, so sin(0 ± 0.1) is ± 0.0998 where it was `RelativeFuzz(Infinity)`. `MonadicOperationFunc` gains an optional second derivative; without one, as from `applyFunc`, the curvature is a central difference of the first. **Binary break**: the new trait member, and `MonadicOperationFunc`'s third parameter.
  - **"2𝜀" is 2e, and a power of e renders as one only while its exponent is exact** (#873, #904). **Parsing and rendering change.** A value before a suffixed 𝜀 was read as the exponent, so "2𝜀" was e²; it is now 2 × e, a decimal, since no representation holds 2e exactly ("𝜀" and "1𝜀" are still e, and "𝜀²" or "𝜀∧2" is e²). e × 2 was e∧(1 + ln 2), rendered `𝜀∧1.693147180559945≈`, where 2 × e was the decimal 5.43656365691809: a product of a power of e and a pure number now adds the exponents only where the logarithm is exact, so both orders give the same decimal. A power of e whose exponent is fuzzy renders as its value. An exact Double exponent rendered as the bare base, so e∧0.3 was `𝜀`, and is now `𝜀∧0.3*` (#904). An Expression is unaffected: 2 * e renders 2·e.
* Version 1.13.5 (stated fuzz at any magnitude, parsing what renders, the worksheets): a patch release, binary compatible with 1.13.4 (MiMa passes against it with no filters). Two members are deprecated, for removal in 1.14.0. **Several results change from wrong to right, and the rendering of fuzzy values changes.**
  - **A real uncertainty is stated at any magnitude, and noise is marked** (#591). Whether a fuzz is stated, as in (13), or marked with an asterisk was decided by an absolute 1E-16, whatever the value. So the vacuum permittivity, whose relative uncertainty is a million times a Double's precision, rendered as `8.8541878128*E-12`, and 1 + π rendered its rounding noise as `4.14159265358979300[68]`. The threshold is now `Fuzziness.minimumStatableFuzzAt(value)`, double precision at that magnitude. `MinimumStatableAbsoluteFuzz` is deprecated. **A marked value is written to the places its fuzz states**, so the asterisk means ±½ unit in the last place, as it does on input: 2.5 + 2.5 rendered `5.0*`, claiming ±0.05, and now renders `5.000000000000000*`. The permittivity renders `8.8541878128(13)E-12`, and 1 + π `4.141592653589793*`.
  - **The asterisk goes before any exponent** (#851), `8.8541878128*E-12` where it was `8.8541878128E-12*`, as a stated uncertainty already did. Both forms parse.
  - **Every value switches to scientific notation outside [0.001, 10000)** (#857). A marked value used to switch only at the Double's own 1E7, and a Real with a fine fuzz never switched, so ε0·μ0 rendered with sixteen leading zeros. It now renders `1.11265005605(23)E-17`. `Notation.useScientific`, `exponentSuffix` and `renderToPlaces` hold the rule.
  - **A dimensionless `Quantity` renders without a trailing space** (#853), and **`Dimensionless` is the identity of unit multiplication** (#592), so m · Dimensionless is m, where it was a product unit with a dangling middle dot.
  - **What renders, parses** (#827, #855). `Number.parse` reads a root as it renders, `√2`, `∛5` and the older `³√5`. It reads every power of e as it renders: `𝜀∧x` for any x, exact or fuzzy, `𝜀²` to `𝜀⁹`, and `√𝜀`, `∛𝜀`, `∜𝜀`. And it reads a negative vulgar fraction, `-½`, which rendered but did not parse. An exact rational power of e other than ½, ⅓ or ¼, such as e^(2/3), rendered as a bare `𝜀`, and now renders `𝜀∧⅔`. The README grammar lists all of these.
  - **Wrong results corrected.**
    - `Prime.Lucas` could return false for a prime (#605): it tried twenty random candidates for a primitive root, and for 71 all twenty missed about once in 2,258 calls. Every candidate is now tried up to 10,000.
    - Roots compare exactly across degrees and with exact rationals (#549): √4 eqv 2 was a Failure, √2 compare ∛3 threw, and √4 eqv ∜16 was false.
    - `Angle.compareExact` normalizes both angles (#532), so 0 and 2π compare equal; 3π/2 now sorts below π.
    - `FuzzyDouble.compare` found every x < y equal (#328), and `FuzzyDouble` plus and times threw for an absolute fuzz (#847).
    - `Complex.fuzzyEqv` ignored its confidence (#574).
    - algebra `Real.pow` propagates an absolute fuzz by the power rule, scaled by |k| in relative form, and calls √2 inexact (#842). It returns None for a negative base with a non-integral exponent, where it gave NaN. `Real.power`, which had the same defect, is deprecated in favour of `pow` (#567).
    - atan(0, y) is exactly −π/2 for a negative y, as it was π/2 for a positive one (#357).
    - A quadratic root with a square discriminant simplifies to its rational value, so φ + ψ is One (#849).
  - **LaTeX writes a small terminating decimal as a power of ten** (#769), where it wrote Java's E notation.
  - **API added.** `Rational.toBigInt(x)`, which returns a Try, is public (#275), as the instance method's scaladoc recommended. `NumberParser` gains `natLogNumber` and `RationalParser` gains `signedVulgarFraction` (#855).
  - **Tests and build.** Serial sbt dropped a ScalaCheck `Properties` class's results, failures included, so the Rational properties now run through ScalaTest, and `testAll` fails on any module's overall result (#843). `Test / parallelExecution` is scoped to `ThisBuild`, so that it reaches the modules (#623). Every worksheet the README names runs again (#722): Introduction, Newton, NumberWorksheet and TaylorSeries were wholly commented out, and five course exercises that never mentioned the library are removed. FoucaultSpec and SortCutoffSpec test what their worksheets run (#721). Many CONSIDER and TODO markers are resolved in code or replaced with a NOTE giving the answer.
* Version 1.13.4 (roots, coefficients, negative fractions): a patch release, binary compatible with 1.13.3 (MiMa passes against it with no filters). **Three results change from wrong to right, and two renderings change.**
  - **A negative factor of a square root keeps its sign** (#834). A factor b was folded into a root as √x · b = √(x·b²), which discards the sign of b for an even root, so √3 · (−2) simplified to √12, +3.4641, where the value is −3.4641.
  - **i is not folded into a root** (#830). The same rule turned √3 · i into √−3, while i · √3 stayed a product, so the result depended on the order of the operands. Both now render `√3i`. And √−3 was not recognized as imaginary at all, because −3 has no exact square root, so √−3 · 𝛑 materialized to NaN; `IsImaginary` now falls back to an approximate root, as it already did for a `Real`, and ½√3i𝛑 materializes to i·2.72069904635… and round-trips, which was pending in 1.13.3.
  - **`Expression.parse` returns None** (#829) for input the mill cannot evaluate to a single value, such as `2 𝛑`, where it threw a `MillException` out of a method that returns an `Option`. Any other exception still propagates.
  - **A coefficient stays outside a root** (#828). `2 · √3` renders `2√3`, where it simplified to `√12`; `½ · √3` renders `½√3`, where it was `√¾`, and still materializes to the exact √¾; and `½ · i` renders `½i`. Only another root of the same degree is folded in, so √2 · √3 is still √6, and two roots of the same degree in a longer product are now combined, so 2 · √3 · √3 is still the exact 6.
  - **A negative vulgar fraction renders as `-¾`** (#835), where it was the decimal `-0.75`, or `-0.<3>` for −⅓. The sign is the ASCII hyphen-minus that every other negative value uses; a fraction with no glyph, such as −7/3, still renders as `-2.<3>`. `Rational.apply` reads the new form back, the LaTeX renderer writes `-\tfrac{3}{4}` as it writes a positive fraction, and **`PlainGrammar` reads every vulgar-fraction glyph**, where it read only ½. **Rendered strings change** wherever a negative fraction with a glyph appears.
* Version 1.13.3 (equality, ln(i), rendering products): a patch release, binary compatible with 1.13.2 (MiMa passes against it with no filters).
  - **Equality between core numbers is symmetric and agrees with `hashCode`** (#824). `FuzzyNumber.apply` accepts no fuzz, so an exact value could be held two ways, and `ExactNumber(1) == FuzzyNumber(1, PureNumber, None)` was false while the reverse was true, with different hash codes. `ExactNumber` also had a second defect of its own: an `ExactNumber` holding the Int 1 and one holding the Double 1.0 were equal but had different hash codes. Every `GeneralNumber` now has one `equals`: the same representation, the same fuzz, and nominal values that are numerically identical whatever shape of `Value` holds them. A Rational equals a Double only if the Double is exactly that Rational, so 1/3 is not 0.333…. The hash code is built from the value as a `Double`, so it follows. A fuzz-free `FuzzyNumber` is also no longer carried forward: `make`, and arithmetic between two of them, now gives an `ExactNumber`. Merging the two classes, as #330 proposes, is left for 1.14.0.
  - **`ln(i)` materializes, and renders as `½i𝛑`** (#825). `ln(i)` simplifies to the three-term product i·𝛑·½, an `Aggregate`, which had no complex approximation, so `materialize` threw "logic error". `Aggregate` now combines the complex approximations of its operands, as `BiFunction` does for two, and `ln(i)` materializes to i·1.5707963267948966. Its `render` was the internal notation `{* i 𝛑 ½}`. **Every product now renders the same way**, whether it is a `BiFunction` or an `Aggregate`: an exact number first, then a surd, then `i`, then `𝛑`, juxtaposed as in mathematical notation, and then any other factors joined by a middle dot with no space around it, and no parentheses of the product's own. So `ln(i)` is `½i𝛑`, `π / 2` is `½𝛑` where it was `(𝛑 * ½)`, `i * π` is `i𝛑`, `i * 2` is `2i`, `π * √2` is `√2𝛑`, ½·√3·i·π is `½√3i𝛑`, and `(π + 1) * 2` is `2·(𝛑 + 1)`. A surd is a factor written with a root sign, `√`, `∛` or `∜`. **A cube root now renders as `∛`**, where it was `³√`, a superscript three before a square root: in a coefficient-first product, 2³√5𝛑 read as 2³·√5·𝛑, and it now renders as `2∛5𝛑`. `Notation.sCubeRoot` is now the same sign as `sCubeRootSign`, so a `Representation`, an `InversePower` and an expression all write it the same way. An `InversePower` fourth root renders as `∜` where it was "4th root of", and fifth and higher roots are unchanged. A coefficient of 1 is left out, as `Angle` does. A power is the one operator that puts parentheses around a product operand: `2 ^ (i * π)` renders as `(2 ∧ (i𝛑))`. Multiplication is commutative, so the reordering changes only the presentation. This is `render` alone: `toString` keeps its infix `*`, apart from the same parentheses around a product inside a power, and `toLatex` is unchanged. **`PlainGrammar` reads what `render` writes** (#831), so a rendered expression parses back to the same value: the middle dot is a times operator (in `Lexicon.times`, so the Mill takes it too); a root sign applies directly to an atom, so √2, ∛5 and ∜3 parse without parentheses, and a cube root is read in both its new form ∛ and its old form ³√; and a surd, `i` or `𝛑` juxtaposed with the factor before it is a product, so `½i𝛑` and `2∛5𝛑` parse. Only those three may follow without an operator, so `2 3` is still an error. Before this, an infix product such as `(𝛑 * ½)` parsed back and nothing else did; a new `RenderRoundTripSpec` checks the round trip. One case is pending: `½√3i𝛑` reads back as ½·√3·i·π, and √3·i simplifies to √-3, which times π materializes to NaN (#830, which is older than this release). Materializing `ln(i)` exactly, as an imaginary angle, is still not possible.
* Version 1.13.2 (rendering, hyperbolics): a patch release, binary compatible with 1.13.1 (MiMa passes against it with no filters) (#819). **No open issue is labelled bug**, and the last of the `question` issues are settled.
  - **A fuzzy number renders as the GUM says** (#203). `getQualifiedString` truncated the nominal value and chose its fuzz digits by a mask, so 3.14159 ± 0.0012 rendered as 3.1415(12) and Planck's exact constant as 6.6260701(5)E-34. It now follows JCGM 100:2008 (ISO/IEC Guide 98-3), §7.2.2 and §7.2.6: a Gaussian or Trapezoid shows its standard deviation as two digits, rounded to nearest, in `()`; a Box shows its half-width as up to two digits, rounded up, in `[]`, so 9.80665[35] renders as written; and the nominal value is rounded, never truncated, to the place of the last fuzz digit. **Rendered strings change**: 1.0(5) is now 1.00(50), 3.1415(12) is 3.1416(12), and a Trapezoid takes `()` rather than `[]`. A trailing `*` still means a Box of half a unit in the last place, so 1.0* is 1.00[5].
  - **`Hyperbolic.evaluate` works for a non-zero argument** (#814). It threw for every one, so cosh(x)² could not be materialized; it now delegates to `core`'s `sinh` and `cosh`.
  - **`Value.asJavaNumber` is built from `maybeInt` and `maybeDouble`** (#284), with unchanged results: a whole number is still an `Integer`. A new test checks the runtime class, which `shouldBe` could not, since Scala's `==` compares boxed numbers by value.
  - **The tan(π) comparison is symmetric** (#199): the asymmetry no longer reproduces, and the test asserts both orders.
  - **Every expected value in a test names its source** (#815): `Wolfram:`, `A&S:`, `OEIS:`, or `DERIVED:` for working a reader can check by hand.
* Version 1.13.1 (fixes after 1.13.0): a patch release, binary compatible with 1.13.0 (MiMa passes against it with no filters) (#811). **Six results change**, each from wrong, or from a throw, to right:
  - **x^(log_b x) is no longer simplified to b** (#801). The rule held only when x = b, so π^(log₂π) used to simplify to 2. It now evaluates to 6.62279161898604…, and e^(log_π e) to 2.39544382496002… (both derived with Wolfram). The correct identity, b^(log_b x) = x, is unchanged, and 2^(log₂π) is π.
  - **A concise Gaussian literal keeps its fraction and exponent** (#802). `fuzzyGaussian` used to drop both and read the bracketed digits as sigma itself, so 1.5(2) became Gaussian(1, 2). The bracketed digits are now units of the last decimal place, as the notation intends, and the exponent applies to both mean and sigma.
  - **A rational plus a square root is built as a quadratic root** (#789). `ExpressionAlgebra` now does this arithmetic as it builds an expression, so the golden ratio parsed from a program is `Root.phi` itself rather than the tree (1 + √5)·½, which materialized to a fuzzy `Real`; its conjugate is `Root.psi`, and (√3 + 1)(√3 − 1) is 2. Only a sum starts the folding, and simplification is unchanged, so a bare −√3 or 2√3 stays a tree. **Code that compared against the old tree shape will see the root instead**, because an `Expression`'s `==` compares representations.
  - **An exact number and a `Real` add and subtract in either order** (#805). 1 + Real(1/2) threw while Real(1/2) + 1 worked. `QuadraticSolution.add` also now declines an inexact addend rather than building a fuzzy base under an exact surd, so φ + γ materializes to 2.19524965365… (derived with Wolfram) where it used to throw.
  - **A number and an `Angle` add in either order** (#447). 1 + π now gives the same `Real` as π + 1.
  - **Negating a quadratic root gives a root** (#465), the other branch of the reflected equation, where it used to give a `Literal`. And `QuadraticRoot.branched` no longer copies the root's name onto the other branch (#466), so the other branch of the root named √3 is no longer also named √3.

  **Refactoring.** Mirrored pairs of match cases are written once, with the new `CommutativeTypes` extractor (#804), and an unreachable `Sum` case for a `Literal` and a `QuadraticRoot` is gone (#414). **The post-1.13.0 issue review** checked 351 open issues against the code. About thirty-five TODO and CONSIDER markers whose issues were already settled, or duplicated another, were removed or rewritten, each in its own commit naming its issue, and those issues were closed.
* Version 1.13.0 (precision, fuzz, grammars): a breaking release. It also carries 1.12.1, which was never published on its own. **In brief**, with the detail in the paragraphs below:
  - **Precision.** An algebra `Real` holds its value as a `Rational`, so γ keeps all fifty of its places and renders them (#689). An exact `Real` renders exactly (#738), and a repeating decimal is constructed by long division rather than searched for (#733).
  - **Fuzz.** A fuzzy number is never an `Int` or a `Rational` (#679, #682). The propagation rules were corrected: a fuzz finer than its `Double` (#666), the two routes to a product (#680), scaling (#710), the correlation term (#714), Rule 1's growth and its gate (#706, #743, #750). Equality now compares what a fuzz says rather than how it was written (#704), and a comparison across types keeps both uncertainties (#479).
  - **Grammars.** Plain text, LaTeX and the RPN mill all build through one typeclass, `MathAlgebra`, so one parse gives an `Expression`, a `Double` or rendered text (#774, #777, #780, #768). The mill and its parsers moved from `expression` to `algebra.grammar.mill`, and the last package cycle outside `algebra` and `expression.expr` is gone.
  - **Correctness.** `ln` of a negative terminates and materializes (#739, #740); `N`, `Z` and `Q` judge a value, not its nominal value (#694); dyadic arithmetic no longer depends on the order of its operands (#675); an `Expression`'s `equals` and `hashCode` agree (#724).
  - **What breaks.**
    - Removed: the fourteen deprecated members, `core.mill` (#760), `expression.mill` and `expression.parse` (#768), `Rational.renderConditional` (#273) and `QuadraticEquation.phiApprox` (#728).
    - Renamed: `core.numerical.Real` is `RealField` (#746), `renderExact` is `renderLossless` (#745) and `MonadicOperationLog` is `MonadicOperationLn` (#268).
    - Retyped: tolerances are now the opaque types `RelativeTolerance` and `AbsoluteMagnitude` (#744). That breaks source while staying binary compatible.

    MiMa's 353 filters, all inline in `build.sbt`, list every binary change against 1.12.0.

  **An algebra `Real` holds its value as a `Rational`** (#689). `algebra.eager.Real` was `case class Real(value: Double, fuzz: Option[Fuzziness[Double]])`; `value` is now a `Rational`. That is the one change, and everything below follows from it.

  **This is the representation 1.12.1 removed from `core`, and it is right here for the reason it was wrong there.** #682's invariant is that a `core.numerical` number carrying fuzz carries a `Double`, because in `core` the *shape* of a `Value` is the claim of exactness — `GeneralNumber.isRational` and `isInteger` test the shape and nothing else — so a fuzzy `Rational` asserts a precision nobody measured. `Real` keeps exactness in a separate field: `isExact` is `fuzz.isEmpty`, and the value's shape makes no claim at all. A `Rational`-valued fuzzy `Real` is therefore not a contradiction but a measurement held to as many places as were measured. The same representation is right in one place and wrong in the other, and the two now say so in each other's NOTEs.

  **γ keeps all fifty of its places, which is what the issue asked for.** `Real.apply(String)` routed through `NumberParser.parseNumber`, and that ends at `Number.apply`, where #682's invariant collapses value and fuzz into a Double-backed `Number` — so `Real.𝛾` arrived already truncated to seventeen digits while still carrying `AbsoluteFuzz(5.0E-51)`, a stated uncertainty thirty-five orders of magnitude finer than the value it sat on. The parser already had the pair before it folded them, so `core` grows one public entry point, **`BaseNumberParser.parseValueWithFuzziness`**, returning `Try[(Rational, Option[Fuzziness[Double]])]`, and `Real` takes the pair straight. Measured: `Real.𝛾.value` is 7215195811269160757581401126030030388026991699249/12500000000000000000000000000000000000000000000000, and γ² keeps a 99-digit denominator, because `realIsRing.plus` and `times` are literally `x.value + y.value` and `Rational` arithmetic is exact for free. **The value and the fuzz want different precision and that asymmetry is the point**: a value may need fifty significant figures, an uncertainty never needs more than two, so `fuzz` stays `Fuzziness[Double]` and only `value` moves.

  **The same entry point fixed a second truncation that had nothing to do with the constants.** The convention that a fractional part longer than fourteen places is uncertain in its last place lived inside `optionalNumber`, where only the `Number`-building path could reach it; so `Real("3.14159265358979323846")` got its fuzz but lost five digits on the way. That rule is now `fuzzinessOf`, read by both callers, which is the point of extracting it — a convention with two copies is a convention with two futures.

  **`negate` was discarding the operand's fuzz, and had been.** `Real.negate` read `Real(-value)`, which built a fresh `Real` from the negated number and let `Real.apply(Double)` invent a fuzz from the width of that Double's decimal form. Near enough in magnitude to pass unnoticed, but an invention rather than the operand's own uncertainty. With a `Rational` there is no decimal width to invent from, so the invention became *nothing at all* and −π² claimed to be exact — caught by `EagerSpec`'s "not provide an exact value i𝛑", a test whose name says it was watching for exactly this. Negation moves a value and cannot change how well it is known, so the fuzz is now carried, which is what `realIsRing.negate` always did.

  **And #394's cast finally fired.** `BinaryFunction.approximation` ended in `asInstanceOf[Option[eager.Real]]` under a TODO predicting a `ClassCastException`. `f` is `(Eager, Eager) => Eager` and nothing obliged it to return a `Real`. √2 is the case that found it: with `Real(2)` now presenting to `core` as an exact `Rational` rather than a `Double`, `Power` returns the exact `Complex(ComplexPolar(√2, 0𝛑, 2))`. The cast is gone — the result is asked for its own approximation, and `Complex.approximation` already narrows to the modulus when `isReal` and answers `None` when it is genuinely complex, which is the honest answer for a method typed `Option[Real]`.

  **Three visible changes, each measured rather than assumed.** `Real.toString` renders `value.renderLossless` rather than the raw `Rational`, because a `Real` is a real number that happens to be *held* as a rational: the Foucault length is 67.6514577348514, not 338257288674257/5000000000000. `renderLossless` is lossless either way — terminating decimal where there is one, including all fifty of γ's places, repeating form where there is one, the fraction only otherwise — so value and stated uncertainty finally agree. An exact 2 now prints as `Real(2)` rather than `Real(2.0)`. And **NaN is now reflexively equal to itself**: `Rational.NaN` is 0/0, equal to any other 0/0, and `RationalNumber(NaN)` and `core.numerical.Number(Double.NaN)` were already reflexive — `Real` was the lone IEEE-754 holdout, and only by accident, because it held a `Double`. `EqualityComprehensiveSpec` asserted the accident; it now asserts the library's actual rule.

  **`Eager(Constants.gamma)` and `Real.𝛾` are no longer the same number**, and that is the point rather than a casualty. The core constant is Double-backed — under #682 it must be — so converting it into the algebra yields seventeen digits carrying a stated uncertainty of 5.0E-51; `Real.𝛾` carries fifty. They differ by about 1E-17, which is thirty-three orders of magnitude outside the fuzz both of them claim, so the seventeen-digit one is simply wrong about itself. `CompositeExpressionSpec`'s three γ identities now name the algebra constant.

  **Not fixed here.** Rendering those fifty places to a user is #690, and nothing yet reads them back out: `render` still goes through `toFuzzyNumber`, which is a `Double`. The high-precision *leaf* now exists, which is what #690 was blocked on. (Reading them back out is done further down this entry, under #689's rendering item; #690 is the separate question of rendering a *product* of such constants.) φ is untouched and needs nothing — `QuadraticSolution.phi` is ½ + √(5/4), exact and algebraic already. And `core`'s own constants keep their Double backing, because the invariant that put it there is correct.

  **A binary break, hence 1.13.0 and not 1.12.1.** MiMa reports seven problems, all of them `Real`'s one field — constructor, `value`, `copy`, `copy$default$1`, `_1`, `apply` and `<init>$default$3` — and all in `number-algebra`; nothing else in the seven modules moved, which is the measurement that says the change really is as local as it claims. The filters are in `mimaSettings`, copied verbatim from MiMa's own output, to be retired whole once `previousRelease` passes 1.13.0. At that commit 4237 tests passed, 0 failed, 9 pending, 0 warnings — the same counts as the 1.12.1 entry below, no test added or lost.

  **And since 1.13.0 can take a break, it carries the backlog that was waiting for one** (the second half of #682). A breaking release is a window that closes on publication, so the things that had been deferred *because* they were breaking go in now rather than waiting for 1.14.0.

  **The fourteen deprecated members are removed.** Ten were deprecated in 1.11.0 when `Factor` became `Representation` — the `Factor` type alias and its companion alias, `Number.factor`, `NumberLike.maybeFactor`, `CoreContext.factorQualifies`, `BaseNumberParser.factor`, `GeneralNumber.alignFactors`, and `algebra`'s `Valuable.maybeFactor`, `Context.factor` and `Solution.maybeFactor`. The other four are older: `Rational.^` (1.2.1, superseded by `∧`, whose precedence is right), `Expression.apply(String)` (1.6.5), and `PiTranscendental` and `ETranscendental` (superseded by `Pi` and `E`).

  **Only one of them was load-bearing, and it was the one whose replacement could not be reached.** `Expression.apply(String)` backed both `Expression.fromString` and `ExpressionPrelude`'s `given Conversion[String, Expression]`, and each of those carried an `@nowarn("cat=deprecation")` with a comment explaining why the advice could not be followed: the `puremath` and `lazymath` interpolators it pointed at live in the `parse` module, which sits *below* `expression`. So the deprecation had been un-followable for seven minor versions by the only two callers it applied to. The body moves into `fromString`, the conversion is unchanged, and both suppressions go — along with three now-unused `scala.annotation.nowarn` imports and two more `@nowarn` annotations in the tests, each of which existed solely to tolerate one of these members.

  **`Rational.exceedsPrecision` is removed as dead.** 1.12.1's entry says it was "kept — it is public and tested, and removing it would break binary compatibility for nothing". The first half stopped being true in the same release: 1.12.1's own invariant removed its last caller, so by the time it shipped the only things naming it were its own definition and two comments describing what superseded it. With the window open the break costs nothing either.

  **`NumberSet.isMemberOfSuperSet` is removed, which is the second half of #682.** It was `maybeSuperSet forall (_.isMemberOfSuperSet(x))` — recursing into *itself* rather than into `isMember`, so it walked up to C, whose `maybeSuperSet` is None, and returned true for every value and every set. The super-set conjunct of `isMember` had therefore never decided anything, and `isMember` is now written as what it always was: `belongsToSetExclusively(x)`. Recursing into `isMember` would not have been the fix, since C, R, Q, Z and N are a partition into *exclusive* sets. `maybeSuperSet` stays — it records the chain, `NumberSetSpec` checks it, and its scaladoc now says nothing consults it.

  **Writing that test turned up a third member of #682's family, and it is older than either half.** Asserting the new `isMember` directly rather than through `memberOf` shows that **`N.isMember(Constants.pi)` is true**. `N.belongsToSetExclusively` is `x.asNumber flatMap (_.toBigInt) exists (_ > 0)`, and `Constants.pi.asNumber.toBigInt` is `Some(1)`: `toBigInt` reads the nominal value and ignores the `Radian` representation, so π looks like the natural number 1. Nothing noticed because `memberOf` searches `Seq(C, R, Q, Z, N)` and R matches first, so N is never asked. **Measured on the previous commit before being reported**, so it is not something the removal introduced — it is filed as #694 and recorded with `pendingUntilFixed` stating the correct answer, which is the one pending test the count below gains.

  **Two renames the window also pays for.** `MonadicOperationLog` becomes **`MonadicOperationLn`** (#268): its siblings are named for the operation they perform — Negate, Invert, Exp, Sin, Sqrt — and this one performs `ln`, not `log` to an arbitrary base; `MonadicOperationExp` sits directly above it and is its inverse, which the names now show. And `GeneralNumber.alignTypes` becomes **`alignValueTypes`** (#340): it sits beside `alignRepresentations`, and the two align different axes — that one moves both Numbers onto a common `Representation`, this one onto a common `Value` shape (Invalid, Double, Rational, Int). "Types" did not say which, and next to its neighbour it read as though it were the general case of it. 36 call sites between them, all inside `core`.

  **The other five rename issues are not what they look like, which is why only two are here.** #234 (`log` → `ln`) looked **already done** — both sites it names are already `ln` — but that reading was wrong and is corrected below. #369's `doLucas` is `private`, and #478 renames local variables in a test, so neither is a binary break and neither needed the window — both are done here anyway, below. #321 would rename `Multivariate` to `Algebraic`, which **collides** with `algebra`'s own `Algebraic`. And #286 is not a rename but a refactor — "rename Stack as ListMill *and extract* push, pop and isEmpty as Stack[Item]" — across two separate `Stack` case classes, `core.mill.Stack` over `CoreMillItem` and `expression.mill.Stack` over `Item`.

  **An inexact exponent now reaches the result** (#681, closing it, and #603 with it). Raising a number to an inexact power produced an answer that declared itself exact: the exponent's fuzz was not widened, not propagated, not approximated — it was dropped. `2 ∧ 0.5*` should be uncertain by about 3.5%, since 2^0.45 is 1.36604 and 2^0.55 is 1.46409 against √2 = 1.41421, and that is a large thing to lose silently.

  **The defect changed branches between being filed and being fixed, and #682 is why.** As filed, `Number("0.5*")` held the `Rational` ½, so `y.scale(PureNumber).toNominalRational` answered `Some(½)` and the exponent went into `power(x: Number, r: Rational)`, whose signature has nowhere to put an uncertainty. Under 1.12.1's invariant a fuzzy Number always holds a `Double`, so `toNominalRational` now answers `None` for *every* inexact exponent and they all arrive at the other branch — the one #603's TODO described as "not used". It is now the branch that matters, and the one that was wrong. Measured on the previous commit: `2 ∧ 0.5*` gave `1.4142135623730951 ± 5.0E-17` and `8 ∧ 0.333*` gave `± 5.0E-16`, which are not the exponent's uncertainty at all but the fuzz invented from the width of the resulting `Double` — twelve orders of magnitude too small, and the more insidious for looking as though something had been propagated. The issue's headline survives verbatim in the third case: `2 ∧ 2.0*` returned **an exact 4**, because `math.pow` gave the round Double 4.0 and `specialize` made an Int of it.

  **The arithmetic the fix needs was already written.** `FuzzyNumber.getPowerCoefficients` returns `(y, y·ln x)`, the generalized power rule's coefficients of δx/x and δy/y, and `composeDyadicFuzzy` already applies them — but only on the path taken when the *base* is fuzzy. Nothing was wrong with it; it was simply never reached when the base was exact. So the branch now asks `FuzzyNumber` for the answer, with the base's own fuzz (usually `None`) in the first slot and the exponent's in the second, and the second coefficient does the work: the relative fuzz of the result is `|ln x|` times the exponent's absolute fuzz. Measured: `2 ∧ 0.5*` is `1.4142135623730951 ± 3.5%`, which is ln 2 × 0.05 = 0.0346574 to twelve places, matching the hand calculation above; `8 ∧ 0.333*` is ln 8 × 0.0005 = 0.104%. An exact exponent still takes the other branch and still gives the exact root: `2 ∧ ½` is √2, `2 ∧ 3` is 8.

  **A second defect on the same line, worse than the one filed.** That branch read `x.toNominalDouble` — the base's *nominal* value, ignoring its `Representation`. `Number.pi` is `Number(1, Radian)`, so **`π ∧ 0.5*` answered an exact 1** where √π is 1.77245: not an uncertainty mislaid but the wrong number, and exact. Measured on the previous commit before being reported, so it is not something this change introduced. The base is scaled to `PureNumber` first now, which is also what makes a `Radian` or `NthRoot` base contribute its own conversion fuzziness.

  **And #234 was not done after all, which the audit above got wrong.** The two sites the issue names — `Number.ln` and `Field.ln` — really are already `ln`, each under a CONSIDER proposing the rename that had evidently happened without the comment being removed. But the issue's complaint is that `log` is being used for a natural logarithm, and reading only the lines it cited missed two members where it still was. **`object Number.log(x: Number): Field`** is the one that matters: its own scaladoc opens "Yield the natural log of x", and it sat in the same file as the instance method `def log(b: Number): Number`, which is log to base b — so within one class the bare name `log` meant two different functions depending on which side of the companion you were on. **`MathFunctions.log(y: Double)`** is the other, scaladoc "Computes the natural logarithm", and it is what `MonadicOperationLn` is built from; renaming it to `ln` finishes the thought #268 started one release ago. Both are now `ln`, with the private `logInt` and `logRat` beside them, and the two stale CONSIDERs are gone. The two-argument members — `ExactNumber.log(x, b)`, `GeneralNumber.log(b)`, `Real.log(x, y)`, `Expression.log(b)` — are log to a base and keep their name, which is the convention the library already follows everywhere else. `math.log` is Java's name for the natural log and is why the confusion exists; references to it are left alone.

  **The two renames that needed no window are done too** (#369 and #478), since the window is no argument either way for them. `Prime.doLucas` becomes **`hasNoSmallerOrder`**: the order of `a` modulo n divides c, and it is a *proper* divisor exactly when `a.pow(c/q) == 1` for some prime factor q of c — so the method says a's order is no smaller than c, and together with the `fermat(a) == 1` beside it in `Lucas`, which says the order divides c, it says the order is exactly c, which is to say a is a primitive root modulo n. That is the whole content of the Lucas test and `doLucas` named none of it. It is `private`, so there is no filter. And `CompositeExpressionSpec` now calls the expression under test **`target`** below the line where a TODO asked for it, as the tests above that line already did — 66 of the 75 tests there. The other nine keep their names for a reason the NOTE records: seven have two subjects rather than one, so `target` could name only half of each, and two declare no local value at all. Inputs and intermediate results are untouched: a test whose subject is `target` still has `x`, `inner`, `simplified` and `expected` saying what they are.

  **And the rename half of #286, which is the half that is a rename.** `Stack` becomes **`ListMill`** in both mill packages: it is a `Mill` backed by a `List`, and the stack-like thing is the *trait* it implements — `push` and `pop` are declared on `CoreMill`/`Mill`, so calling the one implementation `Stack` named the interface after the data structure and left the data structure unnamed. The other half of the issue — “extract push, pop and isEmpty as `Stack[Item]`” — **is done too.** `push`, `pop` and `isEmpty` are now declared once, on **`core.misc.Stack[A]`**, which `CoreMill` and `Mill` both implement at their own item types — and `iterator` goes with them, as the one member shared as an *implementation* rather than a contract. It needs nothing but `pop`, so `Stack` defines it concretely and neither mill carries a copy. `core.misc` is the home because it is the dependency-free utility layer and because `expression` has to be able to see it: the module graph is `core <- algebra <- expression`, so shared code belongs in the lowest module that needs it, which is the principle #396 settled on. Covariant return types do the rest — `CoreMill.push` still returns a `CoreMill` rather than a `Stack[CoreMillItem]` — so no caller changes.

  **It does need the window, though, which was worth measuring rather than assuming.** Adding a supertype looks like a pure addition, and for `pop` and `isEmpty` it is: MiMa passes both without comment. The other two members are not. `push` erases differently on each side — `push(Object)Stack` on the new trait against `push(CoreMillItem)CoreMill` on the old one — so MiMa reports an `InheritedNewAbstractMethodProblem` against `CoreMill` and again against `Mill`; and `iterator`, moving up to a trait that defines it concretely, takes its mixin forwarder with it, which is a `NewMixinForwarderProblem` on each mill, plus the trait initializer `CoreMill` no longer needs now that it has no `lazy val`. Five filters, copied verbatim from MiMa’s output, sit beside the rename’s. All five reach exactly one kind of user: somebody who wrote their own implementation of `CoreMill` or `Mill` against 1.12.0 and did not go through `ListMill` or `Empty`, since the library’s own classes get what they need from the compiler.

  **Extracting `iterator` fixed a defect that only the duplication could have produced.** `CoreMill` declared it `lazy val iterator`; `Mill`, the other copy of the same twenty lines, declared it `def iterator`. A `lazy val` memoizes, and `Iterable` asks for a FRESH iterator on every traversal, so `CoreMill` was a one-shot collection. Measured before the change: `CoreMill(a, b).toList` gave `List(b, a)` the first time and `List()` the second, and `.size` answered **0** for a two-element mill, where `Mill` answered 2 both times. One keyword apart, in two files that nothing compares. `Stack.iterator` is a `def`, with a NOTE saying why it has to be, and `StackSpec` pins repeated traversal of both mills. **The `var` went with the duplication.** Both copies wrapped an anonymous `Iterator` around one, under a comment asserting that “the entire concept of an iterator pretty much requires mutability” — which is false: `Iterator.unfold` carries the state, the `.get` each copy needed for the empty case goes too, and so does the obligation to keep `hasNext` and `next()` agreeing about emptiness, since the empty case becomes the `None` branch. A comment claiming something cannot be done is worth testing, especially one that was copied.

  **What is otherwise shared is the contract, not the implementation, and that distinction is the whole of #700.** `core.mill.CoreMill` and `expression.mill.Mill` are still near-duplicates, differing almost only in `CoreMillItem` for `Item`. Measured: before this commit, 232 differing lines between files of 352 and 398; after it, 230 between files of 329 and 375. Taking 23 lines out of each file moved the differing-line count by **two**, which says more about the metric than about the duplication — the lines that are the same are precisely the ones that do not count as differing. The evaluator itself, which is the bulk of both files, is untouched. Whether the two should become one parameterised mill, or whether one of them should be retired, was the question #700 held open — **answered by #760 below, which removes `core.mill`** — with #396’s finding as its input: the duplication is real and deliberate, caused by a deprecation pointing from `core` up at `expression` that no caller can follow. Worth recording for whoever answers it: **nothing in the library calls `core.mill`.** Outside its own package and its own tests the only references are two worksheets, `MillWorksheet.sc` and `MillParserWorksheet.sc`.

  **Reading the two mills for that extraction found a test that had been asserting nothing, in both copies.** `MillParserSpec`’s “parse: 73 24 <> -” wrapped its two assertions in `for (m <- result) yield { ... }` over a `Try`, so a failing `shouldBe` threw inside the comprehension, was caught by the `Try`, and became a `Failure` that nothing ever looked at. The test passed by not running. Both assertions were in fact false: the expected operator was `Add` where the parser produces `Subtract`, and in the `expression` copy the import was `core.mill.{Add, Swap}`, so an `expression` test was comparing `expression.mill` items against `core.mill` case objects — different classes in different modules, never equal whatever the operator. The copy that made the second mill brought the broken test along and then added a second fault to it, which is the duplication’s cost showing up in the tests rather than in the code. Both are now written straight, against each module’s own items. The new `StackSpec` is placed in `expression`, the only module that can see both mills, so that every case exercises the extracted contract twice, once through each implementation. (#760 then removed the other mill, so by the time 1.13.0 ships each case runs once; the spec still goes through a `Stack` reference, so it fails if `Mill` stops implementing the trait.)

  **`core.mill` is removed, and that is #700's third bullet answered** (#760). The package held a
  complete RPN mill -- `CoreMill`, `CoreMillExpression`, `CoreMillItem`, `MillParser` and
  `ShuntingYardParser`, **1032 lines**, with **447** more of specs beside it -- that was a
  near-duplicate of `expression.mill`'s, differing almost only in `CoreMillItem` for `Item`.
  **Nothing in the library called it.** Outside its own package and its own tests, the only
  references anywhere in the repository were two worksheets.

  **MiMa's output is the measurement that says the removal is self-contained**: 72 problems,
  every one of them a `MissingClassProblem` in `core.mill`, and `number-expression` reports none
  at all. Not one surviving signature in any module named a `core.mill` type, so the 72 filters
  are a list of what went and nothing besides -- which is a stronger statement than the grep that
  first suggested the package was unused, because it is made against the compiled 1.12.0 artifact
  rather than against import clauses.

  **The two worksheets are re-pointed rather than dropped**, which is the library's own
  convention: `MillWorksheet.sc` now uses `expression.mill.{Expression, Mill}` and
  `MillParserWorksheet.sc` uses `expression.parse.MillParser`. That is also the check. The
  `worksheets` module compiles every `.sc` file in the repository (#684), so the claim that the
  two mills were interchangeable for this purpose is verified rather than asserted, and the
  translation turned out to be mechanical: `Mill.parse` for `CoreMill.parse`, `Option[Expression]`
  for `Option[CoreMillExpression]`, and `.value` untouched, because both traits declare
  `def value: Number` on the same line of their respective files.

  **Both of the defects #700 found were in the copy that has gone**, which is the argument for
  removing this one rather than the other: `CoreMill` memoized `iterator` in a `lazy val`, so a
  second traversal of a mill saw nothing, and its `MillParserSpec` asserted nothing at all. A copy
  that nothing calls is a copy that nothing checks, and it had drifted accordingly.

  **`core.misc.Stack` stays, now with one implementation.** It was extracted to stop two mills
  diverging and there are no longer two, but it is the honest statement of what a mill is
  underneath, and the obligation runs the other way now: anything that would be a second mill has
  a contract to implement rather than a file to copy. `StackSpec` loses its `CoreMill` half and
  still goes through a `Stack` reference rather than a `Mill` one.

  **`core.mill` leaves the package graph**: 21 packages become **20** and 66 edges become **62**,
  those four being `mill` to `inner`, `numerical`, `parse` and `misc`; the three known cycles are
  untouched. 4292 tests (4358 - 66, the whole of the three deleted specs), 0 fail, 9 pending.
  One casualty worth noting: `project/PackageGraph.scala` and the architecture doc both used
  `core.mill.MillParser` as THE worked example of why the graph is read from bytecode rather than
  from imports -- it named nothing from `core.parse` or `core.inner` and depended on both. That
  example is now marked as a record of how things stood when the check was written, and #652's
  implicit-conversion case carries the point instead.

  **A repeating decimal is constructed now, not searched for** (#733, closing it).
  `Rational.findRepeatingSequence` factorised the denominator, derived candidate period lengths
  from a table of the first hundred primes' reciprocal periods, rendered about 1000 digits of the
  quotient and looked for a pattern of each candidate length. It inherited a limit from every step
  of that, and measured on the previous commit it failed for 1/49 and 1/121 (prime powers were
  never candidates), 1/9999 (a period of four digits, `0.<0001>`), 1/257 (`getPeriods: not yet
  implemented for: List(1, 2, 2, 2, 2, 2, 2, 2, 2)`) and anything outside `Int`. It is now long
  division, recording each remainder: the first remainder to recur marks the cycle, so the
  division ends for every rational, with no factorisation and no search.

  **One limit remains, and it is stated rather than stumbled on.** A period can be `d - 1` digits
  long, so `Rational.MAX_REPEATING_DIGITS` is 1000 -- the number of digits the old search had to
  work with, so nothing that rendered before is refused now -- and a longer period is reported as
  "the period of 1/999983 is longer than 1000 digits". The bound is exact, and tested at both
  sides of it: 1/24001 has a period of exactly 1000 and is constructed; 1/2003 has 1001 and is
  refused. Every expected period is DERIVED in the spec as Wolfram's `MultiplicativeOrder[10, d]`.

  **The third parameter goes, and the issue said to keep it.** It was the denominator's prime
  factors, which long division never reads, and an unread public parameter is a lie in the API;
  `MAX_PRIME_FACTORS`, which only bounded that factorisation, goes with it. Two MiMa filters,
  verbatim. The private `getPeriods`, `expandProducts` and `testSequence` go too: 115 lines of
  code out of `Rational.scala` for 28 in, not counting scaladoc.

  **A terminating expansion is still a `Failure`, which the issue would have changed.** The issue
  wanted `Try` kept only for the cap, and the first version of this change returned `0.8` for 4/5.
  The suite said no: `renderLossless` renders terminating decimals through `BigDecimal`, which
  gives Planck's constant as `6.62607015E-34`, and the plain expansion gave it with thirty-three
  zeros in front. Three tests in three modules caught it. **One test changed for the right
  reason**: the speed of light in furlongs per fortnight, `2518256647200000/1397`, has a period of
  42 (1397 = 11 · 127) that the search never found, so it rendered as `\frac{...}{1397}`; it is
  now `1802617499785.\overline{254115962777380100214745884037222619899785}`, every digit DERIVED.

  `docs/architectureAndPlanning/RepeatingDecimalLimitations.md` described the old design and is
  rewritten. Two of its examples had been wrong all along: it gave 1/137 as `0.00<72992700>`,
  where `RationalSpec` asserts `0.<00729927>` (137 is coprime to 10, so there is no pre-period),
  and the period of 1/541 as 20, where it is 540. Nine more cases take their expected period from
  `Prime.reciprocalPeriods` (OEIS A002371), a source independent of the division.

  **Checking that table against Wolfram closed #387 as well.** All 67 entries were right, but 67
  was the trouble: the table is indexed by `hundredPrimes` and stopped at 331, the 67th prime, so
  `Prime(541).reciprocalPeriod` was `None` simply because 541 had no entry, and `PrimeSpec`
  asserted the `None` under a CONSIDER. The 33 missing entries are added, DERIVED as
  `MultiplicativeOrder[10, p]`, and a test now requires an entry for every one of the hundred;
  541's is 540, and 547, the 101st prime, is still `None` as the scaladoc says it should be. The
  table stays a lookup rather than becoming a computation, because a `Prime` can be any size and
  the order of 10 is found by up to `p` multiplications.

  **And measuring #733 found a lossless rendering that lost digits** (#764, closing it). When no
  repeating form can be given and the value does not terminate, `renderLossless` fell back to a
  private `asString`, which gave `n/d` only up to an "arbitrary limit of one hundred thousand" on
  the denominator and otherwise 41 digits and an ellipsis. So `1/99991` rendered as `1/99991` and
  `1/100003` as `0.000009999700008999730008099757007289781...`, which `Rational.parse` rejects --
  the method's one guarantee, broken on the far side of a threshold that had nothing to do with it.
  The last resort is now `n/d` whatever the denominator, `asString` is gone, and a test parses the
  rendering back for 1/99991, 1/100003, 1/102001 and 1/999983. #733 made the case rarer -- before
  it, any denominator over 100,000 whose period the search missed came out truncated -- but it did
  not cause it. One test had been asserting the defect: `ValueSpec`'s "valueToString 2" pinned
  1/524287 (2¹⁹ − 1, period 74898) as the 41 digits and ellipsis, which `Render.renderValue` passed
  on flagged as an EXACT rendering. It now expects `1/524287`. 4316 tests (4292 + 24), 0 fail,
  9 pending.

  **`findRepeatingSequence` no longer calls a value of `Rational` an error** (#765, closing it).
  A zero denominator gave `Failure("zero denominator")`, but `Rational`'s domain includes it, and
  every renderer already said so: `1/0` renders as `∞`, `-1/0` as `-∞` and `0/0` as `NaN`. Now
  `n/0` gives `∞` or `-∞`, the strings `renderLossless` uses, and `0/0` is a `Failure` that names
  NaN and is decided before any division starts. Nothing rendered differently, because
  `renderLossless` deals with both before it calls the method; the method is public, though, and
  on its own it was wrong. The test "fail for a zero denominator" had pinned the old answer for
  `1/0` and is replaced by one for each case. Measured on the way: `1/2003` in LaTeX is
  `\frac{1}{2003}`. 4317 tests, 0 fail, 9 pending.

  The probe found two more places where infinity and NaN were spelt inconsistently, and both are
  fixed here. **`toString` gave `∞` for `1/0` but `-1/0` and `0/0` for the other two**; it now
  gives `∞`, `-∞` and `NaN`, the same as `renderLossless`, and the two tests that had pinned
  `-1/0` and `0/0` now expect those. **LaTeX passed the Unicode `∞` and a bare `NaN` straight
  through**, which MathJax tolerates and `pdflatex` does not: a `Rational` now renders as
  `\infty`, `-\infty` or `\text{NaN}`, the named constant `Infinity` as `\infty`, and
  `LaTeXParser` reads `\infty` back as `Infinity`, so the rendering round-trips. The Unicode
  spellings `∞`, `-∞` and `NaN` are now `Notation.sInfinity`, `sMinusInfinity` and `sNaN`
  wherever the code wrote them out, and the LaTeX spellings are `LatexRenderer.latexInfinity`,
  `latexMinusInfinity` and `latexNaN`: Unicode in `core`, LaTeX with the LaTeX renderer. This
  is the start of #766, which asks the same of every mathematical symbol.

  **Every symbol the library writes is declared once, in `Notation`** (#766, closing it). About
  a hundred string literals across all six modules -- the constants 𝛑, 𝜀, 𝜀ⁱ, 𝛗, 𝛙, 𝛾, ½, °
  and ∅; the operators √, ∛, ∜, ³√, ∧, ±, · and ≈; the superscripts; the vulgar-fraction table;
  and the ohm -- now refer to it. The bold and italic mathematical letters stay as they were, so
  nothing renders differently. The split follows the one made for infinity: `Notation` holds what
  the library *writes*, `LatexRenderer` holds the LaTeX for it (`\pi`, `\mathrm{e}`, `\varphi`,
  `\psi`, `\gamma`, `\cdot`), and what a parser merely *accepts* -- the Greek π, "pi", "PI",
  "Radian", U+2212, the en dash, × and ÷ -- stays with the parser that accepts it.
  `Representation` had its own `sPi`, `sE`, `sEi` and `sDegree`; they move (four MiMa filters),
  and its `sPiAlt*` spellings stay with `apply`. Ideally the parsers' alternatives would all live
  in `parse`, but core's and expression's parsers sit below it; #768 is about that.

  Three things changed on the way. **The named constants' LaTeX was their Unicode names**: `Pi`
  gave 𝛑, `E` gave e, `Half` gave ½, `Root.phi` gave 𝛗 and `EulerMascheroni` gave 𝛾. They now
  give `\pi`, `\mathrm{e}`, `\tfrac{1}{2}`, `\varphi`, `\psi` and `\gamma`, and `LaTeXParser`
  reads each back -- it now accepts `\varphi`, `\gamma` and `\tfrac`, which the renderers already
  wrote. **`ExpressionParser.pi` mapped only its last alternative**: in
  `"pi" | "𝛑" | ... | "π" ^^ { _ => "pi" }` the `^^` binds more tightly than `|`, and `number`
  repeated the strings to cover for it (the CONSIDER of #476); `e` had the same shape. **A
  triple-quoted unicode escape matched nothing it meant**: Scala does not process `\u` in a
  triple-quoted string, so `"""\uD835\uDED1"""` was twelve characters, not 𝛑, and the test that
  parsed those twelve characters as Pi had pinned the defect; it now asserts that they do not.
  **The ASCII names are in `Notation` too**: the letters e and i as the library writes them
  (`sELatin` and `sI`), and the function names sin, cos, sinh, cosh, ln, exp, log, atan and rec,
  which the expression functions, the mill, `LazyFunction` and the LaTeX parser all spelled out.
  `sELatin` sits beside `sE`, the italic epsilon a `NatLog` representation writes: one constant
  with two spellings, recorded in `Notation` rather than resolved here.

  **The LaTeX of a function or an operator was not LaTeX.** `UniFunction`'s renderer was
  `s"$uni.f(${uni.x.render})"`, which interpolates the whole `UniFunction` followed by the text
  ".f(", and `BiFunction`'s wrote the function's name -- "*", "∧", "log" -- between operands
  grouped in braces, which LaTeX does not show. They now write `-x`, `\frac{1}{x}`, `\sin(x)`,
  `a + b`, `a \cdot b`, `a^{b}` and `\log_{b}(a)`, parenthesizing an operand that binds less
  tightly than its operator, and `LaTeXParser` reads `\cdot`. Behind that, `Expression`'s renderer
  sent any composite that is not eager, such as pi plus e, to `render`, so it came out as "(𝛑 +
  e)"; it now goes to the function's renderer. No test pinned any of this output.

  The diagram gains `expression.mill → core.inner` and `algebra.util → core.inner`, both
  downward. Found on the way and filed: #769, a terminating decimal reaching LaTeX as
  "6.62607015E-34"; and #770, `Constants.sPhi` and `sGamma` sharing their names with the
  symbols.

  **Core accepts the Greek π now** (`Representation.sPiAlt3`). `Number.parse("2π")` left the π
  unparsed, and `Representation("π")` was `PureNumber`, while the expression and LaTeX parsers
  both read it as pi; the test that pinned `PureNumber` now expects `Radian`. 4326 tests, 0 fail,
  9 pending.

  **The spellings the parsers accept are declared once, in `Lexicon`** (#772, closing it; step 1
  of #768). Where `Notation` holds what the library writes, `core.inner.Lexicon` holds what a
  parser reads: pi as 𝛑, π, "pi" or "PI"; e as 𝜀 or "e"; minus as "-", U+2212 or the en dash;
  times, divide, power, the square root, and the product of units. Each set begins with
  `Notation`'s spelling. `core.parse.Spellings.anyOf` turns a set into a parser, trying the
  longest spelling first; it is in `core.parse` and the sets in `core.inner`, because `core.inner`
  already depends on `core.parse`. `Representation`, `NumberParser`, the expression parser, the
  mill's `Item` and `MillParser`, `LaTeXParser` and `UnitsParser` all draw on it now, where each
  had written its own list. The lists had drifted: the expression parser did not take "PI", which
  core did, and now does. `Representation.sPiAlt0` and `sPiAlt2` go into `Lexicon.pi` (two MiMa
  filters); "Radian", the name of the unit, stays as `sPiAlt1`, in `radianSpellings`. The
  LaTeX-only alternatives stay with `LaTeXParser`. The diagram gains `parse → core.parse` and
  `top → core.parse`, both downward. 4331 tests, 0 fail, 9 pending.

  **The LaTeX grammar no longer knows what it builds** (#774, closing it; step 2 of #768). It
  is `algebra.grammar.LaTeXGrammar[E]`, beside the LaTeX names in `LatexRenderer`, and every
  action calls a `MathAlgebra[E]`: numerals, the eight constants, sum, product, power, negate,
  reciprocal, the square root and six functions. The syntax stays in the grammar: a difference
  is a sum with a negation, a quotient or `\frac` a product with a reciprocal, `\tan` a sine
  times the reciprocal of a cosine. Decisions about `Expression` go into its instance,
  `expression.expr.ExpressionAlgebra`: which numerals become Zero or One, the square root as
  `Power` with ½, and trigTransform. `LaTeXParser` is now that grammar with that instance, and
  its API is unchanged. The two `LaTeXParserException` throws for an unknown function or
  operator were unreachable and are gone, since each alternative now maps to its own action. A
  second instance, in `LaTeXGrammarSpec`, writes each parse as a prefix expression, which tests
  the grammar's structure with no `Expression` involved. The diagram trades `parse → algebra.eager` and
  `parse → algebra.util` for `parse → algebra.grammar`. 4342 tests, 0 fail, 9 pending.

  **Plain text is the infix grammar's second surface syntax** (#777, closing it).
  `expression.parse.ExpressionParser` turned out not to build an `Expression` at all. It built a
  sequence of tokens, typed by an `Expression` trait of its own, and nothing read them. It is
  replaced by `parse.PlainParser`, which is `algebra.grammar.PlainGrammar[E]` with
  `ExpressionAlgebra`: + and −, × and ÷, a right-associative power, parentheses, and Lexicon's
  numerals, pi and e. It builds through the same constructors as `LaTeXParser`, beside which it
  now sits, so "pi / 2" and `\frac{\pi}{2}` build the same `Expression`. It is not in
  `expression.parse` because a parser there that builds an `Expression` would merge that
  package's cycle with `mill` into `expr`'s cycle with `algebraic`. `SurfaceSyntaxAgreementSpec` checks that pair by pair. A leading minus binds
  looser than a power here, so -2^2 is -(2^2). LaTeX does not yet (#776), and that disagreement
  is recorded as pending. A numeral core cannot read, such as "1e3", is a parse failure, not an
  exception. The token types go, and so does `ArithmeticParser`: a copy of
  `core.parse.ExpressionParser[T]` with its three numeric objects, which #396 left behind and
  which nothing used. That is 47 MiMa filters, all in `number-expression`. 4325 tests, 0 fail, 10 pending: the
  count falls with `ArithmeticParserSpec`, and the new pending test is #776's.

  **`MathAlgebra` is used as the typeclass it is shaped as** (#780, closing it). The grammars
  take it as a `using` parameter, and `Expression`'s companion declares
  `given MathAlgebra[Expression] = ExpressionAlgebra`, so `LaTeXParser` and `PlainParser` are
  just `LaTeXGrammar[Expression]` and `PlainGrammar[Expression]`. An `Expression` has one
  canonical algebra. A `String` has one for each surface syntax, so it has no `given`, and its
  instances, such as the tests' `PrefixAlgebra`, are passed explicitly. `ExpressionAlgebraSpec`
  interprets a program written once against `MathAlgebra`, the golden ratio, as an `Expression`.
  What the typeclass form is for (renderers to each syntax, an instance from a field, and the
  round-trip law) is #781. 4329 tests, 0 fail, 10 pending; no MiMa filter.

  **A leading minus binds looser than a power in LaTeX too, and an unreadable numeral fails
  rather than throws** (#776 and #779, closing both). LaTeX read -3^2 as (-3)^2 = 9. Its
  negation took an atom, and the power then took the negation. It is now -(3^2) = -9, the
  usual convention and what plain text already did, so the two surface syntaxes agree.
  SurfaceSyntaxAgreementSpec's pending test passes and is now an ordinary one. Three tests had
  pinned the old reading, one in `LaTeXParserSpec` and two (`puremath` and `lazymath`) in
  `ExpressionParserSpec`. They now carry the correct values, each with a NOTE. Separately,
  `LaTeXParser.parse("1e3")` threw `CoreExceptionWithCause` out of `parse`, because core wants
  "1.0e3" and `Eager.apply` throws. QuantityParser's fallback to NumberParser on `NoSuccess` was
  never reached. Such a numeral now fails to parse, as in `PlainGrammar`. With a % or degree
  suffix it is `invalid`, as an unreadable percentage already was. The two grammars now read the
  unsigned numeral with one lexer, `Numeral`, and LaTeX's copies of the digit and exponent rules
  are gone. 4333 tests, 0 fail, 9 pending.

  **A program written once against `MathAlgebra` is rendered, evaluated and parsed back** (#781,
  closing it). A `Program` is a value polymorphic in the algebra, `[E] => MathAlgebra[E] => E`.
  `PlainRendering` and `LaTeXRendering` interpret it as text in each surface syntax, inserting only
  the parentheses the precedence needs: a difference and a quotient are recovered from a sum with a
  negated operand and a product with a reciprocal one. `MathAlgebra.fromField` builds an eager
  instance from a typelevel `algebra.ring.Field` plus the elementary functions, and
  `MathAlgebra.double` is that instance over `Double`, with NaN for i. The round-trip law, that
  parsing the rendering of a program gives the program, is checked for both syntaxes against the
  tests' `PrefixAlgebra`, and, since the grammars are generic, `SurfaceSyntaxAgreementSpec` checks a
  subset of the programs as `Expression`s. For the law to be total, `PlainGrammar` now reads the
  functions and the constants in their `Notation` spellings. 4345 tests, 0 fail, 9 pending; no
  MiMa filter.

  **The dependencies are current, and `algebra` is declared rather than inherited** (#784,
  closing it). Nothing in the library imported spire. It was on core's dependency list for one
  thing it supplied transitively, typelevel's `algebra`, at 2.8.0, while cats was at 2.13.0. `algebra.ring` is used by
  core's cats package, by `algebra.eager` and by `MathAlgebra.fromField`. `algebra` is now
  declared at `catsVersion`, which moves it to 2.13.0, and spire is gone, from the build and from
  the published POM. **That is the break a user could feel**: anyone who used spire only because
  Number brought it now has to declare it. Updated:
  - scalatest 3.2.20, scalacheck 1.20.0, scala-parser-combinators 2.5.0 and Matchers 1.1.1;
  - logback-classic 1.6.8 (test scope only), config 1.4.10, JUnit Jupiter 6.1.3 and
    jupiter-interface 0.20.0, the library and the plugin together;
  - sbt 1.12.15, sbt-pgp 2.4.0 and sbt-scoverage 2.4.5;
  - the unused `nScalaTimeVersion` is removed.

  Left alone on purpose:
  - Scala stays on the 3.9.0 LTS, although 3.10.1 is out.
  - tasty-query stays at 1.9.0, which has to match the Scala version (#645).
  - sbt 2 is a migration, not an update.
  - `docs/build-strict.sbt` is a stale experiment, at version 1.3.6 on Scala 2.13 and 3.7.3.

  4345 tests, 0 fail, 9 pending; no MiMa filter, and nothing else moved.

  **`Rational.isDecimal` answers the question its name asks** (#742, closing it). It asked whether
  2 OR 5 divides the denominator, so it said `true` for 1/6, 1/12 and 1/15. It also said `true`
  for infinity, whose denominator is 0, which 2 divides. It now divides out every 2 (one shift)
  and every 5, and asks whether 1 remains. That gives the true answer without factorising, so
  #85's objection to the original does not return. Infinity and NaN are now `false`.
  `toBigDecimal` tests infinity first, so it still throws for infinity as before. For the rest,
  its exact division, which #689 made the real test, can no longer be reached with a
  non-terminating expansion. This is a change of meaning, not of signature, so MiMa sees nothing.
  It belongs in a breaking release all the same. Four tests are new and one #689 test changed
  its expectation. Four of those five fail against the old predicate; the fifth guards against
  the new one refusing a true decimal. 4349 tests, 0 fail, 9 pending; no MiMa filter.

  **`Constants`' decimal strings are named for what they hold** (#770, closing it). `sPhi`,
  `sGamma`, `sG` and `sBoltzmann` are now `phiDigits`, `gammaDigits`, `gDigits` and
  `boltzmannDigits`. Everywhere else an s-name is a symbol the library writes, and `Notation.sPhi`
  and `Notation.sGamma`, the bold phi and the italic gamma, had the same names as two of these.
  A wildcard import of both objects was ambiguous, and a reader could not tell which was meant.
  `Notation`'s NOTE asking for imports by name is now a pointer to the new names. Thirty-six lines in
  eight files, nearly all tests; the one main-code caller outside `Constants` is `Real.𝛾`.
  4345 tests, 0 fail, 9 pending; four MiMa filters, one per name.

  **`Rational.renderConditional` is deleted, not retyped** (#273, closing it). The issue asked
  whether it should return `Option[String]` instead of `(String, Boolean)`. Measuring its callers
  settled it: both passed `true`, so it always returned `(renderLossless, true)`. An `Option` would
  always have been `Some`. `Rational.render` is now `renderLossless`, and its `toString` fallback,
  which could not run, is gone. `Representation.renderRational` pairs `renderLossless` with `true`
  itself. Beside it, **#360 is declined**: `NumberLike.asNumber` stays `Option[Number]`, because every
  caller in main code goes on to use a method only `Number` has. Its CONSIDER is now a NOTE that
  records the decision. 4345 tests, 0 fail, 9 pending; one MiMa filter.

  **The golden ratio's formula is written once, in `Program`** (#786, closing it). `Program.golden`,
  (1 + √5) · ½, and `Program.goldenConjugate`, (1 − √5) · ½, are now in main code. `MathAlgebra.phi`
  and `psi` have defaults that run them, so `fromField`'s own two copies of the formula are gone.
  So are the tests' copy in `Programs` and a third, private copy in `ExpressionAlgebraSpec`. An
  instance overrides the default only where it has a better representation: the renderers write
  the symbol, and `ExpressionAlgebra` keeps the exact roots `Root.phi` and `Root.psi`. That override
  is a second definition, so it is now tested against the programs, by value. Measuring it answered
  the issue's open question, and the answer is no: as an `Expression`, the program neither
  simplifies to `Root.phi` nor materializes to its exact `QuadraticSolution`. It materializes to a
  fuzzy `Real`, which is #789. The exact agreement is pending on #789, holding the correct value.
  4347 tests, 0 fail, 10 pending; no MiMa filter.

  **The RPN grammar is generic, and the mill has moved down to `algebra`** (#768 step 3). The mill
  used to evaluate to a small tree of its own, `mill.Expression` (`TerminalExpression`,
  `MonadicExpression` and `DyadicExpression`). `Expression.parse` then converted that tree into a
  real `Expression` with a private method. Now `Mill.evaluate[E]` takes a `MathAlgebra[E]`, as
  `PlainGrammar` and `LaTeXGrammar` do. `evaluate[Expression]` builds the `Expression` directly,
  and the same mill gives a `Double` through `MathAlgebra.double` or text through
  `PlainRendering`. The tree and the conversion are deleted. An operand item is now
  `Operand(Number)` where it was `Expr(mill.Expression)`. Evaluation is a left-to-right fold with a
  stack of `E`, replacing a recursion that pushed intermediate results back onto the mill as items
  and needed two of #394's casts. **Two changes in what it builds**:
  - `chs` is a negation, where it used to be a product with -1.
  - A malformed mill is reported by one `MillException`, which says which operator lacked operands.

  The mill, `Item`, `MillParser` and `ShuntingYardParser` now need only `core` and `MathAlgebra`,
  so all four moved into one package, `algebra.grammar.mill`. `expression.mill` and
  `expression.parse` no longer exist, and the cycle between them, the last one outside `algebra`
  and `expression.expr`, is gone from `packageGraphKnownCycles`. The mill specs moved with the
  code and read values through `MathAlgebra.double` and structure through `PlainRendering`.
  Expression's `mill/ExpressionSpec` duplicated `ShuntingYardParserSpec`, which absorbed its
  operator cases. UnitsParser, the last grammar that builds its result directly, is #793.
  4486 tests by testAll's total, 0 fail, 10 pending; 71 MiMa filters, all for the classes that left `expression`.

  **Three bugs, fixed before the window closes** (#694, #740, #675). Two of them change answers a
  caller can see, which is why they went into a breaking release rather than after it.
  - **#694: `N`, `Z` and `Q` judged a number by its nominal value.** They asked `isInteger`,
    `isRational` or `toBigInt`, which read the stored value and ignore the representation. So `N`
    claimed π (`Number(1, Radian)`), e and √2; `Z` claimed -π; `Q` claimed π/2; and e⁰ (1) was put
    in `Z`. They now ask of the value in `PureNumber`, as `R` already did, through
    `NumberSet.plain`. `memberOf` had hidden most of this by trying `R` first.
  - **#740: `ln` of a negative real now materializes**, to `ln 2 + iπ`, where it threw a logic
    error. `UniFunction.approximationComplex` matched on a complex operand and gave up on
    anything else, so a function from a real to a complex never reached it, though `Ln` itself
    computed the right value. It now applies the function and keeps the result when it is complex.
  - **#675: a pair of `Value`s is composed at the join of its representations.**
    `doComposeValueDyadic` chose from the first operand and pulled the second down to it, so
    `Int(3) + Double(2.0)` gave `Int(5)` and `Double(2.0) + Int(3)` gave `Double(5.0)`. It now
    starts at the narrowest of Int, Rational and Double that both reach and widens only on
    failure, as before. No existing test moved, because `GeneralNumber` normalizes the result
    above this level; the defect was latent, of the kind #665 was until it wasn't.

  #789, the fourth bug planned for this pass, was tried and taken back out. Keeping `1 + √5`
  exact needs `Sum` to admit a `SquareRoot` beside a `PureNumber`, and folding it early stops 6
  tested structural simplifications from happening, such as `(1 + √3)(-1 + √3) = 2` (18 with
  `-√5` folded too). The findings are on the issue, and its `pendingUntilFixed` stands.
  4492 tests by testAll's total, 0 fail, 9 pending; no MiMa filter.

  The same CONSIDER appears in both files, which is how the duplication announced itself: #286 is the `core` copy and #396 was the `expression` one.

  **A fuzz can no longer be finer than the `Double` it is written in** (#666, closing it). A `FuzzyNumber` kept the fuzz it was given at the magnitude where it was created, and arithmetic that moved it to a much larger magnitude left that fuzz untouched: adding two exact integers to a fuzzy double moved the value from about −6.8 to about 740558 while the fuzz stayed at `AbsoluteFuzz(1.7E-14)`, which at 740558 is some 7000 times finer than one ULP. **Additive associativity failed** — correctly, and on the fuzz rather than on the arithmetic, since `(a+b)+c` and `a+(b+c)` round at different points and land on adjacent doubles, a legitimate difference that a fuzz that narrow cannot call the same number.

  **`FuzzyNumber.apply` now floors every fuzz at half an ULP of its value**, in the same place that #682's invariant already forced that value to be a `Double` — which is what makes one line enough, since every fuzzy number in `core` is built there. A `Double` says nothing about where in its own interval the true value lies, so a fuzz narrower than half the spacing of the doubles claims to know something the representation threw away. It is a **floor, not a model**: each operation's own error analysis sits on top of it and is what produces anything wider. Style and shape are preserved, so a relative fuzz stays relative and only its magnitude rises; zero, infinite and NaN values are left alone.

  **The evidence is four assertions that were records of the defect**, each re-measured rather than relaxed, each of them a record of the defect rather than a casualty of the fix: γ parsed from 50 decimal places claimed `AbsoluteFuzz(5.0E-51)` and now states half an ULP, 5.55E-17; φ's 104 places claimed 5.0E-105 and now state 1.11E-16; `sin` of a value near π reports a threshold confidence of 0.0933 where it claimed 0.1316, because a wider fuzz is less sure of being distinguishable from zero; and a render test that asked for a fuzz too small to display had to move from 100.0 to 0.5, because at 100.0 the floor now forbids it.

  **That is option 3 of the four #689 lists, done generically rather than by restating two constants.** #689 asked for a fuzz that does not disagree with its value by thirty-five orders of magnitude, and every Double-backed fuzzy value now satisfies that, not only γ and φ. What #689 wants beyond it is a *capability* — a value shape that can hold fifty true digits, which is neither a `Double` nor a `Rational` — so the issue stays open for that, narrowed to it.

  **The law that was switched off for #666 still does not pass, and that is the finding rather than a disappointment.** `RealAlgebraicInstancesLawSpec` had its fuzzy generator branch removed with a NOTE pointing here; putting it back, the **additive** laws now hold — which is the floor doing its work — and the **multiplicative** ones fail intermittently, on seeds rather than every run. Never on width: `466539 ?== FuzzyNumber(466539.00000000006, AbsoluteFuzz(3.79E-10))` has a fuzz six times the gap, and `FuzzyNumber(7.50511555737922E10, AbsoluteFuzz(154330.7454806264)) ?== FuzzyNumber(7.505115557379222E10, AbsoluteFuzz(154330.74548062644))` has one a billion times the gap. What differs is the *shape* of the two sides — an exact Int against a FuzzyNumber, or two fuzz magnitudes differing in their last bits — and `Eq` compares those literally. **An earlier version of this paragraph attributed that to #680. It is not #680**, which is fixed below and changed neither branch: `CatsKernel.fuzzEq` is structural equality over kind, shape and magnitude, so what both law specs are asking for is an `Eq` that compares the *quantity*. Both branches stay out for that reason, and both NOTEs now say so with the measurements.

  **A multiplication states its fuzz in relative space, an addition in absolute space, and both routes to a product now agree** (#680, closing it, and #333 and #334 with it). Multiplying the same two numbers by the two available routes left the fuzz in two different styles: `doMultiply` relative, `multiply(Field)` absolute. The quantity was the same — a relative 0.5 of a value of 2 is an absolute 1.0 — so this was never an arithmetic error, but it is a difference a caller sees, and the obvious thing a caller does with two fuzz values is compare them with `==`, which said they differed. Three tests restored under #677 needed a `normalize(_, relative = false)` call for no reason but this.

  **The computation was already right; it was the result that was being rewritten.** `Fuzziness.combine` takes `relative = !op.absolute` and calls `doNormalize` on each operand first, so a multiplication really is performed in relative space and an addition in absolute space, converting whatever it is handed. What `multiply(Field)` did afterwards was the problem: it is `doMultiply(n).normalize`, and `GeneralNumber.normalize` ended by calling `FuzzyNumber.normalizeFuzz`, whose only job is to force the style absolute — under a CONSIDER (#333) asking why. The answer is that it should not, and that line is gone. Addition had always agreed between its two routes only because `combine` leaves it absolute anyway, so the forcing was a no-op there. `normalizeFuzz` itself stays, for a caller that wants the absolute form.

  **Three shapes of fix were measured before one was chosen, and the choice was not a close call.** Forcing one canonical style everywhere — absolute, in `FuzzyNumber.apply` beside #666's floor — broke 42 tests, all style-only with the arithmetic intact, and two of them said why it was wrong: `"1.00(1)E+02" did not include substring "%"`, and `"3.111(31)"` where `"3.1111323022281687±1%"` was expected. The style *is* the rendering contract, since `Fuzziness` does not carry the value and so an absolute fuzz cannot render itself as a percentage. Preserving the operands' own style instead broke 14. Writing the result in the space its operation was performed in — which is what the code already believed it was doing — broke **4**.

  **A product of zero was producing `RelativeFuzz(Infinity)`, and nobody had asked.** Relative space has nothing to say at zero: the ratio is undefined. Measured before the change, `0±0.1 × 2±0.1` gave an infinite relative fuzz, and `1E-200±1E-210` squared — which underflows to zero — gave `RelativeFuzz(2.0E-10)`, a relative precision asserting that the underflowed product was exactly zero. That one case now propagates in absolute space, with coefficients `(y, x)`, which is just the first-order rule `d(xy) = y·dx ⊕ x·dy`: `0±0.1 × 2±0.1` is `AbsoluteFuzz(0.2)`, exactly |2| × 0.1, in either order and against an exact 2.

  **The renderer's threshold meant two different things, which #680 made visible.** `render` tests `f.wiggle() > 1E-16`, but `RelativeFuzz.wiggle` returns a dimensionless ratio while `AbsoluteFuzz.wiggle` returns a magnitude in the value's own units — one literal cannot be both, which is what the CONSIDER on that line (#334) suspected. Harmless while every product carried an absolute fuzz; the moment products became relative, `e × 2` rendered as `5.43656365691809*` — "too small to show" — rather than `5.436563656918090(1)`. The comparison is now made on the absolute form. Of the four failures above, two were that, and the other two are assertions that simply move: `FuzzyNumberSpec`'s `AbsoluteFuzz(1.5, Trapezoid(0.25, 0.5))` becomes `RelativeFuzz(0.75, …)` and `FoucaultSpec`'s `AbsoluteFuzz(1.3530291546970281)` becomes `RelativeFuzz(0.02)`, the same uncertainties written the other way.

  **#479 is half answered and stays open on the other half.** Its CONSIDER says a `CompositeExpressionSpec` assertion enshrining `RelativeFuzz(0.1, Box)` "should be AbsoluteFuzz"; #680 says relative is right for a product, so the CONSIDER is wrong on style — and a NOTE that previously agreed with it is corrected. What survives is the magnitude: `Real(2.0 ± AbsoluteFuzz(0.1)) × 2` is 5% relative, so the answer is `RelativeFuzz(0.05)`, and it measures `RelativeFuzz(0.1)`, twice as wide. The coincidence that hid it is that the input's *absolute* 0.1 reappears verbatim as the result's *relative* 0.1. It is on neither route #680 fixed — `algebra.eager.Real` has a `times` of its own, reached here through `Expression` — so the `pendingUntilFixed` now states `RelativeFuzz(0.05)` and #479 keeps the magnitude question.

  **A gap this opened into view, which the paragraphs below then close: #702.** With #680 settled, `NumberLawSpec`'s fuzzy branch was measured a third time and its failures split cleanly in two. The multiplicative identities fail on style and always will, because #680 makes a value's style depend on the last operation applied to it — `x * one` is a product and `x` is whatever it was — which is the `Eq` question above. Additive associativity fails on **magnitude**: `-263656246.94069247898164231611477523042` against `-263656246.940692473251003001461322`, same style and same fuzz, differing by 5.7E-9 where the stated fuzz covers 3.6E-9. #666's floor bounds one result by its own representation and does not accumulate, because a dyadic operation contributes nothing for its own rounding where a monadic one does — `MonadicOperation` declares `val fuzz: Option[Int]` and `DyadicOperation` declares no such member. That is #702. **That last reading of the counterexample is wrong and is corrected below**: the two sides were not one number stated with too narrow a fuzz, they were two different numbers, and the cause was #707. The gap in `DyadicOperation` is real and was found by looking here, which is all the credit this paragraph can claim for the diagnosis.

  **#702 is fixed, in the same release that found it: a dyadic operation now states its own rounding** (closing it). `MonadicOperation` declares `val fuzz: Option[Int]` and `Fuzziness.monadicFuzziness` convolves `createFuzz(op.fuzz)` in beside the input fuzz propagated through the derivative; `DyadicOperation` declared `functions` and `absolute` and nothing else. So a product or a sum came out as precise as its operands said it was and no less, which is not true of any arithmetic done in double precision. `Fuzziness.dyadicFuzziness` is the dyadic counterpart of `monadicFuzziness`, and `FuzzyNumber.composeDyadicFuzzy` now calls it.

  **The unit is IEEE 754's, and it is deliberately not the one the monadic operations use.** The standard model of floating-point arithmetic is that, under round-to-nearest, the five operations IEEE 754 requires to be *correctly rounded* — `+`, `−`, `×`, `÷` and `√` — satisfy fl(x op y) = (x op y)(1 + δ) with |δ| ≤ u, where u = 2^−53 = 1.1102230246251565E-16 is the unit roundoff. A sum and a product therefore cost exactly one u, which is what the new `UnitRoundoff` and `Fuzziness.createRoundingFuzz` say; `math.pow` is **not** on that list — the standard recommends a faithfully rounded `pow` and requires nothing — so `DyadicOperationPower` costs two. `Box` is the shape for the same reason `halfLastPlace` gives: a rounding is not a measurement, and δ lies somewhere in [−u, u] with no reason to prefer the middle. The existing `DoublePrecisionTolerance` stays at 1.6E-16, which is one whole relative ULP and 1.44 times u, because the monadic operations it scales are transcendental functions whose error bounds are estimates in the first place, where an exactly rounded operation can say exactly what it costs. The difference is visible, not notional: on u, `1 + π` renders `4.14159265358979300[38]`, and on 1.6E-16 it renders `...00[48]`. **The two `fuzz` members share a name and an `Int` and do not share a base**, so each names its own factory in its scaladoc, `UnitRoundoff` carries the contrast, and `OperationsSpec` pins it.

  **Two guards the issue did not ask for, each of them put there by a failing test.** Written exactly as filed the change breaks 17 tests; with the guards, 7, and all seven are assertions that move. First, **an exact result stays exact**: `composeDyadic` works in the representation the operands share, so `FuzzyNumber(1) + 2` is the `Int` 3 and nothing was rounded. The term is owed only where a `Double` was actually written — because the arithmetic was done in one, or because an operand's fuzz means `FuzzyNumber.apply` will widen the result to one, which is itself the rounding. The new `Value.isDouble` asks that, and it is **not** `maybeDouble(_).isDefined`, which is true of every branch. Second, **a negligible term is left out altogether rather than convolved**: `Fuzziness.*` normalises the shape to `Gaussian` on its way to the three-tier rules, including in the cases where it then discards the smaller term, so convolving a machine-precision `Box` into `RelativeFuzz(0.75, Trapezoid(0.25, 0.5))` returns `RelativeFuzz(0.32, Gaussian)` — the same uncertainty re-expressed, but #680 established that the shape is part of the rendering contract, so a term that changes nothing must change nothing.

  **What this does not yet do, measured rather than assumed: a chain still does not accumulate.** A hundred successive multiplies of a value whose fuzz sits at #666's floor give `RelativeFuzz(1.2560739669470203E-15)` — the same figure as before this change, and the same as after five multiplies. `applyRules` is why. Rule 1 scales the larger of two near-machine terms by √2, which drives the total up for four or five steps; Rule 2 then freezes it, because a term one tenth the size of the running total is dropped. Rule 2 is right about one combination — in quadrature such a term adds under 0.5% — and wrong as a per-step rule, because **negligibility is not closed under repetition**: a hundred of them add √(1 + 100/100), which is 41%, not 0.5%. Wilkinson's bound for a product of n + 1 numbers is γ_n = nu/(1 − nu), linear in n for the worst case and √n·u for the probabilistic one, and the library's own `Box ⊗ Box → Trapezoid` convolution gives both — support growing linearly, σ as √n — wherever it is allowed to run. The model is right now; the rules sitting on top of it are what stop it, and that is #197's territory rather than #702's, filed as #706.

  **#702 landed, and the law it was found by still failed — because that law's cause was somewhere else entirely** (#707, closing it). With #702 in, `NumberLawSpec`'s `Real` branch was put back and measured a fourth time. The **additive** laws now pass, every run; every remaining failure is **multiplicative** and of one shape — `Real(887.6071178026477 ± RelativeFuzz(5.633122920845831E-17, Box))` against `Real(887.6071178026477 ± AbsoluteFuzz(5.0E-14, Box))`, where 5.6E-17 of 887.6 is 5.0E-14. Same value, same uncertainty, different style: the `Eq` question, which is #704, and now the only thing keeping that branch out. So the split recorded above was right about its two halves and wrong about what the additive one was.

  **The counterexample was two different numbers, not one number stated too precisely.** The recorded shape is `Real(1E9 ± 0.001) + WholeNumber(960618) + RationalNumber(-382124/40895)`. The exact sum in ℚ is 40934284090986/40895; the two groupings gave 20019212173119452255777/20000000000000 and 625600380409982883/625000000. **Neither is the exact value**, and they differ by 1.1E-11 — which is far *inside* the `AbsoluteFuzz(0.001)` the operand already carried, so it was never a magnitude failure and no amount of fuzz would have made it one. What differed was the arithmetic. Converting an exact `WholeNumber` or `RationalNumber` to a `Real` went through a `Double`: `-382124/40895` arrived as `-9.34402738721115`, while `(b+c)` converted at a magnitude 10^8 larger arrived as `960608.6559726128` — the same fifteen digits, bought at a different place — so the **grouping decided where the truncation landed**. #702 could not have fixed this and never touched it: `realIsRing.plus` adds two `Rational`s and calls `Fuzziness.combine` directly, reaching neither `composeDyadicFuzzy` nor `dyadicFuzziness`.

  **It is a leftover from #689, in four places and two families, and each one also declared the truncated value exact.** Since a `Real` holds a `Rational`, both source types can hand over their value whole; until now none of them did. `Real.scala` has the two `Convertible` givens, whose scaladoc still said the conversion "assumes that the `Real` type represents a numerical value with support for double-precision" — true before #689 and not after. But `Number.+` does not use those: it calls `b.convert(a)`, which is `Structure.convert`, so the two sites that actually produced the failure are `RationalNumber.convert` and `WholeNumber.toReal`, and those stated it more baldly still — `Real(r.toDouble, None)`, a truncation with an explicit `None` fuzz, so a value that had lost digits presented itself as exact with no record that anything was lost. All four now pass the `Rational` straight through, and the `None` is finally the truth about the result. **`Convertible[Real, Angle]` is deliberately left alone** and now says why: an `Angle`'s value is a multiple of π and has no exact rational form, so the `Double` is the honest representation there and `Real.apply(Double)` gives it the fuzz that says so.

  **A green property run means nothing until you ask how often it ran.** Both law specs take ScalaTest's default `PropertyCheckConfiguration`, which is `minSuccessful = 10`, and a restored fuzzy branch is one draw in eleven — so most properties never saw a fuzzy value at all. `RealAlgebraicInstancesLawSpec` therefore looked about 90% green both before #702 and after it (9 runs in 10, then 18 in 20), and an earlier reading of this took those for evidence that the branch could come back. At `minSuccessful = 200` **both** commits fail one to three laws every run, varying by seed. The measurements quoted in the two paragraphs above were all made at 200, and `NumberLawSpec`'s NOTE now says to raise it before believing the spec about a branch it samples thinly.

  **Equality compared how a fuzz was WRITTEN, not what it said** (#704, closing it). #680 makes a value's style depend on the last operation applied to it — a product is stated in relative space, a sum in absolute — so `x * one` and `x` carried the same uncertainty in two notations, and `algebra.eager.Real.eqv` was `Success(a == b)`, case-class equality over `value` and `fuzz`. Of a value of 887.6071178026477, `RelativeFuzz(5.633122920845831E-17)` and `AbsoluteFuzz(5.0E-14)` are the same quantity — 5.63E-17 of 887.6 **is** 5.0E-14 — and `==` said they differed. `Fuzziness.sameQuantity` asks the question that was meant: it converts both to absolute space at the value and compares, so `Eq` now compares the quantity while `==` still compares the representation. That is the division #670 drew for `Angle`, where `==` compares representatives and `eqv` compares points.

  **The issue named three places and was wrong about all of them, which is the part worth recording.** It is one I wrote, from reading rather than measuring. `CatsKernel.fuzzEq`, whose `case _ => false` it called "the whole bug", had **no production callers at all** — only its own definition and two law checks of itself. The `core` counterexample it quoted, an exact `466539` against a `FuzzyNumber(466539.00000000006, AbsoluteFuzz(3.79E-10))`, **passes today**: `realEq` reaches `GeneralNumber.isSame`, and `FuzzyNumber.isSame` is `fuzzyCompare(n, confidence) == 0`, which already compares quantities. And the defect it did not name, `Real.eqv` in `algebra`, is the one the law spec actually ran. Two minutes of grep and one run of the quoted counterexample moved the fix to a different module; the issue is amended with the measurements beside the original text.

  **A tolerance would have been the natural fix and would have broken `Eq`'s own laws.** "Equal if within epsilon" is not transitive: three magnitudes spaced just under epsilon make the neighbours equal and the ends unequal, so the ring laws would have passed by breaking the equality they are stated in terms of. The library's own convention supplies the alternative — `HISTORY`'s #689 entry says a value may need fifty significant figures where an uncertainty never needs more than two — so both magnitudes are **rounded to a canonical six significant digits and then compared exactly**. Rounding is a function, so equality after it is an equivalence relation whatever precision is chosen.

  **Six digits, and the reason is measured.** The only noise to absorb is the relative/absolute round trip, which divides and then multiplies by the value and so is not an identity in floating point. Over 20000 pairs the two routes agree exactly 85% of the time and otherwise differ by between 1.23E-16 and 2.02E-16 relative — one or two ULPs, exactly what IEEE 754's standard model predicts, and not the 1E-12 a first, coarser bucketing suggested. Six digits puts the rounding quantum eleven orders above that, while still distinguishing uncertainties far more finely than any of them is ever reported to. **A finer rounding is less safe, not more**, since the chance that two neighbours straddle a boundary grows as the quantum shrinks: at 17 digits, 2756 of those 20000 pairs disagree.

  **`fuzzEq` and `fuzzPartialOrder` are deleted rather than repaired, because neither could be repaired where it stood.** A `Fuzziness` carries no value to be relative to, so at that type an absolute and a relative fuzz are not comparable at all and `case _ => false` was the only honest answer available. They were lawful — structural equality always is — and checking them said nothing, which is what the two `checkAll` lines in `CatsKernelLawSpec` had been doing. Four MiMa filters, each instance appearing twice, once on the `CatsKernelInstances` trait and once on the object that mixes it in.

  **The law spec can no longer demonstrate the fix, so `RealEqLawSpec` does.** It checks `EqTests[Real].eqv` at 500 evaluations over a generator that draws each of seven values in five guises — absolute, relative via `x * one`, exact, nudged by two ULPs, and a chain spaced 6E-6 apart — because `Eq`'s laws are about pairs and triples that are EQUAL, and a generator of unrelated values satisfies them by never colliding. Its `Cogen` is built from `Fuzziness.canonicalFuzz`, which is public for exactly that reason: a `Cogen` that told two `Eq`-equal values apart would build functions that do not respect `Eq`, and antisymmetry would fail for a reason unconnected to the code. Swapping the canonical rounding for a tolerance of the same width and re-running breaks **antisymmetry**; transitivity still passes, since violating it needs one particular ordered triple that 500 draws do not find. The deterministic statement is in `FuzzinessSpec2`, which pins that two magnitudes 6E-6 apart are not the same quantity.

  **The payoff is real and smaller than expected: the multiplicative IDENTITIES now pass, and `Real` still cannot go into `NumberLawSpec`'s generator.** Putting it back leaves two failures, and neither is about equality. `consistent remove` and `consistent division` compare `div(a, b)` against `times(a, reciprocal(b))`, and for `Real(905.3124821405427 ± AbsoluteFuzz(5.0E-14)) / WholeNumber(174495)` the first gives `AbsoluteFuzz(5.0E-14)` and the second `RelativeFuzz(5.5229548897612455E-17)` — 2.9E-19 of the result against 5.0E-14, wider by the divisor. That is the operand's own absolute fuzz carried across a division that shrank the value with nothing scaling it, the shape of #679 one level up; measured over 4000 random pairs it needs an exact operand, since two `Real`s never disagree. And additive associativity fails about two runs in three with the two sides differing in SHAPE and in the fourth significant digit — `Trapezoid(5.0E-14, 5.0E-13)` against `Gaussian(2.9011491975882014E-13)` — because convolution is associative and `applyRules` is not: its three tiers branch on the ratio of the two terms, so the two groupings meet different ratios. That is #706's territory. Both are written into the spec's NOTE with their counterexamples.

  **An earlier version of this work said the additive laws passed every run, on the strength of two runs.** They do not; it is about one in three. The same spec has now been measured six times and failed for a different reason each time, five of them since fixed, which is why the NOTE lists the reasons rather than the conclusion.

  **Scaling a `Real` by a pure number left its absolute fuzz exactly where it was** (#710, closing it, and the first of the two failures above). `Real.*(Rational)` was `copy(value = value * factor)(None)`: `copy` carries `fuzz` across unchanged while `value` moves, so the result claimed a precision it did not have, or disclaimed one it did, wrong by the scale factor in either direction. `Real(100 ± AbsoluteFuzz(1.0))` — one per cent of its value — scaled by 1000 still claimed ± 1.0, now one part in a hundred thousand; scaled by 1/1000 it still claimed ± 1.0 against a value of 0.1, **an uncertainty ten times the number**. The `Int` overload is the same line, since `Scalable` defines it as `*(Rational(factor))`.

  **It is correct for a relative fuzz, which is how it survived.** A relative fuzz is scale-invariant, so carrying it unchanged across a scaling is exactly right, and `Real(100 ± RelativeFuzz(0.01)) * 1000` was always `Real(100000 ± RelativeFuzz(0.01))`. Only the absolute case is wrong — and since #680 a value's style depends on the last operation applied to it, so whether this bit depended on the history of the operand rather than on anything visible at the call site. A `Real` built from a `Double` gets an absolute fuzz from `Fuzziness.fuzzForDouble`, so the defective case was the common one.

  **The fix is to delete the special case rather than to repair it.** Scaling by a pure number *is* a multiplication, and `realIsRing.times` already states a product's fuzz correctly, so `*(factor)` is now `realIsRing.times(this, Real(factor))` and there is no second rule to keep in step with the first. The issue proposed scaling the magnitude by `|factor|` instead, and named `Fuzziness.scaleTransform` as machinery written for it; that was wrong, and is corrected on the issue — `scaleTransform` is the power rule, which multiplies magnitude *or* tolerance by k, right for an absolute fuzz under scaling and wrong for a relative one. **0 of 4255 existing tests move**, which is the measurement that says the two routes were meant to agree all along. `Angle.*` and `InversePower.*` both delegate to this method and were both wrong before it; `Solution` and `Algebraic` scale by `Rational` only where no fuzz can be present, and `WholeNumber` and `RationalNumber` are exact by construction, so the trait's other implementations needed nothing.

  **With it in, the multiplicative laws pass in full.** `div(a, b)` and `times(a, reciprocal(b))` now give the same fuzz where they differed, which is what found the defect: `MultiplicativeGroup[Number].div` takes this route whenever the divisor is exact (`Number.scala:610`), and for `Real(905.3124821405427 ± AbsoluteFuzz(5.0E-14)) / WholeNumber(174495)` both routes now say `RelativeFuzz(5.5229548897612455E-17)`. Measured at `minSuccessful = 200` across three runs with `Real` restored to the generator, every multiplicative law passes; additive associativity still fails about one run in three, and **#706 is now the only reason left** to keep `Real` out. **Both of those claims are now withdrawn** — see #718 below: the generator they were measured through drew an exact `Real` about half the time, so the multiplicative laws were passing on values that carry no fuzz, and "one reason left" was a conclusion drawn six times from a measurement that could barely see the case. Not a duplicate of #479, which is that a product through the ring route comes out twice as wide as the arithmetic allows — the right quantity computed wrongly; here the fuzz was not recomputed at all.

  **A `Trapezoid` carried its own scale, and nothing rescaled it** (#712, closing it). Converting a fuzz between relative and absolute space multiplies or divides the magnitude by the value, and `RelativeFuzz.absolute` and `AbsoluteFuzz.relative` carried `shape` across unchanged. For `Box` and `Gaussian`, which take their scale from the magnitude passed to `wiggle` as `l`, that is right. `Trapezoid(a, b)` held two absolute half-widths, and its magnitude is their sum -- so after a conversion the object contradicted itself: `RelativeFuzz(6.181873512592988E-5, Trapezoid(2.131650750341064E-5, 4.050222762251924E-5))`, whose half-widths do sum to its magnitude, became `AbsoluteFuzz(1.7900499999999998E-4, ...)` carrying the same half-widths, a stated support of 6.18E-5 against a stated magnitude of 1.79E-4.

  **It was live on the most ordinary path in the library: a sum that follows a product.** Since #680 a product is stated in relative space, and `Box` times `Box` is a `Trapezoid` whenever `applyRules` reaches Rule 3; every addition then converts its operands to absolute space through `Fuzziness.combine`. `(1.2345 x 2.3456) + 7.6543` reported `AbsoluteFuzz(3.91357634162979E-5)` where the arithmetic gives **8.178136304603065E-5** -- too small by 2.09x, and reproducible exactly from the stale half-widths, since `Trapezoid(2.1316E-5, 4.0502E-5).sigma` is 2.6425E-5 and that in quadrature with the addend's 2.8868E-5 is the figure printed. Rendering moved too: the product rendered `2.895643[26]` and now renders `2.895643[77]`.

  **The fix makes `Trapezoid` SCALE-FREE rather than teaching the conversions to rescale it**, which was Robin's call and is the larger of the two answers. It records only the ratio `a / b`, and every method takes the scale as `l`, exactly as `Box` and `Gaussian` already did -- so there is no longer any shape parameter for a conversion to leave behind, and the class of defect is removed rather than centralised. Build one with `Trapezoid.ofHalfWidths(a, b)` and read them back with `halfWidths(l)`; `sigma` takes `l` where it used to be a `val`, and it was the **only** reader of `a` and `b` that carried scale, the other two being the pure ratio `a / b`. The class's own scaladoc had proposed the opposite refactor -- giving `Box` and `Gaussian` their own scale, which is #257's CONSIDER -- and that would have spread the defect to every shape instead.

  **Four sites scaled a magnitude, and the first fix moved two of them.** `absolute`, `relative`, and `transform` on each of the two classes; `transform` is the monadic derivative path, which multiplies the magnitude by `f'(x)`. Correcting only the first two made the pipeline internally inconsistent and dropped `TopSpec`'s `e^{e^e-1}` fuzz by a factor of 68, from 6.25E-15 to 9.24E-17 -- a number that looked plausible, sitting at #666's half-ULP floor, and was wrong. **That is the argument for the scale-free form rather than a shared helper**: with four copies of one rule, a fix that moves three of them is a worse state than one that moves none.

  **Two assertions moved, neither a casualty.** `FuzzyNumberSpec` pinned `AbsoluteFuzz(1.5, Trapezoid(0.25, 0.5))` -- a trapezoid of support 0.75 carrying a magnitude of 1.5 -- which was a record of the defect; the shape is now simply unchanged by the conversion, because it holds no scale. And `TopSpec`'s `e^{e^e-1}` moves one ULP, 6.2528727236020995E-15 to 6.252872723602098E-15, because the same sigma is now reached through a ratio rather than two half-widths and rounds differently. A `Trapezoid` also prints its ratio rather than its half-widths, which one `toString` assertion records.

  **The uncertainty of every product carried a correlation term, in the one branch that promises independence** (#714, closing it). `Variance.convolution` combines two relative standard deviations into the relative standard deviation of their product, and it read `math.sqrt(x * x + y * y + x * y)`. **Its own scaladoc, directly above it, gave the right formula** -- `σ²(XY)/(XY)² = σ²(X)/X² + σ²(Y)/Y² + σ²(X)σ²(Y)/(X²Y²)`, whose third term is `x²y²` -- and so did `Gaussian.convolutionProduct`'s, which spells out Goodman's `Var(XY) = X̄²σ²(Y) + Ȳ²σ²(X) + σ²(X)σ²(Y)` in full. The formula was therefore written down twice and implemented in neither place. The doc called the code "an approximation of the full formula", but `x·y` is not an approximation of `x²y²`: for relative uncertainties much smaller than one it is the same order as `x²` and `y²` while `x²y²` is negligible, so the term that was dropped was the small one and the term that replaced it was large. `x·y` is in fact the **ρ = ½** case of the correlated formula `x² + y² + 2ρxy`, sitting in the branch selected by `independent = true`; the `else` branch, `sigma1 + sigma2`, is the ρ = 1 case and was always right.

  **It overstated every product in the library, by up to 22.5%.** `√(x²+y²+xy) / √(x²+y²+x²y²)` is maximised at `x = y`, where it is `√(3/2)` = 1.2247; at `x = 10y` it is 4.8%. There is one call path -- `convolutionProduct` is called only from `RelativeFuzz.*`, and since #680 every product is stated in relative space -- so this is the stated uncertainty of every multiplication the library performs.

  **And it was the second, non-rule cause of multiplicative non-associativity recorded on #706.** The exact formula says precisely that `1 + f² = (1 + x²)(1 + y²)`: the operation is conjugate to multiplying `1 + σ²`, and multiplication is associative, so the correct form is associative and commutative for free and exactly. Replacing `x²y²` by `x·y` destroys that identity and nothing weaker survives it. Measured over 20000 random triples under two generators, with both copies of Rule 2 disabled so that only the model was being asked: `times` moves from **17767 σ disagreements, worst ratio 1.174210**, to **0 of 20000, worst 1.000000**, which is where `plus` already sat. The traced triple 1.2345, 2.3456, 7.6543 went from 2.8498373719395844E-5 and 3.1835457650899344E-5 for the two groupings to agreement at 2.66926616E-5, the hand-computed quadrature 2.6692661687878837E-5. **This does not close #706**, whose own subject is the rules, and which remains open: the rules are the other half and are untouched here.

  **Four assertions moved, and a fourth copy of the defect was pinned in the tests.** `FuzzinessSpec2` asserted `0.02646` in two separate tests, each with a comment spelling out `sqrt(0.01² + 0.02² + 0.01×0.02)` -- the defect written out longhand and checked. Both now read 0.0223616. `FuzzinessSpec`'s `1.250(2) * 4.00*` moves from `0.0020580412706533817` to `0.0017552306591062802`, and that one was verified rather than re-pinned: decomposing `old² − new²` as `xy − x²y²` recovers `x = 1.600E-3` and `y = 7.217E-4`, which are exactly `0.002/1.25` and `(0.005/4)/√3`, so the operands are untouched and only the third term moved. The `wiggle` assertions below it are all expressed as multiples of `r` and did not move at all; the single absolute one among them moves by the same ratio, 0.852861. **No MiMa filter**: the signature is unchanged and only the arithmetic moved.

  **Rule 1 multiplied a chain's fuzz by √2 at every step, where the right growth is √n** (#706, closing it). `Fuzziness.applyRules` Rule 1 read `Left(large * simpleDoubleFuzzFactor)` — scale the larger magnitude by √2 — whenever the smaller of the two was below the double-precision floor. `large · √2` is exactly `√(a² + b²)` **when a = b**, so the rule was quadrature with the equal case hard-coded and then applied to every pair whatever its ratio. Repeated, it is **exponential**: σ(n) = σ·(√2)ⁿ. Measured with Rule 2 switched off to unmask it, a chain of multiplies on a `Real` at #666's floor grows by exactly 2⁵ per ten steps — 1.6E-15 at 10, 5.12E-14 at 20, 1.6777E-9 at 50 and **0.0563 at 100**.

  **The freeze that #706 was filed about was the symptom, and Rule 2 was not the cause.** Rule 2 capped the run-away, which is why a hundred multiplies cost no more than ten. Switching each rule independently separates them: turning Rule 1 off takes multiplicative σ disagreements over 20000 triples from **11281 to 59** and the worst ratio from 1.414214 to 1.003918, while turning Rule 2 off barely moves them (11281 → 11342) and makes addition four times worse, because more pairs then fall through to Rule 1. Rule 2 is asked first in the code, so it had been intercepting most of what Rule 1 would otherwise mangle — which is why no earlier experiment pointed here.

  **The fix is quadrature, not deletion, and that distinction is the whole of it.** Rule 1 exists to stop shape promotion: its own constant's scaladoc says so, and a full convolution turns `Box ⊗ Box` into a `Trapezoid` and then a `Gaussian` on the first two operations, which is the rendering churn #680 rejected. Deleting the rule gets the arithmetic right and the shapes wrong. `Left(rootSumSquares(small, large))` gets both: measured against deletion it gives **identical** σ figures — 59 and 1.003918, 2568 and 1.009921 under the law spec's own distribution — with *more* exact structural matches (12612 against 11744) precisely because the shape no longer churns.

  **The accumulation is now the textbook one.** The same chain measures `u·√(n + 1)` at every mark from n = 1 to n = 100 — 7.071E-17, 8.660E-17, 1.0E-16, 1.2247E-16, 1.6583E-16, 2.2913E-16, 3.5707E-16, 5.0249E-16 — and 5.0249E-16 is √101 × 5E-17. That is a per-step variance of ¹⁄₁₂(1E-16)², the variance of a `Box` of half-width 5E-17, accumulating in quadrature: the probabilistic model of §2.6 of Higham that #706 cites, reached with Rule 2 still in place. Rule 2 is **kept** — it is right about a single application, its bound is tight at 1.004938 against the 0.499% predicted, it is #197's resolution, and with Rule 1 no longer inflating its measured cost over a hundred chained operations is one term in 101, about 0.5%.

  **Six assertions moved, every one of them narrower.** The clearest is `FuzzyNumberSpec`'s own #702 test: two operands at `UnitRoundoff` multiplied together combine **three** independent perturbations — the two operands and the multiplication's own rounding — and in quadrature that is `u√3` = 1.922962686383564E-16, which the test now asserts both symbolically and as a figure. The old rule applied √2 twice and gave exactly `2u`, too wide by 2/√3 = 1.1547. `NumberSpec`'s `cos(2/3)` returns to `1.28E-15`, its pre-#702 value, which is **not** the machine term going missing: the difference was exactly √2 from one step where the magnitudes were far apart, and the operation's own term is discarded here by **Rule 2** — UnitRoundoff against 1.28E-15 is a ratio of 11.5 to 1 — which is Rule 2 doing the job this change deliberately keeps it for. `E * 2` renders `[12]` for `[14]` in two specs, `TopSpec`'s `e^{e^e-1}` narrows by 0.7488 as the longest chain in the suite and its two groupings still agree, and `FuzzyNumberSpec`'s `sin π` **threshold confidence rises**, 0.0933 to 0.1308, that being the one inverse quantity in the set: a narrower fuzz is more confident of being distinguishable from zero.

  **And the gate on that rule was 1.39 times too tight, which no test could see** (#743, closing it). `doublePrecisionFloor` read `DoublePrecisionTolerance * 2` under a comment saying `≈ 4.4E-16`. It is not: 1.6E-16 × 2 is **3.2E-16**. The two were written in the **same commit**, back in March, whose message repeats the 4.4E-16, and `DoublePrecisionTolerance` has been 1.6E-16 throughout — both commits that ever touched its declaration are file moves — so the expression was wrong from birth rather than left stale by a later edit. 4.440892098500626E-16 is exactly `UnitRoundoff` × 4, two whole ULPs at the top of a binade, and that is the quantity meant.

  **The gap was not only in the comment, and the suite was green either way.** In the band between the two values Rule 1 did not fire, so the pair went to the full convolution and the Box came back a **Gaussian** — and avoiding exactly that promotion is the reason the scaladoc gives for the rule existing. Measured end to end: two fuzzy 2.5s, whose half-ULP fuzz is 4.0E-16 and so falls in the band, summed to `5.00000000000000000(45)` before and `5.00000000000000000[45]` after. Same digits, different shape, and #680 made the shape part of the rendering contract. **No test moved when this was corrected**, because none had an operand whose fuzz landed between 3.2E-16 and 4.4409E-16; three are added, of which the two that are regressions fail against the unfixed code and the third guards against over-reach by pinning that 3.0, at 4.8E-16, still convolves.

  **One MiMa filter**, for `simpleDoubleFuzzFactor`. It was √2, it existed only for the rule that applied it, and quadrature is what it was standing in for in the equal case, so it has no caller left and goes with the rule.

  **The 34 worksheets are compiled by the build** (#684, closing it). A `.sc` file sits on no source path — sbt's `unmanagedSources` take `*.scala` and `*.java` — so `sbt compile` had never looked at one, and five worksheets stopped compiling in a package move with nothing going red. They were found by opening them by hand, and fixed in #685; the missing feedback loop is this half of the issue, and it is the same shape as #217 and #606, where something reported success because it had not run.

  **A new module, `worksheets`, holds no sources of its own.** `generateWorksheetWrappers` finds every `.sc` in the repository, wraps each in an `object`, and writes the result into that module's **test** source tree, where `sbt Test/compile` and `sbt test` — both of which CI runs — compile it against `top` and so against every module. Verified by breaking one: changing `SortCutoff.sc`'s import of `core.misc.Newton` to a package that does not exist fails `Test/compile` with `value moved is not a member of com.phasmidsoftware.number.core`. The whole generated header is on the opening line so that the error points at the worksheet's own line number plus exactly one, Scala having no line directive; a renamed worksheet has its stale wrapper deleted, checked the same way.

  **Test scope, no `Compile` sources, and aggregated — each of the three for a reason.** `packageGraphCheck` reads `Compile / classDirectory` across the aggregates, so wrappers in `Compile` would put 34 generated objects into the package graph and move the component counts that check exists to hold still; measured after the change, the graph is still 21 packages, 65 edges, 3 non-trivial strong components, and coverage is unmoved at 77.14% because scoverage instruments `Compile`. It **is** aggregated, unlike `mermaid`, because a module outside the aggregate is reached only by the commands that name it — which is the silence this was written to remove. `publish / skip` and `mimaFailOnNoPrevious := false` keep it out of the release.

  **The shared options come off for the generated wrappers and only for them.** A worksheet is a scratchpad: it discards values, leaves imports unused and ends on an expression, which is exactly what `-Werror`, `-Wvalue-discard`, `-Wnonunit-statement` and `-Wunused:all` forbid. Generating into `top`'s test tree instead would have cost `top`'s own tests `-Werror`, which is why this is a module rather than a source generator bolted on. Everything else stays, so a type error, a missing member or a moved package still fails. Four warnings survive and are left visible, being true of the worksheets: three pure expressions in statement position and one `Random.nextDouble` without parentheses.

  **And the generator fails loudly on an empty match**, which is the one way a check like this goes quiet: a glob that matches nothing generates nothing, compiles cleanly and reports success. If the worksheets move or go away it must be edited knowingly.

  **This catches compilation and nothing else.** It would have caught all five of the package-move casualties and none of #606, which compiled perfectly and computed the wrong answer; for that a worksheet needs a mirror spec, and seven have one. The two gaps #684 records in those seven — `FoucaultSpec` exercising the hand-built route where the worksheet uses the parsed one, and `SortCutoffSpec` copying the worksheet's five functions rather than importing them — are untouched here.

  **A comparison between two numbers of different types discarded both uncertainties** (#479, closing it). `algebra.eager.Number.eqv`'s inexact branch read `aApprox.value == bApprox.value` — the two approximations' values, with the fuzz on each thrown away. So an exact `WholeNumber(2)` was equivalent to `Real(2 ± AbsoluteFuzz(0.1))`, and to a `Real` of 2 carrying any fuzz whatever. **#704 had already decided the opposite**, and said so: `Real.eqv`'s NOTE reads "an exact `Real` is NOT equal to a fuzzy one, however narrow its fuzz". That rule was put into the `(Real, Real)` case, and every MIXED pair falls through to `Number.eqv` directly above it, which went on giving the old answer. One question, two answers, chosen by how the exact 2 happened to be written.

  **The fix is to stop having a second answer rather than to repair it**: the branch now asks the two approximations' own `eqv`, which is `Real.eqv`'s `(Real, Real)` case — value equality and `sameFuzziness`. One line.

  **What it was actually costing is #479, and #479's own diagnosis was wrong.** The issue says a product through `algebra.eager.Real.times` comes out twice as wide as the arithmetic allows, and names that `times` as where to look. `Real.times` was right all along: `Real(2 ± AbsoluteFuzz(0.1)) * Real(2)` gives `RelativeFuzz(0.05)`, which is now asserted in `RealSpec`. **The product never ran.** `ValueExpression.equals` is `value === that.value`, so an `Expression`'s `==` is this comparison; `BiFunction(a, b, Product) if a == b` rewrites to `a ∧ Two`; and `Two` holds a `WholeNumber`, so `Literal(Real(2 ± 0.1)) == Two` was true and `x * 2` was rewritten to `x²`. Squaring doubles a relative fuzz — 5% twice over is the 10% that was reported — and the value 4 was right only because x's nominal value happens to be 2. `Real(2.05 ± 0.1) * 2` was never rewritten and was never wrong.

  **The rewrite rule is left alone.** `a * b → a²` is correct when a and b are the same quantity, and with the comparison honest it no longer fires on a fuzzy operand and an exact constant. `CompositeExpressionSpec` now guards the rewrite as well as the arithmetic, so a future equality that licenses it again fails there rather than in the fuzz four operations later.

  **An `Expression` answered `equals` and `hashCode` with two different relations** (#724, closing it, and found while reading #479's route). `ValueExpression.equals` was `value === that.value`, which is the QUANTITY relation and sees across representations, while `hashCode` was `value.hashCode()`, which is the hash of ONE representation. So `Literal(Real(Rational(2)))` and the named constant `Two`, which holds a `WholeNumber`, were equal and hashed 1216194252 and −918340012. `BiFunction` had the same split one level up: `operandsMatch` compared its operands with `===` while its `hashCode` hashes those operands, so the inconsistency was inherited by every expression built over a literal. #612 had fixed the other axis of that hash — `a + b` and `b + a` hash alike when `f.commutes` — and it is the operand axis, not the commutative one, that was broken.

  **It was latent and size-dependent, which is why nothing caught it.** Scala's immutable `Set` and `Map` are specialised classes up to four elements and compare with `equals` alone; at five they become hash tries and consult `hashCode`. Measured on `main`: `Set(Literal(Real(Rational(2))), Two)` has one element, and the same two added to four others give six rather than five — the same key found or not found according to how many others happened to be there. The same holds one level deeper for a `BiFunction` over each.

  **The fix NARROWS `equals` rather than widening the hash**, because the wider hash cannot be written. A hash that agreed with `===` would have to be constant across every representation of a quantity, and `Angle.eqv` is modular, so no hash derived from a stored value is constant across its equal angles; the only hash that works for all eleven `Eager.eqv` implementations is a literal constant, which turns every hashed collection into a linear scan. So `==` now compares the representation — `value == that.value` in `ValueExpression`, `==` in `operandsMatch` — and the quantity question belongs to `===`. That is the division `Real.eqv`'s own NOTE already describes for `Real`; it simply was not true of the `Expression` wrapping it.

  **The `given Eq[Expression]` grew to carry the question `==` gave up.** It used to delegate to `==` at both leaves and composites, which was a tautology once `==` was the quantity relation and became a gap once it was not. It now compares `value === value` at a `ValueExpression` leaf and RECURSES above it, commutative-aware through `BiFunction` and order-independent through a commutative `Aggregate`, so the relation is congruent with the structure: two expressions built the same way over equivalent leaves are equivalent. Recursion is safe here in a way it is not in `hashCode`, because nothing hashes this.

  **The fallout across the whole suite was two tests**, both of which were asserting a cross-representation `==`: `ExpressionSpec`'s "obey the Infinity rules", where `Expression(∞)` is a `Real` and `Infinity` holds an `Eager(Rational.infinity)`, and #479's own new test in `CompositeExpressionSpec`. Both now assert `==` false and `Eq[Expression].eqv` true, which is the point stated twice. **None of the 26 `==` guards in `BiFunction`'s simplification rules changed behaviour**, so no rewrite was relying on a cross-representation match. Checked for non-vacuity by putting `===` back in `ValueExpression.equals`, which fails three of the five new `LiteralSpec` tests.

  **A fuzzy `Real` is not a member of either algebraic structure, and that is not a defect** (#718, closing it). `NumberLawSpec`'s NOTE had said `Real` was out of the generator for one remaining reason, #706, and to put it back when that was fixed. #706, #712 and #714 are all fixed; the branch was put back with `Gen.choose` and measured, and **four laws fail in three runs out of three**. The promise cannot be kept, so the NOTE now states the measured reason and four tests pin the failures.

  **The two inverse laws fail for a reason no rule change reaches.** `times(a, reciprocal(a))` has the value 1 exactly — the arithmetic is right — and a fuzz that is not zero, because propagation treats the two operands as INDEPENDENT. They are one quantity and its reciprocal, whose errors cancel exactly. A `Real` carries a magnitude and a shape and **no provenance**, so `times` cannot tell `x` and `1/x` from two measurements that happen to be reciprocal, and the convolution's correlation term is applied with a fixed positive sign: `Real(2.0, 1.0E-8) * reciprocal` is `RelativeFuzz(1.0E-8)`, exactly TWICE the operand's own 5.0E-9 — the right answer for `x * x` and the opposite of the right answer for `x / x`. **These two are new since #479**, which stopped an exact number comparing equal to a fuzzy one; before it, the fuzz was discarded and `one` compared equal to anything of value 1.

  **The two associativity laws fail on a CLIFF in `Fuzziness.applyRules`, not on a looseness.** Convolution is associative; the rules on top of it are not, because which rule fires depends on the RATIO of the two magnitudes, and Rule 2 discards the smaller term outright above a ratio of 10. With two fuzzes of 1.0E-8 and a third of **9.0E-8** the two groupings agree; at **1.1E-7** one side convolves all three terms to `AbsoluteFuzz(6.403124237432849E-8, Gaussian)` and the other drops both small ones for `AbsoluteFuzz(1.1E-7, Box)` — 1.7x apart and a different shape. That is a cliff at one ratio, not the ~1% Rule 2 is entitled to, and #706 deliberately did not make the rules branch-independent, since preserving the shape is why Rule 1 exists and #680 makes the shape part of the rendering contract.

  **The sampling is the thing worth remembering.** The `Real` branch used `Gen.chooseNum`, which PREPENDS zero, ±1 and both bounds; over 3000 draws they took half the mass, and `Real` of every one of them is **exact**. A triple of three fuzzy `Real`s arrived about once in 205 draws, so at `minSuccessful = 200` the spec met the case it existed to test about once per run. `Gen.choose` does not prepend them. Six issues were each concluded to be "the last reason" from that measurement; every one of them was real, and the confidence was not. The #710 entry above is corrected accordingly.

  **`QuadraticEquation.phiApprox` is deleted** (#728, closing it, and split out of #689 at Robin's suggestion). It was `Real(Constants.sPhi)`, a 104-place decimal standing in for φ: `Real(1.618033988749894848204586834365638117720309179805762862135448622705260462818902449707207204189391137485 ± AbsoluteFuzz(5.0E-105, Box))`, `isExact` false. **φ is algebraic** — a root of `x² - x - 1` — so there is something for an exact form to be, and `Eager.phi` is it: `QuadraticSolution(½, √(5/4), 1)`, exact and closed under the algebra. An inexact 104-place approximation of a number the library holds exactly is not a second opinion, it is a worse one, and the fuzz of `5.0E-105` is a precision nothing can use. **Its one test asserted the TYPE and not the value** — `phi shouldBe a[Real]` — which is the shape #655 found in `RootSpec`, where the assertion passed whether the value was right or wrong; a commented-out `// z.toNominalDouble.get === phiApprox` in `FuzzyNumberSpec` goes with it, and would have asserted nothing either, its `===` returning a discarded `Boolean` (#677's family). `Constants.sPhi` itself **stays** while #689 is open: its other use is `FuzzyNumberSpec`'s "parse phi", which pins what 104 decimal places do to the fuzz — `AbsoluteFuzz(1.1102230246251565E-16)` since #666's floor — and that is the behaviour #689 is about.

  **`force` now governs the node it is given to, and every composite says so** (#731, closing it, and split out of #730). `approximation(force)` had two readings in one tree. `BiFunction` named `force` and never read it, passing three `true`s instead; `UniFunction`, `Aggregate` and `Root` passed it straight down. So the answer to `approximation(false)` depended on which node simplification happened to leave on top — not a hypothetical, since `LgE`'s own definition ends in `.simplify`: `L2` and `LgE` are both exact `Transcendental`s, and `L2` declined while `LgE` answered `Some(1.4426950408889634)`, purely because the first wraps a `UniFunction` and the second a `BiFunction`.

  **Robin chose the rule and the codebase had already written it down once.** Only an exact value needs approximating, because an inexact value already is one — so an exact node declines unless forced, an inexact one answers either way, and operands are forced regardless, since to approximate `log_2(e)` you must approximate both parts whether or not either is exact. `QuadraticSolution.approximation` was doing exactly this already (`FP.whenever(!isExact || !offset.isZero || force)`, then converting its parts unconditionally); the four `Expression` composites now share one gate, `Expression.approximateUnlessExact`, and `Approximate.approximation`'s scaladoc states the rule where the flag is declared, which is what "not strictly necessary" had left open. #731 left the leaves alone and defended that on the grounds that a leaf already holding a `Real` manufactures nothing by returning it; **that defence was wrong and #735 below withdraws it.**

  **Measuring it found two more defects in `Aggregate`, neither of them in the issue.** `Aggregate.approximation` asked its terms with `force` and then `FP.sequence`d the results, so a single exact term made the whole aggregate decline **whatever its own exactness** — `Aggregate(Sum, 2, 2.5*)` is inexact and answered `None`. And the forced case **threw**: `ClassCastException: WholeNumber cannot be cast to Real` for `Aggregate(Sum, 2, 3)`, the fold over two exact terms never becoming a `Real`. That is #394's `asInstanceOf` again, and the cure is the one `BiFunction` already carries in its own NOTE from the 1.13.0 work above — ask the result for its approximation rather than cast it. Both are fixed here.

  **Nothing in the suite broke, so the ten new tests were run against the unfixed code**: five fail there, one for each defect — the exact `BiFunction`, the exact `Root`, the `L2`/`LgE` disagreement, the `Aggregate` cast and the `Aggregate` decline. The other five cover the inexact and leaf cases, which were right before and after. No MiMa filter: `approximateUnlessExact` is a concrete `protected` method added to a trait, and the seven changed methods keep their signatures.

  **The leaves obey the same rule now, and the exemption above is withdrawn** (#735, closing it, and found by Robin on the #731 PR). He queried one row of that PR's measured table — an exact `Literal(Real(⅓))` answering unforced — and he was right to. The defence given for it argued **cost** where the rule is about **exactness**, and the two are not the same argument; measuring the leaves showed what the cost argument could not cover. `Structure.approximation` had a branch that read no `force` at all — `case functional: Functional => functional.convert(Real.zero)` — and `Functional` is `Angle`, `NaturalExponential` and `Radians`. So exact `Angle.pi` answered `Some(3.141592653589793 ± RelativeFuzz(1.6E-16))` unforced, `Angle.piBy2` and `NaturalExponential(1)` likewise, under that method's own scaladoc saying it "tries to keep exact quantities exact". That is the `BiFunction` defect of #731 one module down, and **worse than the row Robin queried**: an exact `Real` returned unforced comes back exact and loses nothing, while exact π and e come back carrying **invented fuzz** nobody asked for. It is also the eighth instance this release of two routes giving one quantity different answers.

  **The `Real` short-circuit is written twice, and the upper copy shadows the lower.** `ValueExpression.approximation` opens with the same `case r: Real => Some(r)` as `Structure.approximation`, so a `Literal` holding a `Real` never reaches the `algebra` one. Gating only `Structure` is therefore **inert** — measured as zero test movement, which is how the duplication was found rather than assumed. Both are gated here, and anyone fixing this in one place would have believed they had fixed it.

  **The whole correction costs two test edits in 4294, and both tests asserted the anomalies themselves.** `ExponentialSpec`'s "approximation returns Real" called `approximation()` unforced on an exact `NaturalExponential(1)` and asserted it got e; it now asserts the decline and asks with `force = true`. `ApproximationForceSpec`'s "manufactures nothing" test was the assertion of the exemption being withdrawn, and is replaced by one that declines an exact `Real` and answers a fuzzy one, plus a new test for exact `Angle.pi` and `NaturalExponential(1)`. Nothing else in the suite moves, and every leaf and composite in the library now answers `None` when it is exact and unforced, with no exception left to explain.

  **`QuadraticSolution.approximation` is deliberately not changed.** Its gate is `FP.whenever(!isExact || !offset.isZero || force)`, so an exact surd answers unforced — the one remaining departure. It stays open as a question rather than a defect: an exact surd has no exact decimal form, so approximating it unasked is at least arguable in a way that π and e are not.

  **A `Transcendental` shows its value now, in `toString`, where the contract says debugging output goes** (#730, closing it — the issue that #731 and #735 were split out of). `Renderable`'s own NOTE says `toString` is for debugging and `render` for presentation, and for a `Transcendental` **neither** showed the number. `render` gives the name, which is right — a named constant is there to be named — and `toString` was the compiler's, because these are `case object`s: `L2`, which tells a reader strictly LESS than `render`'s `ln(2)` does. The contract was not so much violated as unimplemented on the side meant to carry the detail. It is now `name ≈ value`, built from `approximation(force = true)`: `ln(2) ≈ 0.69314718055994530[89]`, `log2e ≈ 1.4426950408889634[15]`, `𝛾 ≈ 0.5772156649015329*`. `render` is untouched, and so is `show`, which still falls through to it — #732 is open on the two `Show` instances disagreeing, and a third answer before that is settled would not help.

  **Measuring found a worse case than the one the issue reports, in the same class.** `AbstractTranscendental.function` builds `new AbstractTranscendental(…) {}`, an anonymous subclass and **not** a `case object`, so it had no generated `toString` either: `L2.function(Negate)` printed `AbstractTranscendental$$anon$1@8d00968f`, an identity hash. It now prints `-(ln(2)) ≈ -0.69314718055994530[89]`. That a `case object` inherits a concrete `toString` from its parent rather than generating its own was **checked** and not assumed, the whole change resting on it.

  **Two decisions, both Robin's, and both about honesty rather than taste.** The separator is `≈`, not the `=` the issue drafted, because the value is an approximation even when the constant is exact. And the method is wrapped in a `Try` falling back to the name, because `approximation` can throw — `Aggregate`'s threw a `ClassCastException` until #731, three paragraphs up — and a `toString` that throws takes the debugger and the log line down with it, which is the opposite of what a debugging method is for. The approximation is forced, an exact `Transcendental` declining otherwise (#731 again). **The direction is the safe one**: `Renderable` warns implementors never to call `toString` from `render`, and this calls `render` from `toString`.

  **Nothing in the suite asserted the old `toString`** — the three `"L2"`-style strings in `AtomicExpressionSpec` are table labels — so the four new tests are the only ones that move, and **three of them fail against the unfixed code**, run there to check. The fourth passes either way: it asserts that neither `render` nor `toString` throws, which guards the direction rather than this change — a `render` that called `toString` would now recurse forever. The `Try` is **not** covered at all, and that is said here rather than left to be discovered: `AbstractTranscendental` is `sealed`, so no test can subclass it to make `approximation` throw, and no natural case was found.

  **Two defects turned up while measuring this, both outside it and neither fixed here.** `Real.render` marks an exact value as fuzzy: `Real(2).render` is `2.0*`, `Real(½).render` is `0.5*`, and `Real(2.5)` — exact — renders **identically** to `Real("2.5*")`, which is not, so the `*` distinguishes nothing. `Real.one` renders `1`, so two routes disagree about one kind of value, the shape this release keeps finding. And **`ln` of a negative does not terminate**: `Literal(Real(-2)).ln.materialize` hangs, exact or fuzzy, `Int`-backed or `Rational`-backed, while `ln` of a positive, `exp` of a negative and `sqrt` of a negative (which returns an unevaluated `InversePower`) all return at once. **That makes this entry's `toString` non-terminating for such a value**, since it forces an approximation, and it is reachable in one line — `L2.function(Ln).function(Ln)`, `ln(ln 2)` being about −0.367. The `Try` catches a throw, not a hang. An earlier draft of this paragraph blamed `.simplify`; it is not that — `UniFunction(ln(ln(2)), Ln).simplify` returns immediately, and the misreading came of a probe calling the new `toString` on its own result. **Both are fixed below, #739 and then #738, in this PR at Robin's direction.**

  **`ln` of a negative terminates now, and gives the principal value** (#739, closing it, found while measuring #730 and fixed in the same PR). The loop was one line of `Number.ln`:

  ```scala
  case PureNumber =>
    ln(x.scale(NatLog))
  ```

  **`Number(-2).scale(NatLog)` returns `<undefined>` with its representation UNCHANGED** — still `PureNumber` — because a negative has no real natural log to scale to. So the branch recursed on a value that reached the same branch again, for ever. It is a tail call, and scalac compiles a direct self tail call into a loop whether or not `@tailrec` is written, so the symptom was a **hang and not a `StackOverflowError`**: nothing raised, nothing logged, no stack to read. (`exp`, five lines down, has the same shape and is safe: its `PureNumber` case is terminal.)

  **The convention was already decided in the same method, which is the second time this release that mattered.** Two lines below, `case SquareRoot if x.signum < 0` answers with `ComplexPolar(…).ln`, and `Ln.applyExact` answers `ln(-1)` with a complex too. A negative real is the polar `(|x|, π)`, so the fix is the same sentence for the `PureNumber` case: `ComplexPolar(x.makeNegative, pi).ln`. Measured: `ln(-2)` is `(0.69314718055994530[89]+i𝛑)`, `ln(-1)` is `i𝛑`, `ln(-2.5)` is `0.9162907318741551 + i𝛑` — all principal values — while `ln` of a positive and `ln(0) = -∞` are untouched. See the #670 note in the 1.12.0 entry for the first time looking for the existing authority beat inventing one.

  **The regression test carries a time limit, because the defect is a hang.** `failAfter(Span(10, Seconds))` in `TranscendentalSpec`: without it a regression would wedge CI rather than fail it, which is the same silent-success family as a commented-out `checkAll` or an empty diagram. Four more tests in `NumberSpec` pin the core values. All five hang against the unfixed code rather than failing, which is itself the measurement.

  **What this does NOT fix, said plainly.** `Literal(Real(-2)).ln.materialize` no longer hangs but still **throws** `ExpressionException: materialize: logic error`, because the expression layer will not carry a complex result out of a real operand: `UniFunction.approximationComplex` matches `case z: Complex` on the **operand** and returns `None` for anything else, so a real-in/complex-out function never reaches it, though `Ln(Real(-2))` on its own now returns the right complex value. Widening that touches every monadic function and is a separate change. What #730 needed is in place: `approximation` cleanly returns `None`, so the new `toString` falls back to the name and terminates. **Filed as #740**, along with **#741** for the one thing #730 could not test.

  **An exact `Real` is rendered exactly now, and no longer wears the mark that means "approximate"** (#738, closing it, also found while measuring #730). `Real.render` was `maybeName getOrElse toFuzzyNumber(PureNumber).render`, and `toFuzzyNumber` is `FuzzyNumber(Value.fromDouble(Some(value.toDouble)), rep, fuzz)`. That does two wrong things to a value with no fuzz. It **converts through a `Double`**, discarding the exact `Rational` — which is precisely what `Real.toString`'s own scaladoc, four lines below, says it refuses to do, having been fixed for #689 while `render` was not. And it then renders through the fuzzy path, which appends the `*`. So:

  ```
                       isExact   render was                  render is
  Real(2)              true      2.0*                        2
  Real(-3)             true      -3.0*                       -3
  Real(1/2)            true      0.5*                        ½
  Real(1/3)            true      0.3333333333333333*         ⅓
  Real(22/7)           true      3.142857142857143*          3.<142857>
  Real(2.5)            true      2.5*                        2.5
  Real("2.5*")         false     2.5*                        2.5*   -- unchanged
  ```

  **The sixth and seventh rows are why this is a defect and not a blemish**: an exact 2.5 and a fuzzy 2.5 rendered identically, so the mark distinguished nothing and no reader could tell from output whether a value carried uncertainty. The fix is to render `value.renderLossless` when `fuzz.isEmpty` — the same method `toString` uses, so the two agree at last — and to reach `toFuzzyNumber` only for a value that really is fuzzy.

  **`show` carries its own copy of that line and is gated too.** `show` legitimately differs from `render` for a fuzzy value (`100.0(5)`, `100±1%`), but for an exact one there is nothing to differ about, and gating only `render` would have left `show` saying `2.0*` where `render` said `2` — manufacturing the very disagreement #738 is about. The old `CONSIDER isn't this just the same as in supertype? (#564)` stays: it is a fair question and this does not answer it.

  **One test in 4304 failed on the `render` change and a second on the `show` change, and both asserted the defect.** `MaybeFuzzySpec`'s "render exact Real with asAbsolute" expected `3.14159*` from an exact `Real("3.14159")` — it now expects `3.14159`, and asserts `isExact` so the next reader can see why. Its "render exact InversePower with asAbsolute" expected `√2.0*` and now expects `√2`; that one is the measurement that `show` needed gating, since `InversePower.render` goes through the radicand's `show` and the test passed while only `render` was fixed. `asAbsolute` needed no change: with no fuzz it already delegates to `render`.

  Five more tests in `RealSpec` pin the new behaviour, and **four of the five fail against the unfixed code**. The fifth passes either way by design: it asserts that a fuzzy `Real` and `Real.𝛾` still carry the `*`, which guards against the fix over-reaching rather than against the defect returning.

  **Not addressed, and the row above says so.** `Real.𝛾` is inexact, so it still renders sixteen digits where it holds fifty — that is #689's rendering item, **fixed next**.

  **A fuzzy `Real` states every place it is known to, and γ round-trips** (#689's rendering item — items 1 and 1a). `Real.𝛾.render` was `0.5772156649015329*` on a value holding fifty places and stating `AbsoluteFuzz(5.0E-51)`. The mark means "known more precisely than this shows", so it was telling the truth while the digits behind it were a `Double`'s sixteen — the thirty-five-orders-of-magnitude complaint #689 was filed about, surviving in the *rendering* after #666 and #691 had fixed it in the value.

  **Two independent causes, and the first is generic and worse than the issue states.** `Rational.renderLossless` ends at `forceToBigDecimal`, which is `BigDecimal(n) / BigDecimal(d)` — and Scala's `/` takes its `MathContext` from the **left operand**, so the quotient is rounded to however many digits the *numerator* happens to have. γ's numerator has 49 where its expansion needs 50, so the last place went; φ's 104 places survive only because its numerator is longer. #689 calls this truncation. It is not: it **rounds**, so a value ending `…08` rendered as `…1`, a digit appearing nowhere in the number, from a method whose contract is exactness. And since #738 routed `render`, `show` and `toString` through `renderLossless` one paragraph ago, every exact `Real` had just inherited it. `toBigDecimal` now divides with Java's `divide` and **no** `MathContext`, which yields the full expansion or throws; the throw is caught and becomes the `None` the method's own scaladoc always promised.

  **That incidentally stopped `isDecimal` lying to its one caller.** `isDecimal` asks whether 2 *or* 5 divides the denominator, where the question is whether they are its *only* prime factors, so it says `true` for a sixth — and `toBigDecimal` duly returned `Some(0.1666666666666666666666666666666667)`, a rounded value from the exactness method. The exact division is the real test now and refuses, so the wrong answer no longer escapes. `isDecimal` is still wrong as a public predicate and is **filed as #742**; it is left alone here, because the cheap test is the right *pre-filter* and #85 is the reason it is cheap.

  **The second cause is the Double conversion, and only that branch is taken over.** `Real.render` reached `FuzzyNumber` through `toFuzzyNumber`, which converts to a `Double` by #682's invariant, so the `Rational` was gone before anything could render it. `FuzzyNumber.render` has a branch for a fuzz too fine to state — below about 1E-16 — which appends the mark and leaves the value as it found it, and that is exactly the branch `Real` now serves itself, from the `Rational`, to the number of places the fuzz states. The places come from **`Fuzziness.decimalPlaces`**, the inverse of `halfLastPlace`, which is tested as the round trip over 0 to 60 places rather than against a table, because being that inverse is all it is for.

  **It is gated twice, and the gates are the measurement.** The fuzz must be finer than a `Double` can state, *and* the `Rational` must have a terminating expansion longer than a `Double` could carry — otherwise nothing was lost and the old path is better. A coarse fuzz still goes to `FuzzyNumber`, which states the uncertainty properly as `1.00(5)` rather than a bare mark; and `Real(5/2)` with a fine fuzz renders `2.50000000000000000[22]`, not thirty places, because `toFuzzyNumber` floors its fuzz at half an ULP of 2.5 (#666) and that is coarse enough for `FuzzyNumber` to state. **That second test failed when first written**, expecting `2.5*`: the gate was right and the expectation of the old path was wrong.

  **The result is that the constant round-trips.** `Real(sGamma).render` is `sGamma`, character for character — fifty places and the mark — which it could not do before, and `EulerMascheroni.toString` carries all fifty through the `≈` this release added. `core`'s `Constants.gamma` is **unchanged** at sixteen, which is right: it is a `Double` under #682. Item 3 falls away by the issue's own terms, which make it worth doing "only if the answer to 1 is a dedicated value shape rather than a renderer".

  **Four assertions failed, and every one of them had pinned the defect.** `RationalSpec`'s gamma test — the #70 diagnostic — carried the comment `// ASIDE why doesn't this end in a 2?` immediately above an assertion of the value that had lost the 2. The question was right and seven years old; the answer is this paragraph. `RealSpec` and two in `TranscendentalSpec` expected the sixteen digits, one of them written *yesterday* for #730. All four now carry the derived value and a `DERIVED Wolfram` note saying where it came from, which is the convention this release starts: a value computed independently is marked as such, so an unmarked one can be read as what it is — an observation.

  **And item 2, which was the decision, is answered by the one caller that had already made it wrong** (#689, closing it). The question was which γ a caller should reach for, given that `algebra.eager.Real.𝛾` knows fifty places and `core.numerical.Constants.gamma` sixteen. Both scaladocs now say, each pointing at the other, that `core`'s is for work inside `core` — it is a `Double` under #682, correctly — and that `Real.𝛾`, or `EulerMascheroni` which names it, is otherwise the one to use. They differ by about 1E-17, which is outside the fuzz either of them states, so they are not interchangeable.

  **The one production caller of either was `LaTeXParser`, and it had the less precise one, untested.** `𝛾` parsed to `Literal(Eager(Constants.gamma))` while every other constant on that list is already the symbolic one — `Pi`, `E`, `Root.phi`, `Root.psi`. It is now `EulerMascheroni`, so `puremath"𝛾"` carries all fifty places, and the two tests that assert it are the first this suite has had for γ in the parser at all. **The package graph fell from 65 edges to 64**: `Constants` was the only thing `number.parse` took from `core.numerical`, so the import went and the edge with it — a dependency that existed only because a constant had been reached for at the wrong layer. `packageGraphCheck` failed on the stale diagram, which is the check doing its job.

  **`FuzzyNumber.render`'s threshold is a named constant now**, `MinimumStatableFuzz` in `core.inner`, beside `DoublePrecisionTolerance` and `UnitRoundoff` with a NOTE distinguishing it from both. It had been a bare `1E-16`, and the branch above needs the same boundary, so leaving it a literal would have made two copies of it. It is **not** either neighbour: those are relative — one whole relative ULP, and the unit roundoff — while this is compared against an absolute half-width in the units of the value. Their being within a factor of two is a coincidence of magnitude, and substituting one would move the boundary for no stated reason.

  **`Constants.sPhi` stays, against what #689 says about it.** The issue records that it "survives only to feed `FuzzyNumberSpec`'s 'parse phi', and can go when this issue closes". It is still that test's only caller, but the test is no longer what it was when that was written: since #666 it asserts that 104 decimal places are floored to half an ULP, which is a live check on that floor rather than a leftover. Deleting the constant would mean inlining 104 characters into the test for nothing.

  **The two `Real` types have different names now** (#746, closing it, Robin's issue).
`core.numerical.Real` is **`RealField`**: the `Field` whose value is a `Number`, named for what
it is and sitting beside `Field` and `Complex` in the package where `Field` is declared.
`algebra.eager.Real` keeps its name, which is the one a user writes.

  **The name was not invented for the rename; it was already in the code.** `Real`'s companion has
carried `def createFromRealField(x: Field): Real` since long before this release -- "make the real
`Field` out of this `Field`" -- so the codebase had been calling the type a real field all along,
in the one place where the collision did not stop it. `Field`'s two direct children are this one
and `Multivariate`, under which `Complex` sits, so the name says what it is *not* as well as what
it is. The method itself becomes **`RealField.fromField`**, because `createFromRealField` would now
be read as taking a `RealField`, which it does not: it takes any `Field` and narrows it.

  **The collision had already been worked around four times, and not one of the workarounds reads
as a workaround.** `ExpressionFunction.scala` opened with `import core.numerical.{Real, *}` --
naming `Real` explicitly *alongside* the wildcard that already brings it, which is how Scala 3
beats a competing wildcard. `eager/Solution.scala` sits in `package algebra.eager`, imports
`core.numerical.*`, and has to write `eager.Real` to name the type declared in its own package.
`eager.Real.convertFromOldReal` is a public method whose name only parses while the collision
stands -- it is `convertFromRealField` here, since there is no old `Real` any more. And
`docs/diagrams/index.md` carried two rows both reading `` `Real` | case class ``, told apart only
by the module column. My own probes for #689 had to write `import ... Real as ARe`.

  **Where the line is drawn, and it is not "rename everything containing Real".** The type and the
types named after it follow: `RealOps`, `RealIsOrdering`, `RealIsNumeric`, `RealIsFractional`,
`Real.NaN`, and core's `RealSpec`. Term-level names that mean *the reals* do not: `isReal`,
`asReal`, `realField`, `realEq`, and the parsers' `realNumber` and `RealNumber`. The Scala type is
a `RealField`; the mathematical object it represents is still the reals. Renaming `realField`
would have given `Field[RealField]` the name `realFieldField`, and that tautology is the
signal that the name was never the type's.

  **Three passes, each with a safety argument, and the one that bit was the one not guarded.**
First the qualified form `numerical.Real`, everywhere -- it can only ever mean the core type,
whatever else the file has in scope (28 sites). Then the bare token over the 39 files where `Real`
*cannot* mean the eager one. Then the rest by hand. Pass two broke seven sites in
`Expression.scala` and `ExpressionFunction.scala`, which write `eager.Real` with the **short**
prefix where the classification tested for the fully qualified `algebra.eager.Real`; all seven
failed to compile, which is the direction a rename should fail in.

  **The check that settles it is a grep and not a file count.** After the rename every bare `Real`
outside `algebra.eager` is either fully qualified as `algebra.eager.Real` -- six sites, three of
them qualified by this change, in `core.inner`, where a bare `Real` could not have meant what it
said, since `core` cannot see `algebra` at all -- or prose about real numbers. Anyone can re-run it.

  **The type diagrams are regenerated, and most of that churn is not this change.** `index.md`
carried the collision in its plainest form -- two rows reading `` `Real` | case class ``, one
`core` and one `algebra` -- and now reads `RealField` and `Real`. But only 27 of the 115
changed lines in `core.mmd` are the rename; the other 88 are staleness accumulated since the
diagrams were last written, including the two `Fuzziness` typeclass instances #704 deleted and
the deprecated `factor` members that went with the `Representation` rename. That is the second
time this has happened since #650 made the generator deterministic, and for the reason #650
recorded: `packageGraphCheck` covers `packages.mmd` only, and whether to run the type-diagram
generator in CI was left as a decision rather than taken.

  **Two docs are deliberately not updated, and saying so is the point.** README, `Project
onboarding` and `architecture/package-dependencies` are; the README's `FuzzyEq` example also gains
the import that says which `Real` it meant. `EXACT_VS_APPROXIMATE.md` and
`testing/SimplificationPipeline.md` are left alone because their `Real` is predominantly the eager
one -- their own examples prove it by passing two arguments to it -- and half-renaming a doc is how
this issue started.

  **The double-precision quantities are split into facts and choices** (#744 steps 1 and 2 of
three; step 3 follows below and closes it). They were three plain `Double`s in the
`core.inner` package object, a `Real` constant in `algebra`, and four more in `Fuzziness`, named
inconsistently and giving no clue which the standard fixes and which this library picked. Robin's
complaint was that `DoublePrecisionTolerance` "is a bit vague" next to `ulp`, and it is: it sounds
universal and is **one whole relative ULP of pi**, derived from pi's last bit in its own scaladoc.

  **`IEEE754` holds what cannot be chosen**: `UnitRoundoff` (2^-53), `MachineEpsilon` (2^-52),
`SignificantDecimalDigits` (17) and `GuaranteedDecimalDigits` (15). `algebra.eager.Real` had its
own local `doubleSignificantDigits = 17`, which is not its number to choose, and cites this now
rather than keeping a second copy free to drift.

  **The choices stay in `Fuzziness`, where the policy is, and are renamed to say which they are.**
`DoublePrecisionTolerance` is **`AssumedRelativeUlp`** -- the word *assumed* marking it a choice,
*relative* marking its dimension, *ulp* answering the comparison Robin drew. Its scaladoc now says
that the relative ULP of a `Double` is not a constant at all but runs from `UnitRoundoff` at the
top of a binade to `MachineEpsilon` at the bottom, and that 1.6E-16 is one point inside that band,
the one pi occupies. `MinimumStatableFuzz` is **`MinimumStatableAbsoluteFuzz`**, since the single
thing its three-paragraph NOTE had to establish in prose was that it is a magnitude and not a ratio.

  **One MiMa filter, and that is itself the measurement.** Only `DoublePrecisionTolerance` existed
in 1.12.0; `UnitRoundoff` and `MinimumStatableFuzz` were both added during this release, so moving
them breaks nothing a caller could have called. Six tests are added, and **none of them restates a
declaration**: `MachineEpsilon` is checked against the JDK's own `Math.ulp(1.0)`, and the two digit
counts are checked by performing the round trips they describe -- including `0.1 + 0.2`, which
round-trips through seventeen digits and comes back as plain `0.3` through sixteen, which is the
only part that distinguishes 17 from any larger number.

  **And step 3 closes it: absolute and relative are now different types** (#744, closing it).
`core.inner.Precision` declares two opaque types over `Double` -- **`RelativeTolerance`**, a
dimensionless ratio, and **`AbsoluteMagnitude`**, a half-width in the units of the value it
describes -- and the five constants are restated in them. Neither converts to the other on its
own: `at(value)` and `relativeTo(value)` are the two directions and both name the value they go
through, because the value is what carries the units. `relativeTo` returns an `Option` and is
`None` at zero, which is not a technicality -- no half-width is a proportion of nothing.

  **It found three live comparisons, and the compiler found them rather than a reader.** The
whole of step 3 is a typing change with no arithmetic in it, so every error it raised is a place
where two different kinds of quantity were being compared. There were exactly four, and the one
that is only a cast aside, three had something wrong with them.

  **#361 is fixed, and it is a behaviour change rather than a tidy-up.** `NumberLike.asJavaNumber`
hands a number out as a `java.lang.Number` when its fuzz is below `AssumedRelativeUlp`, which is a
RATIO -- but the test read `z.wiggle()`, and `wiggle` is a ratio on a `RelativeFuzz` and a
half-width in the value's own units on an `AbsoluteFuzz`. So for an absolute fuzz the answer
depended on how far the value was from 1, in **both** directions: a value of 1E-8 with a half-width
of 1E-17 was handed out as exact, although it is known to only about one part in a billion, while
a value of 1E8 with a half-width of 1E-9 was refused, although relatively that is 1E-17, below one
assumed ULP and as exact as a `Double` gets. The fuzz is now normalized at the number's own value
first, so the comparison is made in a stated dimension or not made at all; a fuzz on an exact zero
has no relative form and is no longer claimed to be exact, which is the conservative answer for a
conversion whose whole contract is losslessness.

  **Fixing it moved nothing in 4332 tests, which is the finding and not the reassurance.** Three
tests are added for it -- the small value, the large value and the fuzzy zero -- and each was
**checked by restoring the old predicate and watching it fail in the direction claimed**, because
a test written after a fix proves nothing about what the fix changed. This is the same shape as
#743, where a 39% move in `doublePrecisionFloor` also left the suite green: a band nothing
exercises is a band about which a green suite says nothing at all.

  **`Fuzziness.applyRules` was measuring ratios against a gate stated in absolute units.** It took
two bare `Double`s and read `doublePrecisionFloor` -- an absolute half-width -- from inside itself,
and it has four call sites: two in `RelativeFuzz.*` passing tolerances, two in `AbsoluteFuzz.*`
passing magnitudes. So half of its callers were crossing the dimension, invisibly, on Rule 1's
gate. The floor is now a third parameter in the same type as the other two, and each caller brings
its own: `relativePrecisionFloor` for the relative side, `doublePrecisionFloor` for the absolute.
**The two are numerically identical**, both `UnitRoundoff * 4`, which is exactly why this survived.

  **What that does not fix is now an issue rather than a paragraph** (#750). Four unit roundoffs
of *relative* error is double-precision noise whatever the value; four unit roundoffs as an
*absolute* half-width is noise only near 1, and is 4000 times too loose at 0.001 and 250 times too
tight at 1000. Scaling it needs the operands' values, and `applyRules` never sees them -- which is
a change to `combine`'s signature, not to this method.

  **The third was sound and is now visibly sound.** `algebra.eager.Real.renderToStatedPrecision`
normalizes to absolute before comparing, so its comparison was always in one dimension; the
magnitude is simply extracted before the threshold test rather than after, since that extraction is
what proves the fuzz absolute. `FuzzyNumber.render`'s helper is the fourth, and keeps one
deliberate crossing in a fallback reachable only for a fuzz on a value that has no `Double` at all.

  **MiMa reports nothing, and that is the one place these types do not help.** An opaque type over
`Double` erases to `double`, so every public constant whose type changed here has the same binary
signature it had before -- while every caller in source that treated one as a `Double` stops
compiling. The usual relationship between the two kinds of compatibility is inverted, and the
source break is the entire point of the change.

  **`Rational.renderExact` is `renderLossless`** (#745, closing it, from Robin's suggestion). The
rename is not cosmetic. Throughout this library *exact* means "carries no fuzz" -- `isExact`,
`ExactNumber`, `Valuable.isExact` -- and a `Rational` is **always** exact in that sense, so the
word could not have been describing the value; it was describing the rendering, which is a
different property. The two senses met on one line in `Real.render`, which reads `if fuzz.isEmpty
then value.renderLossless`, where `fuzz.isEmpty` *is* the exactness test. `renderLossless` pairs
instead with `renderApproximate`, its real opposite, and states the guarantee the method keeps:
whatever notation comes back -- vulgar fraction, whole number, terminating decimal, repeating
form, or `n/d` -- the `Rational` can be recovered from it.

  **The old name had asserted that guarantee for years while the method rounded**, which is #689's
item 1 above, and is the argument for renaming rather than merely documenting: `RationalSpec`'s
"why doesn't this end in a 2?" is a reader noticing the discrepancy and not pursuing it, because
the name said it could not be happening. A name is not a test. 49 lines moved, 39 of them in
Scala; one MiMa filter, copied from MiMa's own output. `renderConditional`'s `exact` flag is a
third sense of the word again, always `true`, and is left alone: **#273** is open on its return
type and is the place to settle it.

  **This entry is dated 2026-12-08 like the rest, and the work was done that morning, but it
reaches `main` last and by rescue.** The commit was made at 09:10 and PR 747 was opened at 09:12
against the branch tip as it had been PUSHED -- which did not include it. The PR body listed #745
among the issues it closed, so GitHub closed #745 at 09:30 on the keyword, and `main` went on
saying `renderExact` for eight hours and seven more merged PRs. **A closing keyword is a statement of
intent that nothing checks against the diff.** It came back because `git branch -d` refused to
delete `fix/689-gamma-precision` during a tidy-up: the one copy of the commit was on it. `-d` and
not `-D` is the whole reason this is recoverable, and the HISTORY counts here are re-measured
against today's `main` rather than carried from that morning, where they said 66 MiMa problems
and 4323 tests.

  **And `core` declares it once as well, instead of six times** (#757, closing it). `CatsKernel`
held five `Show` instances that were each the same line as `showNumberLike` -- `exactNumberShow`,
`numberShow`, `realShow`, `fieldShow`, `complexShow` -- and every one of those types is a
`NumberLike`. `showNumberLike` is parameterized as `showRenderable` now is, and the five are gone.
**`rationalShow` stays, and the reason it has to is #653**: `Rational` stopped being a `NumberLike`
there, so nothing else would serve it. The one exception is the one the type hierarchy makes.

  **The measurement went in the order #757 set out, and the first step is the one that matters**:
delete the five, change nothing else, and let the compiler name the users, because a grep cannot
find uses of an implicit. It named four lines in one file -- `CatsKernelSpec`'s own `Show[Number]`
assertions, written for #732 -- and nothing else in any module, main or test. Then parameterizing
`showNumberLike` made those four compile again with **no edit to any test source**, which is
better than #757 predicted: it expected the explicit `import CatsKernel.*` to need pruning, and it
does not, because the import still brings in `rationalShow` and the `Eq`/`Order` instances.

  **TEN MiMa problems, not the five removed, and that is worth knowing before the next one.** Each
instance is declared on the trait `CatsKernelInstances` and inherited by the object `CatsKernel`
that mixes it in, and MiMa counts both. That is the price of a public trait of instances, paid per
member taken away. The issue had said the count was "not obviously five"; it is twice five.

  **`showNumberLike`'s own change of shape is invisible to MiMa**, going from `Show[NumberLike]` to
`[A <: NumberLike]: Show[A]`, because type parameters erase and the member is `showNumberLike()`
either way. That is #744's blind spot exactly -- there an opaque type erased to `double` -- with
the difference that this one breaks no source caller either: an instance is summoned, not named.

  **The type-diagram check caught its first real drift**, which is what #752 was built for.
`CatsKernelInstances` is a TRAIT, so its members are in `core.mmd`, where #755's seven lived in
companion objects that the generator does not walk; `mermaidDiagramCheck` failed with the five
`Show` lines in its printed diff, and the regenerated diagram is committed here. The check had
only ever been exercised by its own PR until now.

  **`CatsKernelSpec` gains three tests**, and the middle one is the point: `realShow` and
`fieldShow` were instances of DIFFERENT specificity for the same value, so which of the two a call
site got was decided by the static type. That is #732's shape sitting one import away from #732,
harmless only because both said `_.render`. There is one instance now and no decision to get
wrong, and a test asserts that a `RealField` gives one string however it is typed.

  **The `algebra` module declares that rule ONCE now, instead of seven times** (#755, closing it).
#732 settled what every `Show` should do and left it written out per type: seven instances in
`algebra`, each of them `Show.show(_.render)`. They are replaced by a single parameterized given
in a new companion for `Renderable`, which is where `core` already keeps its own copy of the rule
(`showNumberLike`, in `NumberLike`'s companion).

  **It began as Robin reading the code, and the first two lines he pointed at were ones I had got
wrong.** `Angle` and `Exponential` appeared in my #732 count as live instances; he had commented
them out in his working tree to see whether anything would break, and I read the working tree as
the code. **The entry above is therefore right as written -- sixteen, not the fourteen I briefly
"corrected" it to** -- and the lesson is narrower than the usual one about name scans: a scan of a
DIRTY tree measures an experiment. The experiment itself was the useful part, and it answered its
own question: nothing broke.

  **Four of the seven were used by nothing at all, and the other three only by their own tests.**
Measured two ways. Commenting out `showAngle` and `showLogarithm` compiles (Robin's). Deleting the
other five leaves `algebra` main, `expression`, `top` and `dimensions` all compiling, main and
test; the only breakages in the whole build were four lines in two `algebra` test files. That is
not an argument for deleting a published instance -- a typeclass instance is for callers, and this
library does not consume its own `Show` -- but it does mean nothing here was load-bearing, so the
shape could be chosen on its merits.

  **`cats.Show[T]` is INVARIANT, and that is why there were seven.** The obvious collapse is one
`given Show[Renderable]`, and it does not work: the variance lives on `Show.ContravariantShow[-T]`,
which `Show` extends without inheriting it, so a `Show[Renderable]` is not a `Show[WholeNumber]`
and `summon` fails with "No given instance of type cats.Show[WholeNumber]". I assumed contravariance
from reading the signature and the compiler said otherwise; the fact is recorded in the scaladoc at
the instance, because it is the reason the per-type declarations looked necessary and nothing in
this repository would have told the next person. What does work is `given showRenderable[A <:
Renderable]: Show[A]`, which is parameterized rather than contravariant.

  **A specific instance still wins, which is what makes this safe to live with.** Measured with
`showAngle` left in place beside the new one: it resolves, with no ambiguity, because it is more
specific. So a type that one day needs to show itself differently declares its own and nothing
here changes -- and note the contrast with #732, where the two instances were of EQUAL specificity
and the type ended up with none. `RenderableSpec` pins that, along with the rule itself, the
divergent-value premise it rests on, and all seven types in one test. Five tests replace the
single by-name assertion that #732 found was not testing resolution at all; `InversePowerSpec`'s
`showInversePower` case now asks for the instance rather than naming it, which is the route a
caller takes.

  **Seven MiMa problems, one per declaration, and the count is again the measurement.** Not eight:
`InversePower.given_Show_InversePower()` was already filtered by #732, which removed it. The
addition costs nothing, `object Renderable` being an object rather than a trait a caller can
implement. **Not done here**: `CatsKernel`'s five -- `exactNumberShow`, `numberShow`, `realShow`,
`fieldShow`, `complexShow` -- which `showNumberLike` could subsume the same way, leaving
`rationalShow` since `Rational` stopped being a `NumberLike` at #653. Unmeasured, and the blast
radius is larger because `CatsKernel` is imported explicitly across the tests, so it wants its own
measurement and its own PR while the window is open.

  **Every `Show` instance goes through `render` now, and the reason is that `render` parses back**
(#732, closing it). `Number` extends `NumberLike` and both carried a `cats.Show`; they disagreed,
so **which string a call site got was decided by the static type of the value there rather than by
the value**. `Show[NumberLike]` wins by implicit scope for anything typed as `NumberLike`, since it
lives in that trait's companion, while `Show[Number]` has to be imported from `CatsKernel`.
`Number("0.785(16)")` showed as `0.785±2%` through the first and `0.785(16)` through the second.

  **The issue left the choice open and the measurement closes it.** `render` is the documented
presentation form and `show` the prettier one, and the issue's own recommendation was to route
everything through `show`, on the grounds that `show` falls back to `render` anyway so nothing is
lost. Something is lost. Measured over fourteen values: **every `render` round-trips through
`Number.apply`, and `show`'s percentage form does not parse at all.** A `Show` is what a library
reaches for when it prints a value, so what it emits should be something this library can read;
`show` is free to be prettier precisely because nothing has to read it again. That makes this a
fact about the two methods rather than a preference between them, and it is the recommendation in
the issue that was wrong. One line changes: `showNumberLike` reads `_.render`.

  **It is one instance of sixteen, not one of seven, and the issue said otherwise.** #732 states
that `algebra` and `expression` have no `Show` instances at all. They have ten — eight in
`algebra`, one in `expression`, one in `top` — and all ten predate the issue by months, the oldest
by a year. Every one already went through `render`, so the rule chosen here is the one fifteen of
the sixteen were already following; the odd one out was the only instance anybody had thought
about. **The claim was mine and it came from an incomplete scan**, which is "a name scan is a
shortlist" for the third time this release: "there are none" is a question, not a finding.

  **`top.Natural`'s instance goes through `toString`, and that one is right.** `Natural` is a Peano
numeral whose `toString` is a Roman numeral; it is not `Renderable` and has no `render` to route
to. A rule about `render` cannot reach a type that has none, and the entry is noted here so that
the next person counting instances does not file it as a sixteenth exception.

  **And `InversePower` had two `Show` instances, which left it with none.** `object InversePower`
declared an anonymous `given` and an `implicit val showInversePower`, both `Show.show(_.render)`,
so `summon[Show[InversePower]]` **did not compile**: "Ambiguous given instances: both given
instance given_Show_InversePower in object InversePower and value showInversePower in object
InversePower". Declaring an instance twice is not twice as good. **The reason nobody noticed is in
the test**: `InversePowerSpec`'s "showInversePower" case reached it by NAME, which resolves
directly and never asks for an implicit, so the one test covering this never took the route that
was broken — the same shape as the #743 test that asserted a string its renderer could not
distinguish. The two are merged into a single NAMED given, which keeps that call site compiling
and makes the summon work.

  **The `Show` tests in `CatsKernelSpec` were mostly not testing `Show`.** `x.show` on a
`NumberLike` is the METHOD, not `cats.syntax.show`, because a member always wins over an extension
— so `ExactNumber`, `Number` and `Field`'s `should not be empty` assertions exercise
`NumberLike.show` and would pass unchanged if the instances were deleted. Only `Rational` reaches
the syntax, not being a `NumberLike` since #653. The new tests spell out `Show[X].show(x)`, and one
of them pins the shadowing so the distinction is not quietly lost again.

  **Three of the five new tests fail against the unfixed code**, and the one that matters fails by
throwing `unable to parse 0.785±2%`, which is the argument for the rule rather than a restatement
of it. The other two pass either way by design and say so: one asserts the PREMISE — that a value
whose `show` and `render` differ still exists, without which the rest of the block would pass while
testing nothing — and one documents the shadowing. The `InversePower` test does not fail against
the unfixed code either; it fails to COMPILE, with the ambiguity error above.

  **The type diagrams are checked now, and they had gone stale twice** (#752, closing it).
`packageGraphCheck` has covered `docs/diagrams/packages.mmd` since #645, and nothing covered the
six type diagrams or `index.md` beside it. **`mermaidDiagramCheck` does for those what
`packageGraphCheck` does for that one**: regenerate into a temporary directory and fail if the
result differs from what is committed, naming the files and the task to run. It runs in CI as a
step of the existing `build` job, so it adds no required status check and branch protection is
untouched.

  **Twice is a rate, not an accident.** The committed diagrams were stale through #653, #657 and
#652, which is what #650 found; and at #746 regenerating gave **115 changed lines in `core.mmd`, of
which only 27 were that PR's rename** — the other 88 being accumulated drift, including #704's
deleted `Fuzziness` instances. Both lapses were noticed only because somebody regenerated for an
unrelated reason. A diagram nobody regenerates is documentation that has quietly stopped describing
the code, and #650 said as much while leaving the check itself as a decision.

  **It was drifting again while this was being written.** #750 above changes three `*` declarations,
and regenerating on that branch gives exactly three changed lines — in `AbsoluteFuzz`, `Fuzziness`
and `RelativeFuzz`. Those three are committed here, so the diagrams match the code as of #750.

  **A byte comparison is only honest if the bytes are a function of the code**, so the three
properties it rests on were measured rather than assumed: the generator is **idempotent** (run twice
in one clone, identical), its output is **path-independent** (generated in two clones at different
absolute paths, identical byte for byte), and it costs **about ten seconds** after the compile the
job already does. Line endings are normalised, as `packageGraphCheck` does, so a checkout with
`core.autocrlf` on does not read as staleness. `packages.mmd` is excluded by name: it shares the
directory and nothing else, and without that exclusion it would be reported as an orphan on every
run.

  **`generateMermaidDiagram` can fail now, and that is the part worth keeping.** It used to end
`if (exitCode != 0) log.error(...)`, so a subprocess that exited non-zero left the task **green**.
`MermaidMain` exits 1 deliberately when it extracts no types — a guard written for #645, after a
tasty-query too old for the compiler's TASTy wrote six empty diagrams over the real ones — so the
thing that failed was reporting it correctly and the thing that asked was discarding the answer.
That is #645's own shape one layer up, and #217's before it. Every failure in the generator is a
`sys.error` now, and a run that exits 0 having written nothing is an error too.

  **The check was proved to fail before it was trusted**, in all three directions: a reverted
`core.mmd` gives "core.mmd is out of date", a deleted `top.mmd` gives "generated but not checked
in", and a stray `legacy.mmd` gives "checked in but no longer generated, so delete it". A check
that has never failed is exactly the thing this issue is about. **Not covered**: the non-zero-exit
path itself, which needs a broken tasty-query to reach and has no natural case — said here rather
than left to be found.

  **And it prints the diff, because regenerating is still a manual step.** The check detects
staleness; it does not fix it, exactly as `packageGraphWrite` stands beside `packageGraphCheck`.
So a failure that only names the file makes you regenerate locally just to find out what moved.
It now prints a unified diff per stale file — `-` what is committed, `+` what the build would
write, as `git diff` reads — with three lines of context, so three changed signatures in a
thousand-line diagram show up as three changed signatures in the CI log. It is a longest-common-
subsequence diff written out in the build rather than a call to `diff`, so it behaves the same on
every platform and needs nothing on the PATH; sixty lines per file, then a count of the rest,
since a Scala bump can move most of a diagram and a CI log is not the place to read that. **A new
file gets its line count rather than a diff** — every line of it is an addition, and printing a
whole diagram says less than "94 lines" does.

  **Rule 1's gate is a ratio now, and the absolute side reads it at the value** (#750, closing it).
This is the half of the absolute-versus-relative problem that #744's typing exposed and did not
fix, and which that step left standing as a NOTE. **`doublePrecisionFloor` is gone.** There is one
floor, `relativePrecisionFloor` -- a RATIO, `IEEE754.UnitRoundoff * 4` -- and the absolute side
reads it through `precisionFloorAt(value)`, which converts at the value because the value is what
carries the units. Two constants that must stay numerically equal are a defect waiting for someone
to edit one of them, which is exactly how #743 happened; now there is only one.

  **The old constant was right at 1 and wrong everywhere else, by the whole ratio.** Four unit
roundoffs of relative error is double-precision noise at any magnitude; four unit roundoffs as a
HALF-WIDTH is noise only near 1. At 0.001 the gate was some 4000 times too loose, so a genuine
uncertainty was taken for rounding and combined in quadrature with the shape kept; at 1000 it was
some 250 times too tight, so rounding noise was convolved as though it were a measurement, and
convolution promotes Box to Trapezoid to Gaussian. Rule 1 exists to prevent precisely that
promotion, and whether it ran depended on how far the value happened to be from 1.

  **Measured in both directions over nine magnitudes, 2.5E-12 to 2.5E+12**, by calling
`Fuzziness.combine` on a pair of operands directly, which is the stage that reaches Rule 1 before
the operation's own rounding fuzz is folded in. Give each operand a fuzz of **exactly half an ULP
of its own value** -- representation noise by construction, so Rule 1 should fire at every one of
the nine: before, it fired only up to about 2.5 and then stopped; after, it fires at all nine. Give
each operand a **genuine one part in 1E7**, far coarser than rounding at every magnitude, so Rule 1
should fire at none: before, it fired at 2.5E-12; after, at none. In each table the crossover sits
wherever the absolute fuzz happens to cross 4.44E-16 -- at a value of about 4 in the first and
about 4E-9 in the second -- so where the rule changed its mind depended on the fuzz's RELATIVE
size, which is exactly the dependence a correctly dimensioned gate does not have. After the fix
neither table has a crossover at all.

  **The value is threaded from where it is known, not guessed inside the rule.** `Fuzziness.*`
takes it as a third argument and `applyRules` still never sees a value -- it is handed a floor
already in its own dimension, as #744 arranged. `combine` supplies the larger of the two operands'
magnitudes; `dyadicFuzziness` prefers the RESULT's own value where the result has one, since that
is the number the combined fuzz will be attached to, and falls back to the operands' otherwise.
`RelativeFuzz.*` takes the parameter and ignores it, which is the honest signature for a side whose
floor is already dimensionless. **The larger of the two is the right fallback, and the callers show
why**: of the four production calls to `combine`, two pass a value and a zero, so the larger IS the
value; `algebra.eager.Real.plus` passes two operands and is the absolute path, where a sum does sit
on the scale of the larger; and `Real.times` is the relative path, which ignores the argument
altogether. So the only caller that can observe the choice is the one the choice is right for.

  **Seven expectations moved, and all seven are this defect.** The gate's whole purpose is to keep
double-precision noise out of the convolution, so a change to it shows up as a rendered digit or a
stored shape and nowhere else; no test changed its subject. Three are the same sum, `1 + 𝛑`,
asserted in `NumberSpec`, `RealFieldSpec` and `ExpressionSpec`, where `[38]` becomes `[68]`. Two
are the commuted pair in `TopSpec`, `e^(-1 + e^e)` and `e^(e^e + -1)`, the longest chain in the
suite: its intermediate values are of order 1E6, where one ULP is about 2E-10, so every term in it
is machine noise relative to its own value and the fixed absolute gate missed all of them. Each was
a `RelativeFuzz(4.68E-15, Gaussian)` -- the giveaway, a Gaussian being what repeated convolution
leaves behind -- and is a `RelativeFuzz(8.11E-15, Box)` now.

  **The last two are #743's own regression tests, and one was green on the very thing it was
written to forbid.** It asserted a rendered string, under the name "keep a Box a Box". But
`getQualifiedString` computes its brackets as `if (shape == Gaussian) "()" else "[]"`, so **Box and
Trapezoid render identically** and the assertion could not see the distinction its own name is
about: it was passing while the fuzz it described was a `Trapezoid` of 1.1208E-15. Both #743 tests
now assert the fuzz OBJECT -- magnitude and shape -- through a helper that pulls it off the
`FuzzyNumber`, and a third is added at a value where the fuzz is genuine rather than rounding, to
catch the new floor over-reaching in the other direction. Each of the three was checked by pinning
the floor back to a constant and watching it fail.

  **Five MiMa problems, and they are the mirror image of step 3's none.** There the opaque types
broke every source caller and erased to `double`, so MiMa saw nothing; here the erasure is what
breaks -- an added `Double` parameter on the abstract `*` and its two implementations, and the loss
of the constant that `precisionFloorAt` replaces. Both halves of one change, and the window pays
for each in the coin the other does not spend.

  **129 further MiMa problems**, across number-core (83), number-algebra (29) and number-expression (17); `parse`, `dimensions` and `top` are untouched — #681 adds a method and removes none, so it needed no filter of its own, while #234 removes two and #286 removes two classes from each of two modules. #704 adds **four**, #712 **nine** and #706 **one**, listed with the others below. #666, #680, #702, #707, #710 and #714 add none between them: #666, #680, #707, #710 and #714 change behaviour and no signature, and #702 adds a member to a **sealed** trait, which no caller outside the file can implement, so MiMa does not count it a break (checked by removing one existing filter and watching it reappear by name). (MiMa prints nothing when it passes, so that was checked by clearing `core`'s filters, which reports 88 problems, and restoring them, which reports none.) #684, #479 and #724 add none either: the first touches only the build and the docs, and the other two change the bodies of existing overrides (#724's `given Eq[Expression]` keeps its signature and gains an anonymous implementation class, which MiMa does not count). #718 adds none either, being a test and a NOTE. #728 adds **one**, in number-expression, for the deleted `phiApprox`. #731 adds none, changing seven method bodies and adding one concrete `protected` method to a trait, and #735 adds none either, changing two more; #730 adds none, overriding `toString`, which every class already has, #739 adds none, changing one method body, and #738 none either, changing two more. #689's rendering item adds none as well, although it adds two public methods — `Rational.renderToPlaces` and `Fuzziness.decimalPlaces` — because MiMa counts additions as breaks only for traits a caller can implement, and both are on objects or concrete classes; item 2 adds none either, changing one parser production and adding one value to a package object. #743 adds none, changing one value. #746 adds **39**, which is the largest count of this release and the reason the rename wants the open window: nine are classes that went away (the type, its companion, `Real.NaN` and the four nested typeclasses) and the other thirty are signatures that merely NAMED it -- all 24 `Constants` members, `Field.atan`, `BaseComplex.atan` -- which is the measure of how far a public type name reaches. #744 adds **one**, for `DoublePrecisionTolerance`, its two neighbours having been added after 1.12.0; its step 3 adds none at all, because an opaque type over `Double` erases to `double`, so the constants it retypes keep the signatures they had. #750 adds **five**, all in number-core, and they are what step 3's none looks like from the other side: **four** for the extra `Double` on `*` -- one apiece for the three declarations losing the old signature, plus a `ReversedMissingMethodProblem` for the abstract one GAINING the new one, which is how MiMa counts an addition to a trait a caller can implement -- and one for the removal of `doublePrecisionFloor`. #752 adds **none**, and adds no tests either: it touches the build, the CI config and the docs, like #684 — its own check is the test, and it was exercised by making it fail three ways before it was trusted. #732 adds **one**, in number-algebra, and the count is the measurement: merging the two `Show[InversePower]` instances into a single NAMED given keeps `showInversePower()`, which is the signature the `implicit val` had, so the only member that goes is the anonymous `given_Show_InversePower()` — the one nothing could name, which is why it was safe to lose and why nothing could use it. #755 adds **seven**, all in number-algebra, one per per-type `Show` instance it removes: SEVEN and not eight, because `InversePower.given_Show_InversePower()` is #732's filter just above, and the one given it adds costs nothing, `object Renderable` being an object rather than a trait a caller can implement. #757 adds **ten**, all in number-core, and the gap between ten and the five instances it removes is the entry's own finding: each is declared on the trait `CatsKernelInstances` and inherited by the object `CatsKernel`, and MiMa counts both. Its change to `showNumberLike`'s shape adds none at all, type parameters erasing exactly as #744's opaque types did. #745 adds **one**, for the renamed `Rational.renderExact`, and adds no tests: its 48 changed lines in `RationalSpec` are the name and nothing else. **4351 tests pass, 0 fail, 9 pending, and no warning from any library source** — four come out of `worksheets`, from a clean build of the `.sc` files #684 put on the compiler's path; they predate this release and no entry here touches them — five of them written for #681, four for #680, eleven for #702, five for #707, fifteen for #704, seven for #710, four for #712, one for #714, four for #706, four for #479, five for #724, four for #718 and ten for #731. #735 rewrites one of those ten and adds one more, besides editing `ExponentialSpec`'s own, so it gains one. #730 adds four, #739 five and #738 five, besides the two in `MaybeFuzzySpec` that #738 rewrites. #689's rendering item adds twelve — five in `RationalSpec`, four in `RealSpec` and three in `FuzzinessSpec` — besides the four it rewrites, which are the four that had pinned the defect; its item 2 adds the two `ExpressionParserSpec` tests that are the first the suite has had for γ in the parser. #743 adds three and rewrites none: nothing in the suite had been exercising the band it corrects. #746 adds none and rewrites none: a rename that needed a test would be a rename that changed behaviour. #744 adds nine: six in a new `IEEE754Spec` for steps 1 and 2, and three in `NumberLikeSpec` for step 3, which are the measurement of #361 and were each checked against the old predicate before being kept. #732 adds **six** — five in `CatsKernelSpec` for the contract and one in `InversePowerSpec`, which does not fail against the unfixed code but fails to COMPILE there, the ambiguity being a resolution error rather than a wrong answer. #757 adds **three**, all in `CatsKernelSpec`, and rewrites none: the four lines the deletion broke compile unchanged once `showNumberLike` is parameterized, which is itself the finding. #755 adds **five**, all in a new `RenderableSpec`, and rewrites one: `InversePowerSpec`'s `showInversePower` case, which asked for the instance BY NAME, which is the very thing #732 found was not testing resolution. #750 adds **two**, both in `FuzzinessSpec` — the three-row conversion check on `precisionFloorAt`, and the over-reach guard at a genuine 1E-10 that proves Rule 3 still exists — and rewrites **eight**: #743's three in that same file, the three renderings of `1 + 𝛑`, and the commuted pair in `TopSpec`. (Thirteen further call sites across `FuzzinessSpec` and `FuzzinessSpec2` change only to pass the new argument, so no expectation of theirs moves.) Each of the three in `FuzzinessSpec` was checked by pinning the floor back to a constant and watching it fail. **NOTE that every figure in this paragraph is the SUM OF THE PER-MODULE SUMMARIES, which is not `testAll`'s aggregated TOTAL**: that stands at 4496 here, 145 higher, for the reason build.sbt's own comment beside `testAll` gives — neither JUnit interface emits a summary, so core's Java tests appear in no per-module line and only in the TOTAL. The running figures are kept on the one basis so that this release's arithmetic stays comparable with itself, but the TOTAL is the figure that would notice a module falling silent. The pending count falls by one across #479, which is the `pendingUntilFixed` that was holding its own correct answer. The count goes DOWN by two across #704 despite those fifteen, because deleting the two dead `Fuzziness` instances takes their two `checkAll` lines with them, and those were seventeen properties: four for `eqv` and thirteen for `partialOrder`. The sweep's own count was 4231, six fewer than the 4237 at the gamma commit, and those six are exactly accounted for: `RepresentationSpec`'s three-test "deprecated Factor aliases" block becomes one test of the names it forwarded to, `TranscendentalSpec` loses "expression pi" and "expression e" (which only asserted what the wrappers wrapped), `AtomicExpressionSpec` loses "have Pi as expression" for the same reason, and `memberOf` moves from passing to pending. Everything else in those specs is re-pointed rather than dropped: `Pi` and `E` answer the `normalize`, `materialize`, `simplify` and `render` questions their wrappers used to, `sin π = 0` is asked through `UniFunction(Pi, Sine)` since `function` belongs to `Transcendental` and `Pi` is a `ScalarConstant`, and `L2` carries the one test that needed a real `Transcendental`.
* Version 1.12.1 (fuzz), never published on its own and released as part of 1.13.0 above: **a fuzzy Number no longer pretends to be an Int or a Rational** (#679, closing it, and the first half of #682). A fuzzy number is a measurement rather than a point on the number line. `Number("9.8*")` is 9.8 ± 0.05, which is as likely to be 9.80 as it is to be 49/5, so recording it as the `Rational` 49/5 asserts a precision that was never measured. The invariant is one line in `FuzzyNumber.apply` and it is now total: **if `fuzz` is defined, the nominal value is a `Double`.**

  **This was already half-done, and the half that was missing was the common case.** 1.10.1 added `Rational.exceedsPrecision` and used it here, converting a fuzzy Rational to a Double when the Rational was *finer* than the fuzz warranted. That guards against over-precision and it left the ordinary case untouched: 19/2 has a resolution of 0.5, coarser than a fuzz of 0.05, so `Number("9.5*")` stayed rational. `exceedsPrecision` itself is kept — it is public and tested, and removing it would break binary compatibility for nothing.

  **The payoff is that the shape of a `Value` becomes evidence of exactness, which is what three separate pieces of code already assumed it was.** `GeneralNumber.isRational` and `isInteger` test the shape and nothing else, and their scaladoc has always claimed "true if exact and …"; that claim is now true of the code without the code changing. `NumberSet`'s `Q`, `Z` and `N` are defined in terms of those two and `toBigInt`, so **`Q.isMember(Number("9.5*"))` is false** where it was true — not by adding the exactness conjunct that `isMember`'s scaladoc has always promised, but by removing the thing that made the conjunct necessary. #682 worried that tightening `Q` would leave a measurement in no set at all; it does not, because `R.belongsToSetExclusively` is `!isComplex && !isRational && !isInteger`, so a fuzzy 9.5 lands in **R**, which is the right answer for a measurement. `NumberLike.memberOf`'s scaladoc, which claimed a fuzzy number belongs to none, is corrected rather than the code.

  **#679 is fixed outright, and it is fixed by deletion rather than by a new branch.** `GeneralNumber.transformMonadic` dispatches on the shape of the *result* `Value` and recomputes fuzziness only on the `Double` branch; on the `Int` and `Rational` branches it carried the operand's `Fuzziness` across with the operation's derivative never applied. Since `doDivide(n)` is `doMultiply(Number.inverse(n))` and `Number("9.5*")` parsed to 19/2, whose inverse is 2/19, dividing by a parsed decimal was wrong by the square of the divisor. The Foucault pendulum solved for g gave **95%** where the arithmetic says 1.05%. There is now no Rational-shaped fuzzy value for it to dispatch on, so the Double branch runs: `RelativeFuzz(0.010526315789473684, Box)`, exactly the value 1.12.0's `pendingUntilFixed` stated as correct. That test is now a live assertion, which is the whole point of pinning the right answer rather than the measured one.

  **Two more cases of the same dropped fuzz came to light, and one of them had been recorded in a comment for who knows how long.** `FuzzinessSpec`'s "be likely for 5.0040" multiplies `1.251` by `4.00*`. Both operands are uncertain — the second says so outright, the first by `Fuzziness.fuzzForDouble`'s convention that a decimal of more than two places is uncertain in its last digit — and their relative fuzzes, 3.9968E-4 and 0.00125, stand in a ratio of 3.13, well inside the `negligibleRatio` of 10 that 1.10.1 derived. Keeping both operands Rational dropped the first entirely. The two boxes now convolve, as a `Trapezoid` whose half-widths sum to the tolerance; the test asserted the lossy `Box(0.00125)` and carried `0.0016496802557953638` beside it in a comment, which is the answer it gives again. And negating `1.*` moves from the Int branch, which copies the fuzz verbatim, to the Double branch, which normalizes it: the same quantity expressed as `RelativeFuzz(0.5, Box)` rather than `AbsoluteFuzz(0.5, Box)`, and the commented-out line already sitting beside that assertion is the one that is now live. That absolute-versus-relative split is #680 and this moves one more case onto the relative side of it.

  **What it costs, and this is the one place where it costs rather than buys.** `Constants.sGamma` is 50 decimal places and `sPhi` is 104; both were fuzzy Rationals and both are now Doubles, so the digits past the sixteenth are gone. A trailing `*` is not what made them fuzzy — the decimal places are, by `Fuzziness.fuzzForDouble`'s convention — which is why `sPhi` is affected despite not having one. Nothing in the suite consumed the extra digits: `gamma.render` already truncated to 17 significant figures, as `ConstantsSpec` asserts and as is unchanged, and `QuadraticEquation.phiApprox` documents itself as "approximately 1.6180339887498948". But the loss is real, and it leaves both constants stating a fuzz their value cannot support — `AbsoluteFuzz(5.0E-51)` on a Double whose own ULP is 1.1E-16. **A number known to more places than a `Double` holds wants a representation that is neither a `Double` nor a `Rational`**, which is #689 rather than something to fix by relaxing the invariant, since that would put the category error back. The only other visible change is cosmetic: `show` renders a fuzzy 100 as `100.0±0.5%` rather than `100±0.5%`, because `show` returns the percentage form only when it is strictly shorter than `render`, and the trailing `.0` that was always in `render` for a Double-backed fuzzy number is no longer hidden by Int backing.

  **Not fixed here:** the second half of #682. `NumberSet.isMemberOfSuperSet` recurses into *itself* rather than into `isMember`, so it returns true for every value and every set, and the super-set conjunct of `isMember` has never decided anything. Making it recurse into `isMember` is not the fix — it would ask `C.isMember(x)` of every number and leave nothing in any set — because C, R, Q, Z and N here are a partition into *exclusive* sets, which the notion of a super-set chain does not fit. Removing the method is a binary break, so it waits for a release that can take one. The reasoning is recorded as a `CONSIDER` on the method. #681 is also unaffected: `GeneralNumber.power` discards the exponent's fuzz through `toNominalRational`, which converts a Double to a Rational on the way, so the invariant does not reach it.

  **4237 tests pass, 0 fail, 9 pending, 0 warnings** — against 1.12.0's 4236 / 10, the difference being the one `pendingUntilFixed` that became a live assertion. Binary compatibility is unaffected: no signature changes, and MiMa needs no new filters.
* Version 1.12.0 (tests): **the eighty-three tests that were written and switched off are now run** (#677, closing it, and closing #610 and #606 with it). #674 dealt with the 53 bodies that were *empty*; this is the second population in the same files, which that scan missed: 80 test declarations that are themselves commented out, and 3 whose live body holds nothing but commented-out code. The distinction is the one that matters. An empty body is a test nobody got round to writing. **A commented-out body is a test somebody wrote, ran, and switched off**, so each one is a report of something, and the first job was to find out what.

  **The test count goes from 4170 to 4234** at that first commit — the disabled-`pending` work below takes it to 4236 — and every one of the 64 is accounted for: +27 in `MillSpec`, +16 from the field laws, +8 in `FuzzyNumberSpec`, +4 in `ExpressionMatchersSpec`, +3 in `InversePowerSpec`, +2 each in `ComplexSpec`, `RealSpec`, `OperationsSpec` and `expression/.../parse/ShuntingYardParserSpec`, +1 each in `NormalizeIntegrationSpec`, `RealAlgebraicInstancesSpec` and `BenchmarkSpec`, and −5 for the five live tests that went with the deleted `core/.../mill/ShuntingYardParserSpec`.

  **47 of the 83 were compile casualties of the module split** (#610), written against `Real`, `Field`, `Expression`, `materialize`, `convertMillExpressionToExpression` or `representation` — none of which `core` has any more — and commented out rather than re-pointed. `MillSpec`'s 27 RPN and infix cases are the bulk of it, now checking `CoreMillExpression.value`, which is what this module can say. `FuzzyNumberSpec`'s eight go through `doMultiply` and `doPower`; `ComplexSpec`'s two through `BaseComplex`'s own members; `RealSpec`'s two write e² as `Number(2, NatLog)`; `OperationsSpec`'s two through `exp` and `log`, there being no `doExp` anywhere and `doLog` being private. `ExpressionMatchersSpec`'s four go through `Expression.matchSimpler`, which is what `em.matchSimplifyDyadicTerms` became. **Every one of them passes**: not one was a disabled failure.

  **28 were abandoned duplicates**, deleted with the reason recorded. `core/.../mill/ShuntingYardParserSpec` goes entirely — all twelve of its tests, the seven commented and the five live, are live in `core/.../mill/ExpressionSpec`, which has one more besides, so it was an abandoned ancestor rather than an unrun destination, the same shape as `core/src/it` in #639. `EagerSpec`'s fourteen `~=` cases sat under a dangling `behavior of "SUM"` and are, uncommented, character-for-character the live `~=` table at the top of the same file — except the first, which is that table's first test with its assertions replaced by a doubly-commented `x.sum(y)`. It was a copy made to be rewritten against a `sum` method nobody wrote. `NumberSpec`'s two atan tests are the two live ones immediately above them. `ConstantsSpec`'s phi cannot be said from `core` at all and is checked in `algebra` and `expression` already; its one unique assertion was stale, phi having materialized as `(0.5 + √1.25)` since #655. `NewtonSpec`'s `worksheet` was five `println`s and no assertions.

  **Two of them reported real defects.** `Pi.getPoints` held its coordinate in a **`lazy val`**. `LazyList.continually` takes its element by name, but a memoized lazy val yields the same `Double` every time — and the x and y streams read the *same* val — so every one of the n points was the identical point (x, x), the filter kept all of them or none, and `calculatePi` returned **4.0 or 0.0, never pi**. That is the whole of #606: `BenchmarkSpec`'s test was commented out as one that "takes a long time and may fail", and it failed every time. A `def` fixes it; **the test was run against the unfixed code first**, where it reports 0.0. It is restored without its `milliseconds shouldBe 800.0 +- 650`, which measures the machine rather than the code, and without the Slow tag, since at N = 100,000 it takes well under a second. **Its `Random` is seeded, and that is the other half of "may fail"**: a Monte Carlo estimate of pi from N samples has a standard error of 4·√(p(1−p)/N) with p = π/4, about 0.0052 at N = 100,000, so the original tolerance of 1E-2 is under two sigma and the test would fail about one run in sixteen even with the estimator correct — as it did on the first full run here, at 3.15384. A seeded `Random` makes it deterministic, which is what a test wants. Separately, `NumberSpec`'s **live** "be pi/4 for 1/1" used `===`, whose `Boolean` was discarded, so it ran and asserted nothing — the same silent-zero shape this issue is about, found while deleting the two commented tests beside it.

  **And one had been waiting on a fix that has since landed, which is what a window is for.** `RealAlgebraicInstancesSpec`'s only test exercised `realField`, which did not exist. The NOTE left in `RealAlgebraicInstances` during #668 recorded exactly why: written out, 56 of the 57 field laws passed, and the single failure was `fromDouble`, an arithmetic defect in `Number` filed as #665 — fixed earlier in this same release. Measured again: **all 57 pass**. So `Field[Real]` is added, `RealAlgebraicInstancesLawSpec` checks `field` rather than `commutativeRing`, and the test is restored. That spec checked **zero** properties before 1.12.0, 41 after #668, and 57 now.

  **`InversePowerSpec`'s four were the only ones where the answer was neither restore nor delete.** Three asserted an API that does not exist — `*` by another `Eager` (it is `Scalable`'s, taking a Rational or an Int), `/` at all, and `compare` against a `WholeNumber` (it takes a `Functional`) — and writing them against what does exist turned up two things worth pinning. `*` scales **inside** the root, so √4 scaled by 3 is √36 and the comparison must come after `normalize`. And a root cannot be compared with a whole number by any route: `compareExact` answers `None` for anything that is not an `InversePower` of the same degree, the gap its own TODO records as #549, so the new test pins the `None` and will fail when #549 closes. The fourth, `doScale`, asserted that it multiplies — `squareRoot(4).doScale(WholeNumber(3))` was expected to be 6. It takes the root of its own radicand and raises the **argument** to that power, so it is 3² = 9, and it returns an `Option` besides, which means the original could never have passed even had the arithmetic agreed.

  **A third commented test reported a real defect, and it took measuring to see it.** `doMultiply` leaves the fuzz *relative* while the `multiply(Field)` path leaves it *absolute*; the quantity is the same — relative 0.5 of a value of 2 is absolute 1.0 — so the restored `FuzzyNumberSpec` tests normalize to absolute and then assert exactly what the commented versions asserted. That much is an inconsistency rather than an error, filed as #680. But the Foucault *inverse* test disagreed by more than shape, and calling that the same inconsistency would have been wrong: measured against the `Expression` route, which gives 1.05% and is what the arithmetic says (t = 9.5 ± 0.05 is 0.526% relative, and squaring doubles it), the core route gives **95%** — too wide by t² = 90.25.

  The cause is **#679**. `GeneralNumber.transformMonadic` dispatches on the shape of the *result* `Value` and recomputes the fuzziness only on the `Double` branch; on the `Int` and `Rational` branches it calls `make(v, rep)`, which carries the operand's `Fuzziness` across with the operation's derivative never applied. `Number("9.5*")` parses to the `Rational` 19/2, so **every fuzzy number written in the decimal-literal syntax takes the wrong branch** — the `Double`-backed one that gets the right answer has to be built by hand. Since `doDivide(n)` is `doMultiply(Number.inverse(n))`, dividing by a parsed decimal is wrong by the square of the divisor; `sqrt` is wrong by 2√x; and `negate`, for which copying the fuzz is accidentally correct, is the operation that hides it from anyone reading the code. The `CONSIDER` on that line, #337, had recorded the observation for years as a question about exact cases. It is not only about exact cases. The test is restored pinning the wrong value, with the arithmetic and the cause written out beside it, so that it fails when #679 is fixed.

  Not in scope, and worth knowing: `expression/.../mill/ExpressionSpec` is a strict subset of `expression/.../parse/ShuntingYardParserSpec`, all thirteen of its tests duplicated there and live. That is a duplication finding, not a disabled-test one. #398 is a different population again — commented-out *lines* inside live bodies — which this scan does not count. The scanner itself is kept, as `tools/find_hollow_tests.py`: it finds all three populations, exits non-zero when it finds any, and has a `--selftest` covering the eight tokenizer cases it got wrong while it was being written. It is not wired into CI here, but it is the build check the issue asks for, and the reason to have one is that the whole problem with a test that checks nothing is that nobody notices.

  **A test that pins a known defect now uses `pendingUntilFixed`, which nothing in the repository used before.** The habit had been to pin the *wrong* value with a NOTE naming the issue, so that fixing the defect turns the test red. That works, but it leaves the suite asserting something false, and a later reader cannot tell a pinned bug from intended behaviour. `pendingUntilFixed` states the **correct** value, reports the test as pending while the defect lives, and fails with "the code block was expected to fail, but it succeeded" the moment it starts passing — the same automatic notification, with the truth in the file. Converted: the Foucault inverse fuzz (#679), `InversePowerSpec`'s `compareExact` across types (#549, split into two tests so the three live assertions are not swallowed), and `CompositeExpressionSpec`'s mixed exact-and-fuzzy product (#479). Two cautions learned in the doing: the block **must come last**, because `pendingUntilFixed` throws `TestPendingException` and anything after it silently never runs; and under this build's `-Werror` the discarded `Assertion` needs an explicit `: Unit`, which is the compiler catching the very discarded-value shape that made `NumberSpec`'s `===` assert nothing.

  **It paid for itself immediately, on #199.** Two tests in `FuzzyNumberSpec` opened with `pending // Issue #199` as their *first* statement, so the four assertions in each had never executed — a disabled test in a body that is neither empty nor commented, which is a shape `find_hollow_tests.py` cannot see. Run for the first time under `pendingUntilFixed`, the **sin** case passes and is now live; the **tan** case still fails and stays pending. So #199 is real but narrower than the pair implied, and that is recorded on the issue. #479 earned a correction too: its `CONSIDER` asks for `AbsoluteFuzz(0.1, Box)`, but 2.0 ± 0.1 times an exact 2 is 4.0 ± **0.2** — the assertion was twice too wide, the proposed fix half too narrow, and the input's *absolute* 0.1 reappearing as the result's *relative* 0.1 is #680's shape confusion showing up as a magnitude error.

  **Then the same treatment for the other nine bare `pending`s**, in `AbsoluteFuzzRenderSpec` (4, all #203), `HyperbolicSpec` (2), `SeriesSpec` (#197), `LaTeXParserSpec` (#176) and `MaybeFuzzySpec` (naming nothing). Every one was the first statement of its test, so not one of those bodies had ever run. **Two more come back to life.** `SeriesSpec`'s "evaluateToTolerance n" **passes** — and #197 is *closed*, so the test was waiting on a fix that landed long ago with nothing to prompt anyone to switch it on, probably #657's convergence rework. That gives a mechanical rule worth keeping: **a `pending` naming a closed issue is a test waiting to be re-enabled.** `LaTeXParserSpec`'s #176 case turned out to be an **empty** body wearing a `pending` — there was never an assertion for it to hold back — so rather than invent the parse tree it ought to produce, which would make a wrong guess indistinguishable from the defect, it pins what is true today with the spec's own `assertFails` helper and will break when #176 makes the input parse.

  **Two more findings by elimination.** `HyperbolicSpec`'s pair named "#187 or #193" and "Issue #XXX"; #187 is closed and both still fail, so the cause is **#193**, and the NOTEs now say so instead of offering a choice. And one of that pair asserted nothing even with the `pending` gone: its last line was `((c * c) - (s * s)).materialize ~= (Eager.one)`, and `~=` returns a `Boolean`, so the value was discarded — the `===` shape of #677 again. It has a `shouldBe true` now.

  **And the last one was wrong about the code, not the other way round.** `MaybeFuzzySpec`'s `Angle` case was the one bare `pending` naming no issue, and with the `pending` gone all three of its assertions failed — which looked at first like an unreported defect. It is not. An `Angle`'s fuzziness is in units of π, like its value, so `Angle(0.25 ± 0.01)` is 0.7854 ± 0.0314 radians: `asAbsolute`'s `7.85(31)E-01` is **correct**, and the test's `"0.78(1)"` had read the ±0.01 as radians. The second expectation named `show` but held the value of `render`. So the expectations were rewritten to what the code actually produces, measured — `render` = `0.25(1)𝛑`, `show` = `0.785±4%`, `asAbsolute` = `7.85(31)E-01` — and the test is live. One real finding survives the measurement and is filed as #683: on an *exact* `Angle`, `show` and `render` agree (both `¼𝛑`); on a fuzzy one they diverge, `show` dropping to radians-with-a-percentage while `render` keeps the π units. Which is right is a question for the issue, not for this PR.

  **Four of the eleven disabled tests came back to life**, then: #199's sin case, #197's `evaluateToTolerance n`, #176's empty body and this one. The six that remain pending are genuine: #203's four and #193's two. The final count is **4236 tests**, 10 pending.
* Version 1.12.0 (tests): **the 53 empty test bodies are written** (#674, closing it, and closing #506 with it). A test declared with an empty body is run, throws nothing and is reported as passing, so the suite count went up and nothing was checked. They were spread over 13 spec files; `WholeNumberSpec` alone had 17, covering almost the whole public surface of `WholeNumber` including `isZero` and both comparisons — which are three of the four questions #665 turned on.

  **The test count goes DOWN, from 4173 to 4170**, which is the clearest statement of what was wrong: filling a body adds no test, because the declaration was always being counted. The three that disappear are declarations naming methods that do not exist anywhere in the codebase — `doScaleInt` in `WholeNumberSpec` and `parseToMillExpression` in both `ExpressionSpec`s — and they are deleted rather than written, with a NOTE in place of each.

  **Writing them turned up four things that reading would not have.** `NumberSet.isMemberOfSuperSet` is `maybeSuperSet forall (_.isMemberOfSuperSet(x))`, which recurses into *itself* rather than into `isMember`, so it bottoms out at `C` — which has no super-set — and is true for every value and every set; the super-set half of `isMember` decides nothing, and `memberOf` works only because each `belongsToSetExclusively` happens to be exclusive on its own. `Structure.asJavaNumber`'s scaladoc describes a narrower rule than the code implements, so `WholeNumber(42).asJavaNumber` is a boxed `Double` and not an `Integer`. `Series.evaluateToTolerance` takes terms *while* they exceed the tolerance, so it assumes they decrease: on an increasing series a tolerance above the first term returns zero rather than an error, and on a series that does not converge it does not return at all. And `AbstractInfiniteSeries.evaluateToTolerance` fails with a `MatchError` caught by its `Try`, not with the `ClassCastException` its own `@note` promises.

  One line of main source changes: `Number.factor`'s deprecation message read "Use representation", which is not the name of anything on `Number` — following it does not compile. It now says "Use rep". The same message on `CoreContext` and `NumberParser` is correct, their new name really being `representation`.

  **The scan that found 53 was a shortlist.** It matched bodies that are literally empty, so it missed the two that #506 names, which hold a `TODO implement test` comment — both are written here. It also missed 32 more whose bodies are *wholly commented-out code*: disabled tests rather than unwritten ones, several of them plainly commented out because they failed. That is a different and larger job, and not done here.
* Version 1.12.0 (core, correctness): **an exact value of 1E-324 or smaller no longer compares equal to zero** (#665, closing it). It did, while `isZero`, `compare` and `signum` on the same value all said it was not zero — and `Number.multiply` consults the first of those, through the stable-identifier pattern `case (Number.zero, _)`, so an exactly representable product came back as an exact 0. `Real.divide` collapsed the same way, by reaching `multiply` through the reciprocal. `Rational` arithmetic was right throughout; nothing below the tower was at fault.

  **Two places were asking a `Double` an exact question, not one.** `Value.isZero` was `maybeDouble(value).contains(0.0)`, so any `Rational` below the smallest subnormal underflowed to 0.0 and was reported as zero. Fixing that alone was not enough, and the second one is the more interesting: `Value.maybeInt` was written with `FP.tryMap`, **whose documented behaviour is to fall back to the left branch when the right-hand function fails**. For a `Rational` that means: try `Rational.toInt`, and when that correctly refuses anything not whole, convert to a `Double` and try again. 1E-400 is not whole, so it took the fallback, underflowed to 0.0, passed the `Math.round(n) == n` guard and came back as `Some(0)`.

  **That is what made `equals` asymmetric**, which is why the defect survived the first fix. `Value.isEqual` adds the two values and asks `isZero` of the sum, and `doComposeValueDyadic` dispatches on the *first* operand only — so `Rational(1E-400) + Int(0)` stayed exact and was not zero, while `Int(0) + Rational(1E-400)` was computed as `Int(0) + Int(0)` and was. A stable-identifier pattern calls `equals` on the *constant*, so `case (Number.zero, _)` took exactly the broken direction. Both methods now dispatch on the branch of the `Value` and answer each exactly, with no fallback between them.

  The guard is why this was not more visible: a `Rational` slips through `maybeInt` only when its `Double` is exactly integral, which in practice means it underflowed. `Rational(1, 3)` was always refused, 0.333… not rounding to itself.

  **This is the third defect in this window where two comparisons of the same pair disagree**, after #660 (`√8.compare(√2)` was 0 while `==` said false) and #655. The shape is always that one route drops to a `Double` or to a narrower representation and the other does not — the same shape as #512, where `Can.plus` converted its argument to the receiver's type and could only narrow. There it threw; here it silently truncated.

  Four tests in `ExactNumberSpec` — `signum`, `compare`, `isZero` and the new equality test — were empty bodies that ran nothing and passed. The three named ones are filled in here because they are exactly the questions the defect was about. **The regression tests were run against the unfixed code first**, where three of them fail. The remaining empty bodies in that spec are a separate matter. `Value.maybeInt` not truncating is now relied on by `doComposeValueDyadic`, so this is worth knowing if that dispatch is ever revisited: widening it to the *other* operand's representation would be the better fix, and is not done here.
* Version 1.12.0 (algebra, semantics): **an `Angle` now holds a representative of a point on the circle rather than the point itself** (#670, closing it). Arithmetic keeps whole turns — `𝛑 + 𝛑` is `Angle(2)`, not `Angle(0)` — and the circle appears only where something asks for it. **This is what lets one rule serve both cases**: an angle-valued result is modulated when it is rendered, while an angle on its way to a number of some other sort keeps its turns, so that `r × (𝛑 + 𝛑)` is 2𝛑r and not zero. Modulating at the point of addition cannot tell the two apart, because the difference lies in what happens next.

  **Most of the design was already built.** `Angle.render` and `show` have always modulated; `Eq[Angle]` has always compared normal forms. What came out was three `.normalize` calls on the arithmetic path — in `angleIsCommutativeGroup.plus`, in `Angle.+` (which therefore modulated twice), and in `ExpressionFunction.applyExact`.

  **BREAKING, for anyone comparing angles.** `==` compares representatives, structurally; `eqv` and `Eq[Angle]` compare points, by normalizing first. So `Angle(2) != Angle(0)` while `Angle(2) === Angle(0)`. Ask for `normalize` when the circle is what you mean. The class scaladoc says so.

  **`equals` was deliberately NOT moved onto the normal form, and that was the interesting part.** Doing it looks obviously right — it would make `==` and `Eq` agree for the first time — but it makes `Angle.pi == Angle.negPi`, and the expression layer relies on telling those apart to cancel a sum. `𝛑 + (-𝛑)` was then gathered as two equal literals into `𝛑 × 2`, turning a genuine zero into a whole turn: a wrong answer rather than a different representative. It also made `Angle.degrees(180)` match `case Angle.pi` in the exact-trig table, so `math"180°"` rendered as `𝛑`. Both were measured.

  **Instead, each point of use that cares about the circle asks for the normal form itself.** `SineCos.applyExact` now does, and it is load-bearing: the angle reaching `Sine` is `Angle(2)` rather than `Angle(0)`, so without it the exact case is missed and the fuzzy `Double` path answers `Real(-2.4e-16)` in place of an exact zero. Nothing had been checking `sin(𝛑 + 𝛑)`; there is now a test, run first against the un-modulated version to confirm it fails.

  Three `AngleSpec` assertions of the form `pi + pi shouldBe zero` meant a point but were written as a representative. They now assert both halves — that the sum keeps its turn, and that its normal form is zero — so they would fail again if addition went back to modulating. The `-2𝛑 … 2𝛑` escape hatch discussed on the issue is not implemented: for an exact angle the coefficient is a `Rational` and grows slowly, and the one real case is a `Real`-backed angle whose magnitude swamps its angular precision, where the trigger should be precision rather than a fixed window (#666).
* Version 1.12.0 (tests, algebra laws): **the `algebra` module has law specs for the first time** (#668, closing it). Five types are now checked against the laws they declare — `Angle`, `Number`, `WholeNumber`, `RationalNumber` and `Nat` — adding 173 properties and taking the suite from 3994 tests to 4167.

  **There were none before because of the build, not because nobody wrote them.** The module had no `scalacheck`, no `discipline-scalatest` and no `algebra-laws` on its test classpath: `.dependsOn(core)` is compile-scoped, so core's own test dependencies never reached it, and a `checkAll` here could not have compiled even if someone had written one. That is why every `checkAll` in the repository was in `core`, and it is why a commutativity failure in a declared `AdditiveCommutativeGroup` (#512) went unnoticed for so long.

  **The specs were run against the unfixed code first, which is the only way to know they check anything.** On the commit before #512's fix, `AngleLawSpec` fails **11 of its 22 properties**, the first counterexample being `Angle(WholeNumber(0)) + Angle(RationalNumber(-4/3))`. `WholeNumber`, `RationalNumber` and `Number` pass their laws unchanged — commutative ring, field, and additive monoid plus multiplicative group respectively.

  **`Angle.normalize` had a hand-written fast path that disagreed with the rule it was short-cutting.** It matched four special values *before* modulating, and `case WholeNumber(-1) => Angle.negPi` returned −𝛑 unchanged where `Radian.modulate` converts it to +𝛑. That rule is written down in `Modulo.normalize`, whose own comment reads "For angles: convert -π to π". So −𝛑 and +𝛑 were two normal forms for one point and which you got depended on the route: `Angle(-3).normalize` gave `Angle(1)` while `Angle(-1).normalize` gave `Angle(-1)`. **That made addition non-associative**, and the law spec caught it in about half its runs — 3 of 6 before the fix, 8 of 8 green after. Modulation is now the single authority, with the named instances re-attached afterwards, since naming is presentation and not arithmetic. `RationalNumber(Rational.two) => Angle.twoPi` had the same shape but is unreachable, `RationalNumber.normalize` having turned an integral rational into a `WholeNumber` first.

  **A property test that only sometimes catches a known bug is not much of a test.** The first version of the `Angle` generator reached the ±𝛑 seam only by luck, and the same code passed one run and failed the next. The generator now draws the wrap-around points deliberately.

  `Nat` gets only the additive half of its `Semiring`, and that is a fact about the representation rather than about the laws: it is Peano-encoded, so `combineAllOption` over a generated list builds the product as that many nested `Succ`, and a six-element list of values under twenty exhausted the heap. No generator range fixes it, because the list length is generated too.

  Two assertions in `ExpressionMatchersSpec` were passing on the old coincidence that `Angle.negPi` was its own normal form, and now assert the normal form instead. Behind them is a harder, still-open question, filed as **#670**: an expression whose result is an angle should be modulated, while an angle on the way to a number of some other sort should not, or `r * (𝛑 + 𝛑)` would come out as zero rather than 2𝛑r. `Expression.normalizeIfAppropriate` currently implements only the second half, deliberately. Measured dead ends are recorded on that issue so they need not be retried.
* Version 1.12.0 (algebra, correctness): **`Angle` addition is commutative again, and `Can.plus` is retired** (#512, closing it). The issue was a one-line CONSIDER — "eliminate this method and use with + instead" — and it was sitting on a live defect: **`Angle.pi + Angle.piBy2` threw `UnsupportedOperationException` while `Angle.piBy2 + Angle.pi` returned the right answer**, in a type whose own scaladoc says "It is also commutative in that the order of addition is irrelevant."

  **The cause is which way the conversion went.** `CanAdd.plus(that: Structure): Option[T]` fell back to `u.convert(asT)`, converting its *argument* to the *receiver's* type — and that can only narrow. `Angle.pi` holds a `WholeNumber` and `Angle.piBy2` a `RationalNumber`; a half cannot become whole, so the conversion returned `None`, which `Angle`'s group instance turned into a throw. The other order converted whole-to-rational and succeeded. The sibling `+` has no such bias, because it defers to the operands' own dispatch, which widens.

  **The fix is smaller than the issue asked for, because the casts were never needed.** `Angle`'s instance matched both operands as `CanAdd[Number, Number] @unchecked` to reach `plus`; but `Angle.number` is a `Number` already, and `Number` has its own `+`. Six lines become `Angle.create(x.number + y.number).normalize`, losing two unchecked patterns and a throw-site. Taking the literal advice instead does not even compile: against the cast, `Number.+` and `CanAdd.+` are an ambiguous overload — the same shape as the `Rational & NumberLike` ambiguity in #653.

  **A test was already pointing at this and had been commented out.** `RationalNumberSpec` asserted `Angle.pi plus Angle.piBy2 shouldBe Some(-Angle.piBy2)` — the correct answer — and it is now a commutativity regression test in `AngleSpec`. Two neighbouring commented-out tests added a `RationalNumber` or a `Real` to an `Angle`; `+` cannot express that, since it takes the `U` of `CanAdd[T, U]` and every implementor fixes `U` to its own type. Nothing in production did cross-`Structure` addition and those tests never ran, but the capability is genuinely narrower and the givens that would support it are now unreachable, which is #509's subject.

  One more thing fell out: **`Number.+` normalized in three of its four branches and not in `case (a: WholeNumber, b: Q)`**, the branch the fix starts exercising. It does now, so `WholeNumber(0) + RationalNumber(1)` is `WholeNumber(1)` rather than an un-normalized `RationalNumber(1)`.

  Not fixed here, and worth its own issue: **there are no discipline law specs anywhere in the `algebra` module** — every `checkAll` in the repository is in `core` — so `Angle`, `Number`, `WholeNumber` and `RationalNumber` all claim `algebra.ring` laws that nothing checks. That is why a commutativity failure survived in a declared commutative group.
* Version 1.12.0 (tests, algebra laws): **`Real`'s commutative-ring laws are checked, where nothing was checked before** (#245, closing it). The issue listed twenty tagged comments sitting inside commented-out code, tracking nothing; #649 and #639 took out sixteen of them with the files that held them, and these are the last three.

  **`RealAlgebraicInstancesLawSpec` was verifying nothing at all.** It had *two* `checkAll` calls commented out, not one — the `field` call under the TODO the issue names, and a `commutativeRing` call above it with no comment on it whatsoever. A discipline spec with its `checkAll` commented out still compiles and still runs, as a suite with zero properties, so nothing reported that the laws were unverified. The `commutativeRing` call is live now: **41 properties, all passing**, and the core module's test count goes from 1881 to 1922.

  **Two things had to be true first, and both were worth finding.** The generator carried a `genFuzzyReal` branch, and with it **additive associativity fails**: adding two exact integers to a fuzzy double moved the value from about -6.8 to about 740558 while the fuzz stayed at the `AbsoluteFuzz(1.7E-14)` it was given at the smaller magnitude — some 7000 times finer than one ULP at the larger one — so `(a+b)+c` and `a+(b+c)` landed on adjacent doubles with a stated uncertainty far too small to cover the gap. That is the same family as #657, a fuzz that does not account for an error it should, and it is a question about the fuzz model rather than about `Real`'s algebra — filed as #666. And `GroupLaws` include a serialization property, which threw `InvalidClassException: no valid constructor`: `GeneralNumber` is an abstract class with constructor parameters and was not `Serializable`, so Java serialization had no no-arg constructor to call. **`trait Number` now extends `Serializable`** — one word, right on its own merits, and no MiMa filter needed.

  **The field laws are a different story, and the commented-out instance was never the problem.** Written out properly — `div` via `Real.divide`, and `reciprocal` with the one-argument signature `algebra.ring.Field` actually declares rather than the two-argument one the dead code had — **56 of the 57 field laws pass**. The one failure is `fromDouble`, whose law builds its expected value as `div(fromBigInt(unscaled), fromBigInt(10^scale))`; for a double such as `5.53E-185` that scale is 665, both operands are exact, the quotient is an exactly representable `Rational`, and `Real` returns **0**.

  Measured: `Real.divide` is exact down to `1E-320`, well into the subnormals, and collapses before `1E-400`, while `Rational` gets every one of them right. The cause is that for an exact value of `1E-324` or smaller **`n == Number.zero` is `true` while `n.isZero`, `n.compare(Number.zero)` and `n.signum` all say it is not zero**. Equality reaches `Value.isEqual`, which — the two `Value`s not being `==` — negates one, adds the other and asks `Value.isZero` of the sum, and that method is `maybeDouble(value).contains(0.0)`, so the exact `Rational` is converted to a `Double` and underflows; `Number.isZero` goes by `QueryOperationIsZero` instead, which asks `Rational.signum` exactly. So the `(Number.zero, _)` case in `Number.multiply(Field)` fires and returns zero, while `Number.doMultiply(Number)`, which does not consult those cases, returns `1E-400` correctly. **This is the third defect in this release where two comparisons disagree with each other**, after #660 (`√8.compare(√2)` was 0 while `equals` said false) and #655. It is an arithmetic defect in `Number`, not a question about `Real`'s algebra, and is filed as #665; when it is fixed, adding the instance and switching the spec from `commutativeRing` to `field` should be all that is needed.

  The third tag was in `Number.scale`: a commented-out `n` beside "will this cause problems? Should we throw an Exception instead?". It throws, and it already did — returning `n` unchanged would hand back a number labelled with the representation the caller asked to leave. The question is replaced by the decision, with a second NOTE recording that the `Euler` case is **not** redundant with the catch-all that raises the same error: `Euler` is a `Logarithmic`, so without it the value would fall into `(Logarithmic(_), Scalar(_))` below and recurse rather than fail.
* Version 1.12.0 (tooling, diagrams): **`MermaidMain` emits a total order, and stops drawing distinct types as one box** (#650). Regenerating a diagram used to move blocks that nothing had touched: the commit the issue cites changed 32 lines of `docs/diagrams/expression.mmd`, of which 4 were real and 28 were two `Expression` blocks trading places. Measured again here with the fixed generator, across the same two commits: **4 lines, all of them the real change.**

  **The cause is a sort key that is not total, over an input that is not ordered.** Types were sorted by `simpleName`; `sortBy` is stable, so ties kept the order of the input, and the input was a `Set[String]` of FQNs whose iteration order depends on String hash codes and on what else is in the set. Adding or removing any type anywhere reshuffles the tied ones. It is not flaky — two runs on the same code agree — it is **chaotic**, which is worse, because the noise looks like a change. The key is now `(simpleName, fqn)`: the FQN is unique so the order is total, and leading with the simple name keeps the alphabetical layout, which is why four of the six diagrams come out byte-identical. Three smaller sources of disorder went with it: `Files.walk` returns filesystem order, `groupBy(_.fqn).map(…)` handed the whole pipeline a `Map`'s `values`, and the diagrams themselves were written in hash order.

  **The issue says sorting by FQN "also disambiguates the two blocks in the rendered diagram". It does not, and the collision was the worse half of this.** A Mermaid class diagram identifies a class by the name after `class`, so same-named types are **one box**. `expression` has **three** distinct `Expression` traits — `expr`, `mill` and `parse` — and `core` has two `Fuzzy`, `misc` and `numerical`. Every one of those was drawn as a single box holding all of their members, and worse, **eight edges in `expression.mmd` read `Expression <|-- X` pointing at that merged node** when three different traits were involved: `AtomicExpression` and `CompositeExpression` extend `expr.Expression`, `DyadicExpression`, `MonadicExpression` and `TerminalExpression` extend `mill.Expression`, and `ExpressionTokens` extends `parse.Expression`. The diagram was wrong, not merely noisy. A type whose simple name is unique in its diagram is unchanged; the rest get the shortest unique suffix of their FQN, so `expr_Expression`, `mill_Expression`, `parse_Expression`, `misc_Fuzzy`, `numerical_Fuzzy`, each with its full name on a comment line above it.

  **`docs/diagrams/index.md` had 46 wrong rows**, from the same root cause: the type-to-diagram index was keyed by simple name, so each `Approximate` claimed to appear in every diagram any `Approximate` appeared in. Keyed by FQN now.

  The diagrams in this commit also catch up on #653, #657 and #652, none of which regenerated them. NOTE that nothing checks them — `packageGraphCheck` covers `packages.mmd` only — and a check comparing generated against committed is now possible, where before it would have failed at random; that is left as a decision, since it would mean running the generator in CI.
* Version 1.12.0 (architecture, conversions): **`core` is acyclic** (#652). The measured package graph goes from **21 packages, 66 edges and four non-trivial strong components to 21, 65 and three**, and the component that goes is `{core.inner, core.numerical}` — the knot [#631](https://github.com/rchillyard/Number/issues/631) opened and the one the whole 1.12.0 sweep has been about. The three that remain are each inside a single module: two in `expression`, one in `algebra`.

  **The issue asked whether `Rational` should move up into `core.numerical`, and the answer is no — the conversion moves instead.** #652 listed three options and all three were about the *type*: move `Rational` up, change what `asNumber` returns, or accept the cycle. Moving `Rational` up is the wrong direction on its own terms — 16 of the 20 files in `core.inner` name it, so the edge would reverse rather than vanish — and after [#653](https://github.com/rchillyard/Number/issues/653) the only thing still holding the cycle together was `implicit def convertToNumber(x: Rational): Number`, two lines in `object Rational`. An implicit conversion must live in the companion of one of the two types it joins. **`Number` is the other one.** It is now `Number.rationalToNumber` — renamed because `Field.convertToNumber` is already imported into `Number.scala` and the two would be ambiguous — and `core.inner` depends on `core.misc` and `core.parse` only.

  **Deleting the declaration found five more call sites that no import could have shown.** `Representation.scala` and `Value.scala` held guards reading `rational.isInteger`. `Rational` has no `isInteger`; those lines typechecked by implicitly converting to `Number` and asking *it*, so two files that import nothing whatever from `core.numerical` were calling straight into the numeric tower. Four become `maybeInt.isDefined`, which is exactly what the conversion was computing — whole **and** within `Int` range, since `Value`'s integer case holds an `Int` — one was redundant beside the `toIntOption` on its own line, and one `r > 1` becomes `r.compare(Rational.one) > 0`. All rewrites, no behaviour change: **3952 tests pass unchanged**, and `packageGraphCheck` confirms the components. CONSIDER whether the `Int` bound was ever meant at those guards, or whether `isWhole` is what they want; it is an accident of `Number`'s representation, and a NOTE in `Representation.scala` says so.

  **The entry below says this does not make `core` acyclic. That was wrong, and it is the second time the recorded cause was the first cause rather than the only one.** #631 step 4 named `Rational extends NumberLike` as the deliberate edge, reasoning from the declaration of `asNumber: Option[Number]`; #653 removed it and measured no change at all, because `convertToNumber` was underneath. The entry written after that named `convertToNumber` and stopped there — and `convertToNumber` was real, but the five `isInteger` guards were underneath *it*. Reasoning forward from a declaration finds the first cause of a dependency; deleting the declaration and recompiling finds all of them. `docs/architecture/package-dependencies.md` keeps both corrections, because what was believed here for two issues running is the useful part.

  **The cost is a source break, and an asymmetric one.** `val n: Number = someRational` still compiles: the conversion sits in the companion of the **target** type, which is in implicit scope wherever the expected type is known. `someRational.sin` does not, because a conversion sought to supply a missing **member** has no expected type to work from, so the compiler looks only in the companion of the **source** type. Such call sites need `import com.phasmidsoftware.number.core.numerical.Number.rationalToNumber`, and the compiler names it for them by hand. There were ten in this repository — six in main sources, four in tests — and `-Wunused:all` proves each one is used. One MiMa filter.
* Version 1.12.0 (arithmetic, series): **`Series.convergenceRate: Double` becomes `Series.convergence: Convergence`, and `evaluateToTolerance` states an uncertainty that is true** (#657). A series was truncated when a **term** fell below `epsilon`, and the error was stated as `epsilon / convergenceRate` — but the error in the answer is the sum of **every omitted term**, which is a different quantity, and how the two are related depends on the series.

  **Measured, on the Basel series, with `convergenceRate = 0.001`:**

  | epsilon | terms taken | true truncation error | stated | stated ÷ true |
  |---|---|---|---|---|
  | `1E-4` | 99 | 1.0050E-2 | 1.0E-1 | 10× too big |
  | `1E-5` | 316 | 3.1596E-3 | 1.0E-2 | 3.2× too big |
  | `1E-6` | 999 | 1.0005E-3 | 1.0E-3 | **1.0 — exact** |
  | `1E-7` | 3162 | 3.1621E-4 | 1.0E-4 | 3.2× too small |
  | `1E-8` | 9999 | 1.0001E-4 | 1.0E-5 | 10× too small |

  The terms are `1/k²`, so the cut falls at `K ≈ epsilon^(-1/2)` and the omitted tail is `Σ(k>K) 1/k² ≈ 1/K ≈ √epsilon`. The stated figure is `1000·epsilon`, **linear** where the truth goes as the **square root**. The two cross at exactly `1E-6`, which is the one tolerance anybody had tested. **No value of the Double could have fixed this**, because `trueTail / epsilon` is not a constant; the model was not mis-tuned, it was the wrong shape. Note also that it was wrong in *both* directions, so it was not even conservative.

  `epsilon / convergenceRate` *is* right for a **geometric** series, where the tail really is a constant multiple of the first omitted term. So [`Convergence`](../core/src/main/scala/com/phasmidsoftware/number/core/numerical/Convergence.scala) offers `Geometric`, which is that same number and leaves the library's geometric series as they were; `PSeries(p)` for `c/k^p`, whose bound grows with the index; `Alternating`, where the tail is bounded by its first term; and `Bounded` for anything else. The bound is asked for in terms of the **first omitted** term rather than the last included one — that is where the tail begins, it is never zero, and sine's Taylor series has a zero at every even index, so the last included term is quite often `0`.

  **Two things fell out of the fix.** The sine Taylor series was carrying a geometric rate where it alternates and falls away factorially, overstating its uncertainty about 500-fold; `PowerSeriesSpec` subtracted `piOver100` from the result and asserted the difference was probably zero — that is, **asserting that sin(x) = x** — and it passed only because the overstated fuzz happened to be the same size as the `x³/6` term it should have caught. It now compares against the sine the series is actually computing, and agrees to far better than the stated fuzz. And the assertion the dead `InfiniteSeriesFuncSpec` had always made, `fuzzyCompare(Number.pi, 0.01) shouldBe 0` at `1E-7`, is **restored**: #639 salvaged it as a pinned failure with a NOTE, and it now passes.

  NOTE the guess recorded on #657 and in the spec's NOTE — that a symmetric Gaussian was the wrong shape for a one-sided truncation — **was wrong**, and is corrected on the issue. It was reasoning from the shape of the problem rather than from a measurement, and the real cause was arithmetic. 17 MiMa filters; `evaluateToTolerance` has no production callers, so nothing in the library depended on the old shape.
* Version 1.12.0 (arithmetic, roots): **`InversePower.normalize` no longer returns a different number** (#660). `doNormalize` asked `normalizeIntegralRoot` to split the radicand into an extracted factor and a remainder — `(2, 2)` for `⁴√32`, meaning `2·⁴√2` — used the remainder, and **threw the extracted factor away**. It could not do otherwise as written: an `InversePower(n, number)` is a bare principal root with **no coefficient slot**, so there is nowhere to put the 2. Extracting a factor the type cannot carry is not a simplification; it is a wrong answer.

  **The visible effect depends on the degree of the root.** For `n` above 3 it is arithmetic: `normalize` went through this path, so `InversePower(4, 32).normalize` was `⁴√2`, turning 2.378 into 1.189. For square and cube roots `normalize` takes an earlier branch — the `Rational.squareRoots` / `cubeRoots` lookup, which leaves a non-perfect radicand alone — so those were right; but `compare` goes through `simplified`, which uses `doNormalize`, and **`√8.compare(√2)` was 0**, as was `√12.compare(√3)`. `equals` said `false` for the same pairs, so the two disagreed with each other and anything sorting or deduplicating roots by the `Ordering` conflated them.

  The fix is to leave the radicand whole when the extracted factor is not 1. **Nothing in the suite broke**, which is the measure of how untested the path was: 3938 tests passed before the new ones were added. The two tests that pin the defect were checked against the unfixed code and both fail there.

  NOTE this is the same shape of defect as [#655](https://github.com/rchillyard/Number/issues/655) above — a factor folded into a type with no room for it, then silently dropped — and it was found by asking what `√2 + √2` ought to render as. The design question it raises is left open on #660: **should `InversePower` carry a coefficient**, as `QuadraticSolution` does? Without one, `2√2` is inexpressible, `√8` has no simpler form than `√8`, and `normalizeIntegralRoot` has no caller that can use its answer. See also [#547](https://github.com/rchillyard/Number/issues/547) and [#405](https://github.com/rchillyard/Number/issues/405).
* Version 1.12.0 (arithmetic, quadratic solutions): **`Root.phi - Root.psi` is `√5` again, and Binet's formula works for every `n`** (#655). It had been `0`. Four defects, all in `QuadraticSolution`, all on the path a difference of two branches takes.

  **The first is the one that mattered, and it is a missing guard.** `add` opens with a case for the sum of two branches whose surds cancel, which writes the combined base and zeroes the offset. That is sound when the two coefficients sum to zero, and it had no test that they do, so it caught every pair of solutions sharing an offset — including the ones where the surds *reinforce*. Negating a solution conjugates it, so `φ` and `-ψ` are two solutions with the same offset and the **same** coefficient, `1 + 1 = 2`; the case zeroed the offset and wrote 2 as the coefficient of nothing. Hence `0`. The guard `cx + cy == 0` is one clause, and it is load-bearing.

  **The entry below blames the `Sum` identity path in the simplifier. That was wrong** — it was the first plausible cause, named from reading rather than from probing. The simplifier was doing as it was told; the eager arithmetic underneath it gave the wrong answer. The symptom is reached through `Expression`, and the defect is three layers down in `algebra`.

  With the guard in place, the reinforcing pairs fall through to the case written for them, which had never run and was wrong in two ways. **The sign**: `InversePower.*(factor)` scales the *radicand* by `factor^n`, so for a square root a negative factor cancels with itself and `√1.25 * -2` is `√5`, not `-√5`. A principal root cannot be negative, so only the magnitude may be folded in and the sign has to be carried by the coefficient; without this, `ψ - φ` came out as `+√5`. **The coefficient**: it was written as `0` once the multiplier had been folded into the offset, but the class reads a solution as `base + coefficient * offset`, so a zero coefficient discards that offset again at evaluation time — the symbolic answer looked right while every numeric one was the base alone.

  The fourth defect is the mirror of the second, and it is about `-√5` rather than `φ - ψ`. `normalize`, `toMonotone` and `render` each reduced a zero-base solution to its offset **and dropped the coefficient**, so `QuadraticSolution(0, √5, -1)` came back as `√5`. There is nowhere for that minus sign to go: `InversePower.negate` throws, and scaling by `-1` squares the sign away. So only a coefficient of 1 may be dropped; `-√5` has no monotone form and stays a `QuadraticSolution`, rendering as `(0 - √5)`. NOTE that `render`'s first case delegates to `normalize`, which now returns `this` for exactly these solutions, so it had to be guarded against recursing forever. This is the scenario [#523](https://github.com/rchillyard/Number/issues/523) CONSIDERs and calls unlikely; it is reached by subtracting the golden ratio from its conjugate.

  **One more case in `QuadraticRoot.apply`, which the fix needed.** That factory reverse-engineers a `QuadraticSolution` back into a `QuadraticRoot`, and handled only φ, ψ and the all-rational shape ([#467](https://github.com/rchillyard/Number/issues/467) asks for the rest). `√2 + √2` now reduces to `QuadraticSolution(0, √8, 1)` — right, since `2√2` is `√8` — where before the cancelling case reduced it to `QuadraticSolution(0, 0, 2)` and the factory read that as a root of `x² = 0`. **`RootSpec` passed either way, because it asserted the type and not the value**; it now asserts the value. The new case handles `base ± √r`, which is a root of `x² - 2·base·x + (base² - r) = 0` — the same equation the rational case builds, with the radicand explicit — and it subsumes the two named cases rather than contradicting them: `½ ± √(5/4)` gives `p = -1` and `q = ¼ - 5/4 = -1`, which is `goldenRatioEquation`.

  **`Fibonacci` is the beneficiary.** `fibExpression` now divides by `phi - psi`, which is what Binet's denominator is, rather than by the `5 ∧ ½` it was written as to work around this; and `fibExpression(1)`, the term that is exactly `(φ - ψ) / √5`, is 1. `FibonacciSpec`'s deliberately-wrong test is deleted and its loop no longer skips `n = 1`. NOTE the measured package graph goes from **67 edges to 66**: `expression.applications -> core.inner` existed only because the workaround needed `Rational.half`, and writing the denominator the way it was always meant to be written took `Fibonacci`'s last dependency on `core` with it. 21 packages and four strong components, unchanged.
* Version 1.12.0 (tests, integration): **`core/src/it` is deleted, all eight files, and the four things only it covered are salvaged into the live suites** (#639). The issue named two suites; there are eight, and none of them compiles. Measured by adding `src/it/scala` to `Test / unmanagedSourceDirectories` and compiling: **61 errors**, spread across every file. The staleness goes well past the `Prime` package move the issue noticed — `InfiniteSeriesFuncSpec` never imports `AnyFlatSpec`, `SeriesFuncSpec` calls `InfiniteSeries(terms)` with one argument where it has taken `(terms, convergenceRate)` for a year, `ContinuedFractionFuncSpec` resolves `ContinuedFraction` from `number.misc`, and `ErrorCommutativeMonoidFuncSpec` is missing six imports.

  **The directory was the ancestor, not the destination.** All eight arrived in one commit — `d28a527f`, 2025-11-09, the move to a multi-module build — carried over from the single-module layout and never wired into the new build, after which the tests that mattered were rewritten in `src/test` by people who could run them. `ErrorCommutativeMonoidSpec` settles it: same scaladoc, same `behavior of` string, same test names and same 2000 terms as the dead `ErrorCommutativeMonoidFuncSpec`, with the imports fixed and `taggedAs Slow` added — and carrying `CONSIDER putting this in "it"`, asking for a move that had already happened before it was written. Four fragments were genuinely unique and move to the live suites: `createMersennePrime` 7, 8 and 9 to `PrimesSpec`; `pi_5000.renderApproximate(2..10)` *succeeding* and `approximateAny` at the default `Tolerance` to `RationalSpec`; `FourOverPiLeibniz.toRational(1000)` to `ContinuedFractionSpec`; and the Basel series at `1E-7` to `InfiniteSeriesSpec`.

  **Running them for the first time found two things.** The Mersenne cases and both `renderApproximate` cases were labelled "very slow" and tagged `Slow` in the dead file; measured on current code they take **1 ms, and under a millisecond each**, so the labels described 2025 and are gone. And the Basel case fails as written, in two ways: the renderer now gives the compact `3.141290(96)` rather than `3.141290685037535±0.0030%`, and `fuzzyCompare(Number.pi, 0.01)` is `-1` where the dead file asserted `0`. The second is a real defect, filed as **#657** — the nominal value moves the right way as the tolerance tightens but the error bar shrinks about ten-fold where the real error shrinks about three-fold, so a result that sat within roughly 1 σ of π at `1E-6` sits at roughly 3.2 σ at `1E-7`. The series truncation is one-sided and the fuzz is a symmetric Gaussian. The spec pins the measured behaviour with a NOTE rather than loosening the confidence until it passes.

  NOTE that **the `Slow` tag does not keep anything out of CI, and never did.** `.circleci/config.yml` runs a plain `sbt test` with no tag exclusion and records why: `testOnly -- -l SomeTag` hands its arguments to every test framework on the classpath, and the JUnit interface answered by running none of the 140 Java tests, silently, with exit code 0 (#217). So #639's third option — move the slow cases in, tagged so CI can skip them — does not exist as written, and the salvaged tests run. The measured cost is about one second. Three stale pointers at the vanished directory become NOTEs recording the decision: `PrimesSpec`'s class scaladoc, `BenchmarkSpec`'s `TODO move this into functional specs`, and the two `CONSIDER` comments in `ErrorCommutativeMonoidSpec` — five of the six remaining bullets on #243.
* Version 1.12.0 (tests, applications): **2157 lines of wholly commented-out code are deleted, and `Fibonacci` is reinstated** (#649, and most of #245). Six files in `core` were comment from their first line to their last, contributing nothing to the build and nothing to `sbt test`, while still answering a grep: `core/expression/ExpressionMatchersSpec` (1331) and `ExpressionSpec` (422), the core-side remnant of #396 whose live versions are in `expression/src/test/.../expr/`; `numerical/TranscendentalSpec` (73), `RootSpec` (104) and `AggregateSpec` (46), whose subjects all live in the `expression` module and are covered by the specs beside them there; and `applications/FibonacciSpec` (113). NOTE the issue named two files; a scan of the whole test tree for the same pattern found the other four. `mill/MillSpec` is 61% comment but has live content and is untouched.

  **`Fibonacci` is the interesting one.** `core/applications/Fibonacci.scala` was also 100% comment, so the object did not exist, and it could not have: it is built on `Expression` and `Root`, which are in the `expression` module, above `core`. It was stranded by the move to a multi-module build and commented out rather than moved. It is reinstated as **`expression.applications.Fibonacci`**, with the worksheet beside it, and it now has a real suite. `fib(n)` is the recurrence and is exact for any `n`; `fibExpression(n)` is Binet's formula, `(φⁿ - ψⁿ) / √5`, as an `Expression` over the two roots of `x² - x - 1 = 0`, and materializes to a fuzzy `Real` whose error grows with `n`. The two are cross-checked against each other for `n` up to 30.

  That revival turned up a genuine defect in the simplifier, filed as **#655**: `Root.phi - Root.psi` simplifies to `0`, where it is `√5`. The raw tree and the `equals` are both correct, and `phi + psi` and `phi * psi` both give the right answers; it is the additive-inverse rule in the `Sum` identity path that collapses two quadratic solutions sharing a surd whichever way the rational parts point. `fibExpression` therefore divides by `5 ∧ ½` rather than by `phi - psi`, which would read better and is the same number, and **`fibExpression(1)` is the one value it gets wrong** — that term is exactly `(φ - ψ) / √5`. `FibonacciSpec` asserts the wrong answer on purpose, so that fixing #655 fails the test rather than leaving the defect covered by a loop that skips `n = 1`. This is also why the file was found commented out: the formula could not be made to work, and the commented spec asserted only `fib(0)`.

  Two scaladoc corrections go with it, both describing the golden ratio as the positive root of `x² + x - 1 = 0`, whose positive root is 1/φ ≈ 0.618 rather than φ ≈ 1.618. The code was always right — `QuadraticEquation(p, q)` is `x² + px + q = 0` and `goldenRatioEquation` passes -1 for both. NOTE the new package takes the measured graph from **20 packages and 65 edges to 21 and 67**; both of `expression.applications`'s edges point downward, to `core.inner` and `expression.expr`, so it joins no cycle and the four strong components are unchanged. `docs/diagrams/packages.mmd` is regenerated and `docs/architecture/package-dependencies.md` says so.
* Version 1.12.0 (API, conversions): **`Rational` no longer extends `NumberLike`**, and no longer declares `asNumber` (#653). There was more than one way to turn a `Rational` into a `Number`, and one of them was defined in terms of the other: `asNumber` was literally `Some(this)`, which typechecked only because the companion's `implicit def convertToNumber(x: Rational): Number` was applied to it. `NumberLike` had exactly two implementors, `Rational` and `trait Numerical`, so `Rational` was the only one outside the numeric tower — and nothing anywhere used a `Rational` *through* the trait. The only four sites that could were `case r: Rational` branches inside matches on a `NumberLike`, in `Real.apply`, `Number.apply` and the two test `FuzzyEquality` helpers, each of which became unreachable and is deleted. **Users lose four methods on `Rational`** that it inherited and never overrode: `show`, `asJavaNumber`, both `memberOf` overloads and the deprecated `maybeFactor`. NOTE that all four still *compile* at a call site, because the implicit conversion supplies a `Number`, which is a `NumberLike` and has them — `NumberLikeSpec`'s `Rational.third.asJavaNumber` is untouched and still passes. The break is binary, not source: existing bytecode calling `Rational.show()` will not link. To get a `Number` from a `Rational`, use `Rational.convertToNumber`, or let it be applied implicitly as before.

  **This does not make `core` acyclic, and was not done in the hope that it would.** `{core.inner, core.numerical}` remains a cycle and the measured graph is unchanged at 20 packages, 65 edges and four non-trivial strong components. The correction is worth recording: #631 step 4 named `Rational extends NumberLike` as the one deliberate edge, reasoning that `NumberLike` declares `asNumber: Option[Number]` so any implementor in `core.inner` must see `core.numerical`. The reasoning was sound and the conclusion was wrong, because it stopped at the first cause it found — `convertToNumber` was underneath it the whole time, returning a `Number` from `core.inner` and applied throughout the codebase. NOTE that `NumberLike` now has a single implementor, `Numerical`, so the two describe the same set of values; whether they should merge is left open on #653, as is the one remaining route to an acyclic `core`, which is to merge `core.inner` and `core.numerical` back into the single package they began as.
* Version 1.12.0 (API, compatibility layer): **the five "do we need this?" methods on `Representation` are deleted** (#228), and with them the two `Field` methods on `CoreContext`, which finishes the `Field` edges that #631 named as step 3. `canAdd`, `canMultiply` and `canRaise` each asked whether two representations were compatible with an operation, and each was superseded by the three-argument `add(x, y, rep)`, `multiply(x, y, rep)` and `raise(x, y, rep)`, which answer the same question by returning `None`. The question they asked was not being asked by anything: the only caller of all three was **`ExpressionMatchers.representationsMatch`**, and the only caller of *that* was its own spec, so `representationsMatch` and its deprecated alias `factorsMatch` go too. **`CoreContext.fieldQualifies` and `qualifyingField` go for the same reason** — no production caller, and the live equivalents one module up on `algebra.core.Context`, as `valuableQualifies` and `qualifyingEagerValue`; NOTE that `algebra.core`'s own contexts extend `CoreContext`, so the removal is a binary break there as well. There is a second `representationsMatch` in `Expression` which is unaffected.

  `canRaise` took its exponent as a `Field`, and it and `CoreContext` were the last two things in `core.inner` reaching up into `core.numerical` for any reason other than design. With them gone, and with one roundabout `Number(z).specialize.nominalValue` in `NthRoot.convert` written as the `Value.fromInt(z)` it was equivalent to, **neither `CoreContext.scala` nor `Representation.scala` imports from `core.numerical` at all**, and `Rational extends NumberLike` is the only remaining dependency of `core.inner` on `core.numerical` — which is what #631 concluded it should be. This changes no count in the package graph, because `Rational`'s edge survives either way; what it changes is that there is now exactly one place to read the reason, and it is documented there.

  Three issues close on this one deletion: #228 itself, **#230** (rewrite `isAdditive` in terms of `canAdd` — there is no longer a `canAdd` to rewrite it in terms of) and **#389** (two unchecked `this == PureNumber` assumptions, both of which were inside `canRaise`). It also takes three of #231's seven unimplemented-or-unchecked sites, all three being `canMultiply` bodies. Every removal is a binary break and is filtered in `build.sbt`.
* Version 1.12.0 (packaging, lazy arithmetic): **`LazyNumber` and `LazyFunction` move from `core.misc` to `core.inner`** (#641), which takes core's largest strong component from three packages to **two**. `core.misc` is meant to be the dependency-free utility layer — `FP`, `Variance`, `Bumperator`, `Factorial`, the small general things — and these two files were the only members of it that were not: both import `Rational`, and nothing else in `core.misc` does. That one back-edge was what kept `core.misc` inside the knot that #631 is about. They move to `core.inner` with `LazyRational`, `LazyDouble`, `LazyFuzzy` and the `LazyFunction` family (`Identity`, `Composed`, `AndThen`, `Known`, `Sum`, `Product`, `Exp`, `Named` and the differentiable forms), and their three test suites move with them.

  **Nothing is deleted.** #641 as filed proposed deleting them, on a scan that reported no tests; that scan matched whole words, so `LazyFunctionSpec` was invisible to it, and in fact 292 lines of lazy arithmetic carry 223 lines of tests across `LazyFunctionSpec`, `LazyNumberFuzzySpec` and `LazyNumberRationalSpec`. The correction is on the issue. Moving rather than deleting also avoids the question the issue was really raising — what the lazy code was for — which stays open. NOTE the reason to move is a property of the files, not of the graph: `core.misc` is where the dependency-free utilities live, and these two are built on `Rational`. Nothing anywhere depends on them, so they could sit at any layer at or above `inner`; `inner` is the lowest that can hold them.

  Source break for users: `core.misc.LazyNumber` and the rest are now `core.inner.*`. The measured result, from the compiled classes rather than from import clauses, is **20 packages, 65 edges, four non-trivial strong components, each of them a pair** — `{core.inner, core.numerical}`, `{algebra.core, algebra.eager}`, `{expression.algebraic, expression.expr}` and `{expression.mill, expression.parse}`. The core pair **does not go away**: `Rational extends NumberLike`, and `NumberLike` declares `asNumber: Option[Number]`, so `core.inner` depends on `core.numerical` by design — step 4 of #631 is to write that down and close it. Removing the `Field` edges in `CoreContext.scala` and `Representation.scala` changes no count on its own, because `Rational`'s edge survives them.
* Version 1.12.0 (packaging, parsers): **each type-specific parser moves into the package of the type it parses** (#643), which is step 3 of #631 and replaces the step 3 that issue describes. Measured over the import graph, the largest strong component in `core` was all five of its packages — `inner`, `mill`, `misc`, `numerical`, `parse` — and the `Field` edges that #631 named as step 3 turn out not to be what holds it together: deleting every `core.inner -> core.numerical` edge leaves the component intact, because every remaining cycle runs through `core.parse`. The load-bearing edge is `core.inner -> core.parse`, since `Rational.apply(String)` is implemented in terms of `RationalParser`.

  The parse package was never one thing. It is an inheritance tower — `SignificantSpaceParsers`, then `BaseRationalParser`, then `BaseNumberParser`, then `ComplexParser` and `BaseMillParser` — and read downwards it is already layered in exactly the order the packages are: nothing, then `inner`, then `numerical`, then `mill`. The package boundary was drawn across that tower at right angles, and that is what made the cycle. A parser and the type it parses are mutually dependent by nature, so the answer is the one #632 settled on: co-locate rather than amputate. **`RationalParser` and `ExpressionParserNumeric` move to `core.inner`** (with `ValuableNumber`, `RepeatingDecimal`, `VulgarFractionNumber`, `BaseRationalParser`, `RationalParserException`, and the `Double`, `Int` and `Rational` expression parsers); **`NumberParser` and `ComplexParser` move to `core.numerical`** (with `BaseNumberParser`); **`MillParser` and `ShuntingYardParser` move to `core.mill`** (with `BaseMillParser`). `SignificantSpaceParsers` and `ExpressionParser` stay where they are, because they parse nothing in particular and depend on nothing in the project: `core.parse` becomes the generic parsing toolkit and sits at the bottom beside `core.misc`.

  The effect is that core's largest strong component goes from **five packages to three** (`inner`, `misc`, `numerical`), the package graph loses seven edges, and `core.mill` and `core.parse` leave the knot entirely. NOTE this does **not** undo #396, which was about which *module* holds the shared parsers; `core.parse` is still that home and is still un-deprecated, it simply no longer holds the per-type parsers. Source break for users: `core.parse.NumberParser` is now `core.numerical.NumberParser`, and likewise for the others — `SignificantSpaceParsers`, `ExpressionParser`, `ParseException` and the `LogLevel` family are unmoved.
* Version 1.12.0 (packaging, fuzz): **the fuzz model moves from `core.numerical` to `core.inner`** (#640), which is step 2 of the plan in #631. `Fuzziness`, `Fuzz`, `RelativeFuzz`, `AbsoluteFuzz`, `Shape` and its `Box`, `Gaussian` and `Trapezoid` cases, `HasValue`, `HasValueDouble` and the `WithFuzziness` trait describe an uncertainty attached to a value and say nothing about `Number`, `Field` or `Real`; `core.inner` had already assumed as much, since its own `ProtoNumber` alias is `(Value, Representation, Option[Fuzziness[Double]])` and had to reach up into the numeric tower to spell its own type. Moving the model down removes that back-edge and five more. **`DoublePrecisionTolerance` moves with it**, from the `core.numerical` package object to `core.inner`'s, the fuzz model being its only caller, and **`FuzzyNumberException` moves to `core.misc`** beside `CoreException`, which #632 sent down for the same reason. **`trait HasValueNumber` is deleted** rather than moved: its own scaladoc said "Not used at present" and nothing in any module referred to it.

  Two things stay above. The `~` extensions on `Double` and `String`, which attach a stated uncertainty to a literal, **return to `object Number`**: a `Number` is exactly what they build, so they cannot live below it. They were put beside `lastPlaceDigits` earlier in this release (#617, #621) so that the two ways of making fuzz would sit together and the choice between them be visible (#619) — `Fuzziness.halfLastPlace` is **Box** fuzz, inferred from the digits written, and `Fuzziness.lastPlaceDigits` is **Gaussian** fuzz, from an uncertainty the author stated. That adjacency cannot survive the move, so a NOTE in each place now says what the adjacency used to show. Users of `1.0 ~ 05` are unaffected, but **`import Fuzziness.~` becomes `import Number.~`**, and `Fuzziness`, `Box`, `Gaussian` and the rest are imported from `core.inner` rather than `core.numerical`. Every one of those is a binary break and is filtered in `build.sbt`.
* Version 1.12.0 (packaging, continued): **five relocations that take `core.inner` closer to being the bottom of `core`** (#636), which is step 1 of the plan in #631. **`Divides` moves from `core.numerical` to `core.inner`**: its file has no imports at all, it is pure number theory over `Int`, `Long` and `BigInt`, and it is used from `core`, `algebra`, `dimensions` and `top` alike — used from everywhere, which is the argument for it being at the bottom rather than in the middle. **`Prime` moves too**, with the `Primes`, `PrimePower`, `PrimeException`, `Goldbach` and `MillerRabin` declarations that share its file: it imports only `core.misc.FP` and `Divides` and makes no reference to `Rational`, `Number`, `Field` or `Real`, so it is not part of the numeric tower but sits beside it. **`RandomState` moves with it**, being a pure `java.util.Random` wrapper whose only user is `Prime`; NOTE that this is the `core.numerical` one, and that the unrelated monadic `core.misc.RandomState[T]` of the same name is untouched. **`BigNumber` moves as well**: it is the build's single Java file, it imports `core.inner.Rational`, and its only Scala user is `Rational`, so it was a mutual pair straddling the package boundary and moving it removes an edge in each direction. Separately, **the constants in `object WithFuzziness` become `core.inner.Notation`** — `Asterisk`, `Ellipsis`, `GaussianOpen`/`Close`, `BoxOpen`/`Close`, their two patterns, and `RepeatOpen`/`Close` describe how a number is *written* rather than anything about fuzziness, and `Value` and `Rational` were importing from the numeric tower in order to spell a string; the `WithFuzziness` companion is now empty and is gone, while the trait itself is unchanged. Finally, **`implicit class IntToImaginary` leaves `inner/Representation.scala`**, where it sat inside `object SquareRoot` yielding a `Number`, and becomes **`i` on `Number.NumberOps`**; it is folded into the existing implicit class on `Int` rather than moved as it stood, because a second one beside `NumberOps` would merely compete with it. Users of `3.i` should now write `import Number.NumberOps`. Finally, **`core.misc.RandomState` is deleted** (#638), with `RandomState_Java` and its companion: it is a monadic random-state trait that nothing in any module referred to, in main or test, and having a second unrelated public type of that name in `core` was what drew attention to it. NOTE that this is the `core.misc` one; the `core.numerical` one described above is alive and has merely moved.
* Version 1.12.0 (parsing): **the duplicated parsers in `expression.parse` are deleted and `core.parse` is un-deprecated** (#396). Since 1.6.5 every file in `core.parse` has carried a `@deprecated` telling callers to use the `expression.parse` equivalent, but the module graph is `core <- algebra <- expression` and every caller — `Rational`, `Number`, `Fuzziness`, `Complex` and `CoreMill` in core, `Eager` and `Real` in algebra — sits *below* `expression`, so following the advice would have been a module cycle. The deprecation was unachievable for six minor versions and was kept quiet by `@nowarn("cat=deprecation")` at each use site. Shared code belongs in the lowest module that needs it, so the direction is reversed: **`expression.parse.RationalParser`, `ComplexParser`, `NumberParser` and `SignificantSpaceParsers` are deleted** and `expression` uses core's, which were the better-maintained copies. The duplication was not theoretical — `RationalParser` was character-identical bar the package line, and the drift had already begun: the expression copy of `NumberParser` still declared a `trait WithFuzziness` that core's had replaced with `core.numerical.WithFuzziness`, inlined the arithmetic that core's had factored out into `Fuzziness.halfLastPlace`, and threw different text for the same failure. **`MillParser`, `ShuntingYardParser` and `ExpressionParser` are kept in both modules**, because those genuinely differ: core's build a `CoreMill`, expression's a `Mill`. `BaseNumberParser.optionalNumber` becomes `protected` rather than `private`, since `expression.parse.ShuntingYardParser` calls it. NOTE that the four shared parsers throw `CoreException` where the expression copies threw `ExpressionException`, so anything catching the latter from a parse failure must change. Also fixed here: a TODO in `expression.mill.Mill.calculateDyadic` claiming that `Subtract` should be `x1 + x2.negate`. It should not — the mill is an RPN stack, `x1` is popped first and so written second, and `MillSpec` pins it with `List("42", "37", "-")` yielding 5 — so the TODO is replaced by the note that `core.mill.CoreMill` already carries (#287).
* Version 1.12.0 (algebra, scaling, continued): **`Solution.scale(Rational)` is replaced by an abstract `*(Rational)`** (#525, #528 and #576 — the same question recorded in three places), finishing for `Solution` what #569 did for `Scalar`. The distinction worth drawing is between multiplying by a pure number and multiplying two members of an algebra together, and the codebase draws it by the ARGUMENT type rather than by the method name, so a separate `scale` spelling earns nothing: `QuadraticSolution.scale` was literally `def scale(r) = *(r)`, and `LinearSolution.scale` was a second copy of the body of its own `*(Rational)`, differing only in the text of the exception it threw — precisely the drift that having two names invites. `Complex.scale` becomes `Complex.*`. Call sites in `Eager.multiplyEagers` and `QuadraticEquation.evaluate` now use `*`. Separately, **`ExactNumber.scale(Rational)` is deleted** (#559). That issue asked for it to be renamed `*`, which turns out to be impossible and not what was needed: `ExactNumber` already extends `Scalable[ExactNumber]`, which declares `*(factor: Rational): ExactNumber`, so a rename would collide with it. The deleted method was the weaker of the two in any case — it routed through `toRationalNumber`, so it returned the wider `Number` and discarded the receiver's own type — and no module called it. NOTE that `WholeNumber.scale(Scalar): Option[Number]` is a different method and is untouched, as is `core.numerical.Number.scale(Representation)`, which converts between representations rather than multiplying by anything.
* Version 1.12.0 (packaging): **three moves that take `core.misc` out of the core dependency knot** (#632). `CoreException` and `CoreExceptionWithCause` move from `core.numerical` to **`core.misc`**: they are two dependency-free one-line case classes that happened to be declared at the foot of the 1800-line `Number.scala`, and because they lived in `core.numerical`, every bottom-level utility that throws one — `FP`, `Bumperator`, `ContinuedFraction` — acquired a dependency on the numeric tower. **`ContinuedFraction` and `ConFrac` move from `core.misc` to `core.inner`**, beside `Rational`: `ContinuedFraction` imports nothing but `Rational` and `CoreException`, while `Rational.root(2, Some(epsilon))` reaches `ContinuedFraction.root2` and `.root3`, so the two are genuinely mutually dependent and the answer to that is to co-locate rather than to amputate — #277, which would generalize `doSpecialSquareRoot` beyond 2 and 3, will deepen the dependency rather than remove it. **`FP` sheds its `Rational`-specific members**: `Converters` (`convertIntToRational`, `convertRationalToOptionalDouble`) moves to `core.inner`, where both of its call sites are, and `toTryWithRationalException` moves to the `Rational` companion, where all three of its call sites are. The effect is that `FP`, which twelve files depend on, now depends on nothing above it, and the file-level dependency cycle in core loses a whole package. NOTE that the *package*-level `core.misc` <-> `core.inner` cycle survives, because `LazyFunction` and `LazyNumber` still import `Rational`; they are used by nothing outside `core.misc` and were left alone. See #631 for the analysis this came from, of which this is a step rather than a fix: the real knot is the `core.inner` <-> `core.numerical` back-edges.
* Version 1.12.0 (ordering): **`Field` no longer extends `Ordered[Field]`** (#253). A field has no intrinsic order — the complex numbers cannot be ordered in any way compatible with their arithmetic, and `Complex` is a `Field` here — so `compare`, and the `<`, `>`, `<=`, `>=` and `compareTo` that `Ordered` contributed to every `Field`, are gone, along with the three `compare(Field)` implementations on `BaseComplex`, `GeneralNumber` and `Real`. Comparison remains where it is meaningful: `Number` still extends `Ordered[Number]`, and the `Ordering` instances beside it are untouched. To ask whether two `Field` values are equal, use **`isSame`**, which is declared on `Numerical` and does the fuzzy comparison the old `compare(…) == 0` reduced to anyway. This also settles #359, which asked whether `NumberLike` should extend `Ordered`: `NumberLike` sits *above* `Field`, so if a field cannot be ordered then neither can something more general still.
* Version 1.12.0 (algebra, scaling): **`Scalar.scale(Rational)` and `scale(Int)` are replaced by an abstract `*(Rational)`** (#569), and the implementations on `Real` and `Angle` go with them — `Real`'s was byte-identical to its `*`, and `Angle`'s was literally `*(r)`. The distinction worth drawing is between multiplying by a pure number and multiplying two members of an algebra together, and the codebase already draws it by the ARGUMENT type rather than the method name: `Scalable[T]` declares `*(factor: Rational): T` for the scalar action, `CanMultiply[T, U]` declares `*(that: T)(using MultiplicativeMonoid[T])` for the algebra multiplication. `Angle` is the clearest case, being `Scalable` and `CanAdd` but **not** `CanMultiply`, since an angle may be scaled by a pure number and added to another angle but two angles cannot be multiplied. `scale` was a third spelling of the first of those, which existed only because `Scalar` itself was not declared `Scalable`. NOTE that `scale(Int)` has no replacement: `Scalable` already provides a concrete `*(Int)`, so declaring one on `Scalar` too would leave every type extending both with two concrete members of the same erased signature; the few call sites that passed an `Int` now pass a `Rational`. `NoScalar` keeps its throwing behaviour under the new name. The `scale` methods on `Solution` (#525) and on `Number` (#559) are untouched and remain the same question in two other places.
* Version 1.12.0 (algebra): the **`RationalPowers` trait is deleted** (#516). It was declared and never used — nothing in any module extended it or referred to it — so it was dead weight on the published surface. **`Real.scaleByPi` becomes `private[eager]`** (#566): it is an implementation detail of that package, and nothing outside it used it. Both are binary breaks against 1.11.0 and are filtered in `build.sbt`; note that MiMa reports the second as "no longer checked" rather than as a missing method, which understates it — a method that leaves the public API does break callers today, so it is accepted deliberately rather than merely noted.
* Version 1.12.0 (continued fractions): `ConFrac` gains **`errorBounds`**, a `LazyList[Rational]` whose nth element is the gap between convergent n and convergent n+1. Successive convergents straddle the value of the fraction, so that gap is a strict upper bound on the error of convergent n at **every** n, and for a simple fraction it is exactly `1/(q_n q_n+1)`, tight to within a factor of less than two. This replaces the `markov` constant as the basis of the epsilon-driven methods, which are correspondingly more accurate, so **the `markov` parameter is gone**: `ConFrac.toRational(epsilon)(markov)` is now `toRational(epsilon)`, `ConFrac.toDouble(epsilon, markov)` and `Evaluatable.toDouble(epsilon, markov)` are now `toDouble(epsilon)` (#295), `ConFrac.hurwitz` is deleted (#291), and `ContinuedFraction` loses its `markov` field along with the three `createInfiniteWithMarkov` methods and the `markov` parameter of the two `apply` overloads — use `createInfinite` and `apply` instead. `ContinuedFraction.Hurwitz` remains, as the mathematical constant it always was. This fixes #248: the old predicate applied Hurwitz's theorem, which says only that infinitely many convergents are that good, to each convergent in turn, where it is not a bound at all; `root19` needed a fudge factor of 6 to pass, and now honours epsilon exactly. Also new are **`qualities`**, the approximation quality of each convergent in units of `1/(d*d)`, and **`markovEstimate(n)`**, which measures the Markov (Lagrange) constant of the value — `sqrt(5)` for the golden ratio, `2 sqrt(2)` for `root2`, and unbounded for pi. NOTE that `errorBounds` is defined as the gap between convergents, not by the `1/(q_n q_n+1)` formula, because a *generalized* continued fraction carries the product of its `a` coefficients in the numerator of that gap; for `PiSomayaji` the simple-fraction formula understates the error by a factor of thousands. Separately (#290), the `ContinuedFraction.apply` overload taking a function now takes `Int => Pair`, the nth coefficient pair by index, rather than `() => LazyList[Pair]`, which was merely a lazy `LazyList[Pair]` and so duplicated the overload beside it; the private generators for `PiSomayaji` and `PiA` are expressed that way and are the clearer for it. NOTE that `Seq` extends `Function1[Int, A]`, so a `LazyList[Pair]` satisfies both overloads: the more specific `LazyList` one wins, which is also the one that copes with a finite list, and a test pins that.
* Version 1.12.0 (build and compatibility): **binary compatibility is now checked.** Number declares `versionScheme := Some("pvp")` rather than `early-semver` (under PVP the first two numbers form the major version, so a patch release is compatible and a minor release may break), and MiMa checks every published module against the previous release, in CI between Test and Doc. `logback-classic` moves from Runtime to Test scope in both `build.sbt` dependency lists, so Number no longer puts a logging backend on its users' classpath. Adding MiMa found three binary breaks already on `main` and unnoticed, all of which belong to this release: the implicit class `Rational.RationalHelper` is now the extension method `r`, and the implicit classes `Number.FuzzOps` and `Number.FuzzStringOps` are now `extension` methods. NOTE that those two extensions were put in `Fuzziness` by that change and are back in `object Number` by the end of this release — see the fuzz-model entry at the top — but the implicit classes are gone either way, so against 1.11.0 the break is the same one.
* Version 1.12.0 (API): `core.misc.FP` absorbs the near-identical `algebra.util.FP`, which is deleted along with the `Converters` and `TryUsing` objects beside it in `algebra.util`; use the `core.misc` ones. Where the two had diverged, `core.misc.FP` takes the algebra forms, so several methods now have two parameter lists rather than one: `toTry(xo)(default)`, `toTryWithThrowable(xo)(default)` and `recover(to)(x)`. `fail` now returns a `Try[Z]`; the old form, which returned a function `X => Try[Z]`, is `failF`. `toOption` no longer writes to `System.err`, and the new `toOptionWithLog(log)(xy)` hands the `Throwable` to a function of the caller's choosing. `recoverAsTry` and `recoverWithTry` are new. `TryUsing`'s `Try`-taking overload of `apply` is now **`tryIt`**, and takes its `Try` by name, matching Gryphon; it could not both stay an overload and become non-strict, because a by-name parameter erases to `Function0` and the two `apply` methods would then have the same signature after erasure. `getOrThrow`, the `recover(Try)` overload and the public `transpose` are unchanged. Note that the three two-parameter-list changes break source only, not bytecode — Scala compiles multiple parameter lists into a single JVM method, so those keep their erased signatures — whereas the deleted classes and the new `fail` result type are binary breaks as well.
* Version 1.11.0: `core.inner.Factor` is renamed `Representation`, and the methods and fields named after it are renamed too: `factor` is now `rep`, `maybeFactor` is `maybeRep`, `factorQualifies` is `repQualifies`, `alignFactors` is `alignRepresentations`, `factorsMatch` is `representationsMatch`, and `RestrictedContext(factor)` is `RestrictedContext(representation)`. The old names stay as deprecated aliases, so existing code still compiles, but named arguments change (`factor =` becomes `rep =` in the constructors and `copy` of `ExactNumber`, `FuzzyNumber` and `GeneralNumber`, and in factory methods such as `Number.apply`). The implicit `HasValueDouble$` is renamed `DoubleHasValue`. `QuadraticSolution` now throws `AlgebraException`, rather than `MatchError`, when the product isn't `Algebraic`. Built with the compiler options shared by all the Phasmid libraries, with no warnings (and `-Werror`).
* Version 1.10.6: Built with Scala 3.9.0 (needs Scala 3.9 or later; use 1.10.5 for 3.7 or 3.8). `Prime.primeFactorMultiplicity` now returns `Seq[PrimePower]` (was `Map[Prime, Int]`); new `PrimePower(p, r)` case class with `totient` and `reducedTotient`. Depends on Flog 1.1.0 and Matchers 1.1.0.
* Version 1.10.5: Fixed various issues (mostly regarding infinity) exposed by the EML expansion.
* Version 1.10.1: Fixed issue with over-precise Rational numbers.
* Version 1.10.0: Improved the Mermaid diagrams, see [docs/diagrams/index.md](docs/diagrams/index.md).
* Version 1.9.3:
- See [RELEASENOTES_1_9_3](releaseNotes/1_9_3.md)
* Version 1.8.1:
- **`Euler` type** — canonical lazy complex polar form `r·e^(iθ)` with full
  de Moivre arithmetic (multiplication, division, power, conjugate sum/difference)
- **Complex log** — `log(-1) = iπ`, `log(i) = iπ/2` via `IsEuler` extractor
- **Complex trig/hyperbolic structural rules** — `sin(ix) = i·sinh(x)`,
  `cos(ix) = cosh(x)`, `sinh(ix) = i·sin(x)`, `cosh(ix) = cos(x)`
- **Trig special angle identities** — `sin(π/2) = 1`, `cos(π/2) = 0`,
  `sin(π) = 0`, `cos(π) = -1`, `sin(-π/2) = -1`, `cos(-π/2) = 0`
- **Parser support** — `i` as imaginary unit, `sinh`/`cosh`, Cartesian `a+bi`
  and polar `r·e^(iθ)` complex forms in `LaTeXParser`
* Version 1.8.0:
* Version 1.8.1:
  *`Euler` type** — canonical lazy complex polar form `r·e^(iθ)` with full
  de Moivre arithmetic (multiplication, division, power, conjugate sum/difference)
  * Complex log** — `log(-1) = iπ`, `log(i) = iπ/2` via `IsEuler` extractor
  * Complex trig/hyperbolic structural rules** — `sin(ix) = i·sinh(x)`,
  `cos(ix) = cosh(x)`, `sinh(ix) = i·sin(x)`, `cosh(ix) = cos(x)`
  * Trig special angle identities** — `sin(π/2) = 1`, `cos(π/2) = 0`,
  `sin(π) = 0`, `cos(π) = -1`, `sin(-π/2) = -1`, `cos(-π/2) = 0`
  * Parser support** — `i` as imaginary unit, `sinh`/`cosh`, Cartesian `a+bi`
  and polar `r·e^(iθ)` complex forms in `LaTeXParser`
* Version 1.7.2: 
  * Improved some of the complex arithmetic, in particular, imaginary numbers alone.
  * Some fixes to the simplification rules of exponentials, etc.
* Version 1.7.1: Implemented hyperbolic functions (at least for real arguments).
* Version 1.7.0: Replaced all the fastparse-based parsers with Scala's parser combinators.
* Version 1.6.9:
  * Refactored rendering, making a distinction between render and show;
  * Fixed issue #184 (repeating sequences of Rational numbers with larget denominator).
* Version 1.6.8: Added CONTRIBUTING.md; more cleanup.
* Version 1.6.7: Resolved issue of non-published root module.
* Version 1.6.6: Implemented trig functions for Complex, thus removing all unimplemented code.
* Version 1.6.5: Cleaned up all of the core code that is superseded in algebra, etc.
* Version 1.6.2: Use of configuration to control matcher logging.
* Version 1.6.1: Cosmetics (removal of nulls), also better logging (instead of using println).
* Version 1.6.0: Major rename: Logarithmic to Exponential. Also, changed def to lazy val where appropriate.
* Version 1.5.8: Consolidation and organization of the unit tests.
* Version 1.5.7: Cleanup and Issue 163.
* Version 1.5.6: Cleanup and enhancement of the fuzzy utilities in the core module. 
* Version 1.5.5: Cleanup and bug fixes.
* Version 1.5.4: Composition of Quantities
* Version 1.5.3: Parsing of units, quantities, together with physical constants.
* Version 1.5.2: Introduced Quantity.
* Version 1.5.1: Introduced Dimension and Units (in a new module called dimensions). There is as yet no integration with Numbers.
* Version 1.5.0: Working on resolving TODO issues.
* Version 1.4.5/6: Mostly warnings and documentation issues.
* Version 1.4.4: Resolved some publishing issues.
* Version 1.4.0: This represents a prototype of the forthcoming 2.0.0 release.
* Version 1.3.7: Issue resolution: better integration between Root/Algebraic/Complex
* Version 1.3.6: Solutions to quadratic equations can now be Complex; add LaTeX rendering for Eager values.
* Version 1.3.5: Here's a list of all the new features since version 1.2:
  * Multi-module architecture (algebra, parse, expressions, core, top)
  * Clean Scala 2 → Scala 3 migration (not yet complete as the core module is still in Scala 2)
  * Sophisticated type hierarchy with Solution, Complex, and Algebraic
  * Comprehensive normalization system
  * LaTeX parsing and string interpolators
  * Convertible typeclass for compile-time safe conversions
  * Lazy vs Eager evaluation semantics
* Version 1.3.4: Completed equality and fuzzy equality tests throughout Eager classes.
* Version 1.3.3: 
* Version 1.3.2: Complete the migration to 5-module project.
* Version 1.3.1: 
  * Restructured the project into two modules: core and algebra;
  * Introduced the algebra package which will replace all of the Number classes (see Future Upgrades below).
* Version 1.2.12: No changes.
* Version 1.2.11: Mostly the introduction of classes based on cats.
* Version 1.2.10: Another housekeeping release.
* Version 1.2.9: Mostly minor details that missed the previous version.
* Version 1.2.8: Major restructuring: renamed old _Root_ as _NthRoot_ and introduced new _Root_ which effectively replaced _ReducedQuadraticRoot_.
* Version 1.2.7: Introduced dyadic _Log_ functions and, in general, renamed (natural) _log_ method as _ln_, allowing for new dyadic _log_ method.
  * Also, fixed various bugs and restructured the Expression classes.
* Version 1.2.6: Added Transcendental Numbers.
* Version 1.2.5: Fixed badges in this README file; also added social card.
* Version 1.2.4: Restored functioning of CircleCI as well as some very minor changes to Rational (and fewer ignored tests).
* Version 1.2.3: Introduced Series, PowerSeries, and TaylorSeries.
* Version 1.2.2: Changed the name of RQR into Quadratic and introduced Algebraic.
* Version 1.2.1: Improved RQR classes.
* Version 1.2.0: Another massive refactoring.
  - In particular:
  - ExpressionMatchers has undergone a complete re-write.
  - Solution has been added as a Field type (with RQR as a subtype of Solution).
  - NthRoot classes have been refactored (now based on InversePower).
  -
* Version 1.1.1: Massive refactoring: fixed many issues. Most significantly, expressions are evaluated in the context of a Factor.
* Version 1.1.0: Significant refactoring:
  - Number is no longer a subtype of Field. Code should use the wrapper Real(number) to form a Field.
  - Some of the worksheets were broken and have been fixed.
* Version 1.0.17: Minor changes.
* Version 1.0.16: Added C-interpolator for Complex objects; various other fixes, including radian values now range from -$\pi$ to $\pi$.
* Version 1.0.15: Significant improvements to the rendering of rational numbers.
* Version 1.0.14: ComplexPolar now keeps track of branches; introduced Real type. Java API.
* Version 1.0.13: Mostly cleanup together with some fixes related to NthRoot factors and rendering of fuzziness.
* Version 1.0.12: Mostly cleanup together with some fixes related to the new factors.
* Version 1.0.11: Changes to the factors: renamed Pi as Radian, E as NatLog, and added Log2, Log10, Root2, and Root3.
* Version 1.0.10: Many improvements and fixes:
  - added Constants,
  - implicit converter from Expression to Number,
  - refactored structure of classes,
  - totally reworked the expression matchers.
* Version 1.0.9: Added complex numbers; improved simplifications somewhat; use version 1.0.4 of Matchers (now in main).
* Version 1.0.8: This includes better simplification and, in particular, evaluates (√3 + 1)(√3 - 1) as exactly 2.
* Version 1.0.7: added Matchers.
* Version 1.0.6: added Mill (RPN evaluator).
* Version 1.0.5: reimplement the e factor.
* Version 1.0.4 Made improvements to Rational, removed BigInt from Value,
  and effected many refactorings.
* Version 1.0.3 implements lazy evaluation.
* Version 1.0.2 Included fixing the bug mentioned in 1.0.1 (actually a Rational bug), as well as adding the :/ operator
  and many other fixes/features.
* Version 1.0.1 Fixed many issues with minor inconsistencies.  Most important, perhaps, was the implementation of _compare_, along with _signum_ and _isZero_. Each of these has, significantly, a signature with a confidence value (the default value is 0.5).
* Initial version is 1.0.0

### Future Upgrades

#### Active Migrations

The Number project is undergoing a significant restructuring:

**Completed (v1.3.x)**:
- ✅ Multi-module architecture (`algebra`, `parse`, `expression`, `core`, `top`)
- ✅ Algebra module with Cats typeclass integration
- ✅ Structure hierarchy for algebraic types

**In Progress**:
- 🔄 Migrating Expression types to the `expression` module
- 🔄 Replacing core.Number and core.Field with algebra types

**Planned**:
- Additional algebraic structures (Matrix, Vector, Polynomial)
- Complete migration guide
- Enhanced pattern matching and simplification
- Extended Cats typeclass coverage

We intend to restructure the hierarchy of numeric types entirely.
The traits and classes should strictly follow the mathematical concepts of field, ring, etc.
To begin, the hierarchy should look like this:

* _Expression_ (trait that is the root of all lazy values with the key method being _evaluate(Context)_: _Option\[Field]_
  * _AtomicExpression_ (as now but with _ReducedQuadraticRoot_ being completely replaced by _Algebraic_)
    * _Algebraic_ (quadratic, linear, equations, etc.) (as now, but with _solve_ changed to _evaluate_)
  * _BiFunction_ (as now)
  * _Function_ (renamed as MonoFunction, perhaps?) (as now)
  * _Aggregate_ (more or less as now but with _PowerSeries_ included--such that the length of the components may or may not be known)
    * _PowerSeries_ (as now, but extending _Aggregate_, and with an additional method _apply(X)_)
  * _Transcendental_ (as now but extends _Expression_)
* _Field_ (as now, but with _Solution_ and _Series_ included)
  * _Real_ (as now a single _Number_)
  * _Multivariate_ (similar to _Multivalued_ in that there are multiple solutions or branches--these are the solutions to _Algebraic_s)
    * _Complex_ (as now with two _Number_ fields--real and imaginary--conceivably, we might merge _Complex_ and _Solution_ and insist that the imaginary aspect of a _Number_ is represented in the _Number_ itself)
    * _Solution_ (with real roots)
  * _Series_

Former type hierarchy:

### Type Hierarchy

**Note** that the type hierarchy is very likely to change in version 1.3
* _NumberLike_ (trait)
    * _Numerical_ (trait: most numeric quantities)
        * _Field_ (trait: something like the mathematical concept of a field)
            * _Real_ (case class: a "real" number based on one _Number_)
            * _Multivariate_ (trait: perhaps should be called "Algebraic")
                * _Complex_ (trait: a complex number)
                    * _BaseComplex_ (abstract class)
                        * _ComplexCartesian_ (case class: Cartesian form of complex number)
                        * _ComplexPolar_ (case class: polar form of complex number)
                * _Algebraic_ (trait: an algebraic number)
        * _Number_ (trait: a quantity representing a number)
            * _GeneralNumber_ (abstract class)
                * _ExactNumber_ (case class: an exact number defined by a _Value_ and a _Factor_)
                * _FuzzyNumber_ (case class: an exact number defined by a _Value_, a _Factor_, and an optional _Fuzziness_)
    * _Rational_ (case class: rational numbers)
    * _Solution_ (trait: a solution to an _Algebraic_ quantity--think of this is defining a named tuple that represents the components of the solution)
        * _LinearSolution_ (case class: a linear solution)
        * _QuadraticSolution_ (case class: a quadratic solution)
    * _Expression_ (trait: lazy numeric quantities: see below)
* _Series_ (trait)
    * _AbstractSeries_
        * _FiniteSeries_
    * _AbstractInfiniteSeries_
        * _InfiniteSeries_
* _PowerSeries_ (trait)
    * _LazyPowerSeries_
    * _FinitePowerSeries_
    * _TaylorSeries_
