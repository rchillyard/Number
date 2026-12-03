# Migration and Version History

## Versions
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
