# Package-level architecture

**Measured again 2026-12-29**, for [#1026](https://github.com/rchillyard/Number/issues/1026):
**19 packages, 68 edges, no non-trivial strong component: there is no package cycle in Number.**
Before #1026 the same build measured 19 packages, 71 edges and two components; the three edges that
went are `algebra.core -> algebra.eager`, `algebra.core -> core.misc` and
`algebra.core -> core.numerical`. [#1027](https://github.com/rchillyard/Number/issues/1027) removed
the last cycle by turning one edge round rather than by removing it, so the count stays at 68. The figures below are from the dates they give, and are left as
they were written.

**Measured 2026-12-08**, over the main sources of the six library modules, from the compiled
classes: **21 packages, 64 edges, three non-trivial strong components**, each of them a pair.

The edge count was 65 until [#689](https://github.com/rchillyard/Number/issues/689) closed.
**`number.parse` no longer depends on `core.numerical`**: the one thing it took from there was
`Constants.gamma`, the Double-backed γ, and pointing `LaTeXParser` at the symbolic
`EulerMascheroni` — as its neighbours `Pi`, `E` and `Root.phi` already were — removed the import
and with it the edge. The dependency existed only because one constant had been reached for at the
wrong layer, which is what that issue's item 2 was about.

**`core` is acyclic** as of [#652](https://github.com/rchillyard/Number/issues/652), which was
the point of the whole 1.12.0 sweep. The three components that remain are each inside one module
— two in `expression`, one in `algebra` — and are described below.

The twenty-first package is `expression.applications`, added with the revival of `Fibonacci`
(#649). Its one edge points downward, to `expression.expr` for `Expression` and `Root`, so it
joins no cycle and the component count is unchanged. It briefly had a second, to `core.inner`,
which belonged entirely to a workaround: while
[#655](https://github.com/rchillyard/Number/issues/655) was open, `Fibonacci` could not write
Binet's denominator as `phi - psi` and wrote `Expression(5) ∧ Expression(Rational.half)`
instead, and `Rational` was the only thing it borrowed from `core`. Elsewhere in this file,
figures of 20 packages and 65 edges are measurements taken before this package existed and are
left as they were written.

The diagram itself is [`../diagrams/packages.mmd`](../diagrams/packages.mmd), which is generated
and checked by the build — see [Keeping it true](#keeping-it-true) below. This file is the prose
beside it: what the layering is *meant* to be, and why each remaining cycle is still there.

Run `sbt packageGraphReport` for the current figures; nothing here is hand-counted.

---

## The intended layering

Modules depend on each other in the order `core <- algebra <- expression <- parse <- top`, with
`dimensions` beside them. That part is enforced by sbt and cannot drift. Packages *within* a
module are not enforced by anything, which is what this document is for.

Inside `core`, this is the intended order. It is the target, drawn by hand, not a measurement; an
arrow means "depends on", so the lowest layer is at the foot.

```mermaid
flowchart TB
  parse["core.parse<br/>generic parsing toolkit"]
  misc["core.misc<br/>utilities"]
  inner["core.inner<br/>Value, Rational, fuzz"]
  numerical["core.numerical<br/>Number, Field, RealField, Complex"]
  inner --> misc
  inner --> parse
  numerical --> inner
```

- **`core.parse`** sits at the bottom beside `core.misc` and depends on nothing in the project.
  Since [#643](https://github.com/rchillyard/Number/issues/643) it holds only the parsing that is
  about no particular type: `SignificantSpaceParsers` with its `LogLevel` family, and
  `ExpressionParser` with `ParseException`. Each type-specific parser now lives beside the type it
  parses, because a parser and its type are mutually dependent by nature —
  `Rational.apply(String)` is *implemented* in terms of `RationalParser` — so the package boundary
  that used to run across that tower was cutting a real cycle in half rather than removing it.
- **`core.misc`** is the dependency-free utility layer: `FP`, `Newton`, `Variance` and friends. It
  really is dependency-free as of [#641](https://github.com/rchillyard/Number/issues/641), which
  moved out the two files that were not.
- **`core.inner`** is the representation layer: `Value`, `Rational`, `Representation`, the fuzz
  model (moved down by [#642](https://github.com/rchillyard/Number/pull/642)), and `Prime`,
  `Divides` and `BigNumber` (moved down by
  [#637](https://github.com/rchillyard/Number/pull/637)). Since
  [#652](https://github.com/rchillyard/Number/issues/652) it names nothing in `core.numerical`,
  which is what makes `core` acyclic; `packageGraphCheck` fails if that edge returns.
- **`core.numerical`** is the numeric tower proper: `Number`, `Field`, `RealField`, `Complex`.
- **`core.mill` is gone** as of [#760](https://github.com/rchillyard/Number/issues/760). It held
  an RPN evaluator that was a near-duplicate of `expression.mill`'s and that nothing in the library
  called; that mill, in `algebra.grammar.mill` since
  [#768](https://github.com/rchillyard/Number/issues/768), is the only one now. What survives of it in `core` is
  `core.misc.Stack`, the contract
  [#286](https://github.com/rchillyard/Number/issues/286) extracted from the two of them —
  `push`, `pop` and `isEmpty` abstract, `iterator` concrete, since it needs nothing but `pop` —
  which is why `algebra.grammar.mill` has an edge to `core.misc`. That edge adds no cycle, because
  `core.misc` depends on nothing.

The other modules' packages are small enough to read off the diagram. `number.cats`, `number.java`,
`number.parse` and `number.top` depend downwards and have nothing depending on them in turn, apart
from `top -> parse`.

---

## `{core.inner, core.numerical}` — gone in 1.12.0

The subject of [#631](https://github.com/rchillyard/Number/issues/631), the only cycle the 1.12.0
sweep was working on, and **untied** by [#652](https://github.com/rchillyard/Number/issues/652).
`core.numerical -> core.inner` is the intended direction and remains. The return edges were:

| edge | where | fate |
|---|---|---|
| `core.inner -> core.numerical` | ~~`CoreContext.scala` imports `Field` for `fieldQualifies` and `qualifyingField`~~ | gone ([#228](https://github.com/rchillyard/Number/issues/228)) |
| | ~~`Representation.scala` imports `Field`, `Number` and `RealField` for `canRaise`~~ | gone ([#228](https://github.com/rchillyard/Number/issues/228)) |
| | ~~`Rational.scala`: `case class Rational ... extends NumberLike`, with `asNumber: Option[Number]`~~ | gone ([#653](https://github.com/rchillyard/Number/issues/653)) |
| | ~~`Rational.scala`: `implicit def convertToNumber(x: Rational): Number`~~ | moved up ([#652](https://github.com/rchillyard/Number/issues/652)) |
| | ~~`Representation.scala` and `Value.scala`: five guards reading `rational.isInteger`~~ | rewritten ([#652](https://github.com/rchillyard/Number/issues/652)) |

`core.inner` now depends on `core.misc` and `core.parse` only, and `core` is acyclic for the
first time.

### What this file said before, and why it was wrong

Everything above the last two rows was already recorded here. What was recorded with it was a
conclusion: *this component has an edge that is there by design, so `core` does not become
acyclic* — the conversion "is applied throughout the codebase", so "giving up `convertToNumber`
… is not on the table", and the only remaining route to zero was to merge the two packages and
give up the boundary.

The error was not in any of the facts. It was in reading "the conversion must exist" as "the
conversion must live in `core.inner`". It must live in the companion of one of the two types,
and `Number` is the other one. Moving the two-line method from `object Rational` to
`object Number` — as `rationalToNumber`, since `Field.convertToNumber` is already imported into
`Number.scala` — keeps every use of it and removes the edge.

That left five guards in `Representation.scala` and `Value.scala` that read `rational.isInteger`.
`Rational` has no `isInteger`; those lines typechecked by implicitly converting to `Number` and
asking *it*, which is how `core.inner` was reaching up to `core.numerical` **without an import**
in two files that appear nowhere in the table above. Four became `maybeInt.isDefined`, which is
exactly what the conversion was computing — whole, and within `Int` range, because that is the
only shape `Number` has for an integer — one was redundant beside the `toIntOption` on the line
it sat on, and one `r > 1` became `r.compare(Rational.one) > 0`. All 3952 tests pass unchanged.

**This is the second time the recorded cause was the first cause rather than the only one.**
#631 step 4 named `Rational extends NumberLike` as the deliberate edge, reasoning from the
declaration of `asNumber: Option[Number]`; #653 removed it and measured no change, because
`convertToNumber` was underneath. The entry written after *that* named `convertToNumber` and
stopped there, because reasoning from a declaration finds the first cause of a dependency, not
all of them. Deleting the declaration and recompiling finds all of them, and is what #652 did:
the five `isInteger` guards only appeared when the conversion was gone and the compiler had to
say what it could no longer resolve.

### What it cost

A source break, and an asymmetric one. `val n: Number = someRational` still compiles: the
conversion is in the companion of the *target* type, which is in implicit scope whenever the
expected type is known. `someRational.sin` does not, because a conversion sought to supply a
missing *member* has no expected type to work from, so the compiler looks only in the companion
of the *source* type. Call sites of the second kind need
`import com.phasmidsoftware.number.core.numerical.Number.rationalToNumber`, and the compiler
names it for them. There were ten in this repository: six in main sources
(`Number.scala`, `RationalNumber.scala`, `Root.scala`, `Dimension.scala` and the two `core.inner`
files, the last two rewritten instead) and four in tests.

`core.misc` was a third member of this component until
[#641](https://github.com/rchillyard/Number/issues/641), which moved `LazyNumber.scala` and
`LazyFunction.scala` into `core.inner`. They were the only two files in `core.misc` that imported
`Rational`, and nothing anywhere depends on them, so they could sit at any layer at or above
`inner` — but not below it, which is what `core.misc` is. 1.15.0 removed them, with the rest of
the lazy-number prototype ([#910](https://github.com/rchillyard/Number/issues/910)).

[#360](https://github.com/rchillyard/Number/issues/360) CONSIDERs redefining `asNumber` as
`Option[Field]` or `Option[RealField]`. It is unaffected either way now: `Rational` has not declared
`asNumber` since #653, and does not depend on `core.numerical` at all since #652.

Merging `core.inner` and `core.numerical` back into one package was recorded here as the only
remaining route to an acyclic `core`. It is no longer needed, and the layering `inner <
numerical` now holds without exception rather than in spite of one.

An earlier projection in [#631](https://github.com/rchillyard/Number/issues/631),
[#643](https://github.com/rchillyard/Number/issues/643) and the body of
[#644](https://github.com/rchillyard/Number/pull/644) said 3 → 2 → 0. It reached the right number
by the wrong route: it was derived by deleting the abstract `core.inner -> core.numerical` edge
without checking whether every file that creates it could go, which is the mistake above, and it
happened to be right about where this ends.

---

## The cycles, and how they went

None, as of 1.16.0: `packageGraphKnownCycles` in `build.sbt` is empty, with a note on each cycle
that used to be there. The sections below say how each one went.

### `{algebra.core, algebra.eager}` — gone in 1.16.0

`algebra.core` is meant to hold the abstractions and `algebra.eager` the concrete types, but six
files in `algebra.core` named eager types directly. [#1026](https://github.com/rchillyard/Number/issues/1026)
measured the edges from the bytecode and found two kinds:

- **Traits stated in terms of eager types, used only by eager types.** `Approximate` (its
  `approximation` is a `Real`), the `Can` traits (bounded by `Structure`, with `CanPower.pow`
  taking an `ExactNumber`) and `DyadicOps` (its parameters are `Eager`). Nothing else in
  `algebra.core` used them, so they moved down into `algebra.eager` whole, with their signatures
  unchanged.
- **Abstractions that named an eager type in one place.** `Valuable.materialize` now gives a
  `Valuable`, which `Eager` and `Expression` narrow to `Eager`, so code that holds either sees the
  same type as before; `Eager.materialize(v)` is for a value known only as a `Valuable`.
  `Lazy.unit` takes a `Valuable`, `Context.qualifyingEagerValue` a type parameter, and
  `Context.valuableQualifies` matches the core marker `N` rather than `Nat`. The method bodies that
  matched on eager types moved to them: `TypeSafe.category` is overridden by each category,
  `product` and `sum` by `Eager`, the conversion to a core `Field` (`valuableToMaybeField` and the
  extractor) moved from object `Valuable` to object `Eager`, `maybeStructure` and `asNumber` moved
  to `Eager`, and `render(width)` keeps a default in `Renderable` that `Approximate` overrides.

`Eager` and `Structure` stayed where they were: their companion objects name concrete types and
hold the implicit instances (`Eq`, `FuzzyEq`, `DyadicOperator`, `LatexRenderer`) that are found
through them, so moving the traits would have separated them from their companions. As a side
effect `algebra.core` no longer depends on `core.misc` or `core.numerical`, which is part of
[#521](https://github.com/rchillyard/Number/issues/521).

### `{expression.algebraic, expression.expr}` — gone in 1.16.0

This was called "mutual by construction rather than by accident": `Root`, `BiFunction` and
`ExpressionAlgebra` in `expr` are stated in terms of the equations, and the equations in
`algebraic` named `Expression`. Measured from the bytecode
([#1027](https://github.com/rchillyard/Number/issues/1027)), the second direction was thinner than
that suggests. It was two things only: `Equation` was a `Branched[Expression]` whose branch was
`Literal(solve(i))`, and the equations threw `ExpressionException`. Nothing but three tests called
`Equation.branched`. So an `Equation` is now a `Branched[Solution]`, its branch the solution
itself, and the equations throw algebra's own `AlgebraException`. `expression.algebraic` now
depends on `algebra` and `core` only, and `expr` on it, which is the direction the names suggest.

### `{expression.mill, expression.parse}` — gone in 1.13.0

The same parser-beside-its-type knot that [#643](https://github.com/rchillyard/Number/issues/643)
untied inside `core`: `Mill.parse(String)` went through `MillParser`, which built a `Mill`.
[#768](https://github.com/rchillyard/Number/issues/768) untied it with that remedy and one more
step. The mill had built a small tree of its own, `mill.Expression`, which `Expression.parse`
converted into a real `Expression`; it now evaluates through a `MathAlgebra[E]`, as the infix
grammars do, so it needs nothing from `expression`. The mill, its items and both of its parsers
moved down together into one package, `algebra.grammar.mill`, and `expression.mill` does not exist
any more. `expression.parse` came back in 1.15.0
([#800](https://github.com/rchillyard/Number/issues/800)), as the home of the `Expression` front
ends; it depends on `expression.expr`, and only `top` depends on it, so it joins no cycle.

---

## Keeping it true

`project/PackageGraph.scala` builds the graph, writes the diagram and checks it:

| task | what it does |
|---|---|
| `sbt packageGraphReport` | prints the counts, the cycles and every edge |
| `sbt packageGraphWrite` | regenerates `docs/diagrams/packages.mmd` |
| `sbt packageGraphCheck` | fails if the cycles, or the diagram, have moved — and runs in CI |
| `sbt generateMermaidDiagram` | regenerates the *type* diagrams and `index.md` in `docs/diagrams/` |
| `sbt mermaidDiagramCheck` | fails if those are not what the build would generate — and runs in CI |

`packageGraphCheck` compares the measured strong components with `packageGraphKnownCycles` in
`build.sbt` **in either direction**. A new cycle fails the build; so does a cycle that has been
*fixed*, until the list and the diagram are updated to say so. That second half is deliberate. The
type diagrams in `docs/diagrams/` went stale because nothing ever compared them with the code, and
a record that is allowed to drift is worse than no record, because it is believed.

**That gap is closed as of [#752](https://github.com/rchillyard/Number/issues/752).**
`mermaidDiagramCheck` does for the type diagrams what `packageGraphCheck` does for `packages.mmd`:
it regenerates into a temporary directory and fails if the result differs from what is committed.
It took two lapses to justify it — the diagrams were stale through #653, #657 and #652, and again
by 115 lines at [#746](https://github.com/rchillyard/Number/issues/746), of which only 27 belonged
to the change that happened to regenerate them.

`packageGraphKnownCycles` is the same device as `mimaBinaryIssueFilters` above it in `build.sbt`:
a written-down baseline, with the reason beside each entry, that has to be edited on purpose.

### Why it reads bytecode and not imports

An import list is not a dependency list. The case that prompted this check was
`core.mill.MillParser` — removed with the rest of `core.mill` by
[#760](https://github.com/rchillyard/Number/issues/760), so the measurement below is a record of
how things stood when the check was written rather than something you can reproduce today. It
named nothing from `core.parse` or `core.inner`, and depended on both: its compiled form carried
forwarders returning
`core.parse.SignificantSpaceParsers$ParserOps` and `core.inner.BaseRationalParser$RatioNumber$`,
inherited down the parser tower. Measured together on the commit that introduced this check, the
import graph had 62 edges where the compiled graph had 66, and five of the six differences were
inherited members of exactly that kind. The strong components happened to come out the same either
way — but only because the missing edges happened not to close a cycle, which is not a thing to
build a check on.

[#652](https://github.com/rchillyard/Number/issues/652) produced the sharper case. Until it,
`Representation.scala` and `Value.scala` each held guards reading `rational.isInteger`. `Rational`
has no such member; the lines typechecked by applying an implicit conversion found in `Rational`'s
companion and asking `core.numerical.Number` instead. Neither file imported anything from
`core.numerical`, and across the whole of `core.inner` only `Rational.scala` did — so by imports,
these two files had no edge at all, while their class files called straight into the numeric
tower. An implicit conversion is invisible to an import scan by construction, which is most of
why that edge was mis-attributed twice.

Resolving unqualified names against declared names is worse again. `NumberSet` declares `C`, `N`,
`Q`, `R` and `Z`, which collide with ordinary type parameters; matching on names invents around
fifty edges that do not exist.

Reading class files also needs no Scala 3 subprocess and no `tasty-query`, which matters: that is
exactly how the *type* diagram generator broke. `MermaidMain` walks TASTy through `tasty-query`,
whose supported TASTy version is fixed per release, and when this build moved to Scala 3.9.0 the
pinned 1.6.1 could no longer read anything. It caught every failure in a `Try`, reported
`Extracted 0 distinct types`, wrote six empty diagrams over the real ones and exited 0. See
[#645](https://github.com/rchillyard/Number/issues/645).

---

## See also

- [`../diagrams/index.md`](../diagrams/index.md) — the generated *type* diagrams, which are about
  inheritance and composition between classes, not about packages. They are regenerated by
  `sbt generateMermaidDiagram` and, since
  [#650](https://github.com/rchillyard/Number/issues/650), the output is a function of the code
  alone: a given tree always produces the same bytes. Since
  [#752](https://github.com/rchillyard/Number/issues/752) they are checked against the committed
  copies by `sbt mermaidDiagramCheck`, the way `packageGraphCheck` checks `packages.mmd`, and
  that check runs in CI. Before #650 such a check would have failed at random; between #650 and
  #752 it was merely absent, and the diagrams went stale twice in that window.
- [#631](https://github.com/rchillyard/Number/issues/631) — the `core` dependency knot.
- [#643](https://github.com/rchillyard/Number/issues/643) — why the parsers, and not the `Field`
  edges, were the binding constraint.
