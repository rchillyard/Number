# Package-level architecture

**Measured 2026-12-03**, over the main sources of the six library modules, from the compiled
classes: **20 packages, 65 edges, four non-trivial strong components**, each of them a pair.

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
  numerical["core.numerical<br/>Number, Field, Real, Complex"]
  mill["core.mill<br/>RPN evaluation"]
  inner --> misc
  inner --> parse
  numerical --> inner
  mill --> numerical
```

- **`core.parse`** sits at the bottom beside `core.misc` and depends on nothing in the project.
  Since [#643](https://github.com/rchillyard/Number/issues/643) it holds only the parsing that is
  about no particular type: `SignificantSpaceParsers` with its `LogLevel` family, and
  `ExpressionParser` with `ParseException`. Each type-specific parser now lives beside the type it
  parses, because a parser and its type are mutually dependent by nature —
  `Rational.apply(String)` is *implemented* in terms of `RationalParser` — so the package boundary
  that used to run across that tower was cutting a real cycle in half rather than removing it.
- **`core.misc`** is the dependency-free utility layer: `FP`, `RNG`, `Bumperator` and friends. It
  really is dependency-free as of [#641](https://github.com/rchillyard/Number/issues/641), which
  moved out the two files that were not.
- **`core.inner`** is the representation layer: `Value`, `Rational`, `Representation`, the fuzz
  model (moved down by [#642](https://github.com/rchillyard/Number/pull/642)), and `Prime`,
  `Divides` and `BigNumber` (moved down by
  [#637](https://github.com/rchillyard/Number/pull/637)).
- **`core.numerical`** is the numeric tower proper: `Number`, `Field`, `Real`, `Complex`.
- **`core.mill`** sits above `numerical`, evaluating RPN over it.

The other modules' packages are small enough to read off the diagram. `number.cats`, `number.java`,
`number.parse` and `number.top` depend downwards and have nothing depending on them in turn, apart
from `top -> parse`; `number.problems` is isolated, with no package-level dependency in either
direction — it holds `PotHoles`, which uses only the standard library.

---

## The cycles that remain

Four, listed in `packageGraphKnownCycles` in `build.sbt` with a note on each.

### `{core.inner, core.numerical}`

The subject of [#631](https://github.com/rchillyard/Number/issues/631), and the only one the
1.12.0 sweep has been working on. `core.numerical -> core.inner` is the intended direction; the
return edges are:

| edge | where | removable? |
|---|---|---|
| `core.inner -> core.numerical` | ~~`CoreContext.scala` imports `Field` for `fieldQualifies` and `qualifyingField`~~ | gone in 1.12.0 ([#228](https://github.com/rchillyard/Number/issues/228)) |
| | ~~`Representation.scala` imports `Field`, `Number` and `Real` for `canRaise`~~ | gone in 1.12.0 ([#228](https://github.com/rchillyard/Number/issues/228)) |
| | `Rational.scala`: `case class Rational ... extends NumberLike`, with `asNumber: Option[Number]` and `implicit def convertToNumber` | **no — deliberate** |

**This component has an edge that is there by design, so `core` does not become acyclic.**
`NumberLike` declares `asNumber: Option[Number]`, so anything in `core.inner` that implements it
necessarily depends on `core.numerical`, and `Rational` implementing it is intended — step 4 of
[#631](https://github.com/rchillyard/Number/issues/631) wrote that down and closed it. This
two-package cycle is the end state, not nothing.

`core.misc` was a third member until [#641](https://github.com/rchillyard/Number/issues/641),
which moved `LazyNumber.scala` and `LazyFunction.scala` into `core.inner`. They were the only two
files in `core.misc` that imported `Rational`, and nothing anywhere depends on them, so they could
sit at any layer at or above `inner` — but not below it, which is what `core.misc` is.

The two `Field` rows above are struck through because
[#228](https://github.com/rchillyard/Number/issues/228) removed what created them: the five
`can…` methods on `Representation` and the two `Field` methods on `CoreContext` all turned out to
be dead in production, so they went rather than being rewritten. That changed no count — as
predicted, `Rational`'s edge survives it — but it means the one remaining row is the deliberate
one, which is the point.

Going below two packages would mean revisiting `asNumber`, which
[#360](https://github.com/rchillyard/Number/issues/360) already CONSIDERs redefining as
`Option[Field]` or `Option[Real]`. Nobody has agreed to that.

An earlier projection in [#631](https://github.com/rchillyard/Number/issues/631),
[#643](https://github.com/rchillyard/Number/issues/643) and the body of
[#644](https://github.com/rchillyard/Number/pull/644) said 3 → 2 → 0. It was derived by deleting
the abstract `core.inner -> core.numerical` edge without checking whether every file that creates
it could go; see the correction on #631.

### `{algebra.core, algebra.eager}`

`algebra.core` is meant to hold the abstractions, but `Approximate`, `Can`, `Context`, `TypeSafe`
and `Valuable` all name concrete eager types directly — `Eager`, `Complex`, `Real`, `Nat`,
`Structure`. Not yet investigated.

### `{expression.algebraic, expression.expr}`

`Equation` and `QuadraticEquation` are stated in terms of `Expression`, and `Root`, `BiFunction`
and `ExpressionExtractors` pattern-match on them. Mutual by construction rather than by accident.

### `{expression.mill, expression.parse}`

The same parser-beside-its-type knot that [#643](https://github.com/rchillyard/Number/issues/643)
untied inside `core`, still tied in `expression`: `Mill.parse(String)` goes through `MillParser`,
which builds a `Mill`. The remedy that worked in `core` — move the parser in beside its type —
would apply here unchanged.

---

## Keeping it true

`project/PackageGraph.scala` builds the graph, writes the diagram and checks it:

| task | what it does |
|---|---|
| `sbt packageGraphReport` | prints the counts, the cycles and every edge |
| `sbt packageGraphWrite` | regenerates `docs/diagrams/packages.mmd` |
| `sbt packageGraphCheck` | fails if the cycles, or the diagram, have moved — and runs in CI |

`packageGraphCheck` compares the measured strong components with `packageGraphKnownCycles` in
`build.sbt` **in either direction**. A new cycle fails the build; so does a cycle that has been
*fixed*, until the list and the diagram are updated to say so. That second half is deliberate. The
type diagrams in `docs/diagrams/` went stale because nothing ever compared them with the code, and
a record that is allowed to drift is worse than no record, because it is believed.

`packageGraphKnownCycles` is the same device as `mimaBinaryIssueFilters` above it in `build.sbt`:
a written-down baseline, with the reason beside each entry, that has to be edited on purpose.

### Why it reads bytecode and not imports

An import list is not a dependency list. `core.mill.MillParser` names nothing from `core.parse` or
`core.inner`, and depends on both: its compiled form carries forwarders returning
`core.parse.SignificantSpaceParsers$ParserOps` and `core.inner.BaseRationalParser$RatioNumber$`,
inherited down the parser tower. Measured together on the commit that introduced this check, the
import graph had 62 edges where the compiled graph had 66, and five of the six differences were
inherited members of exactly that kind. The strong components happened to come out the same either
way — but only because the missing edges happened not to close a cycle, which is not a thing to
build a check on.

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
  inheritance and composition between classes, not about packages.
- [#631](https://github.com/rchillyard/Number/issues/631) — the `core` dependency knot.
- [#643](https://github.com/rchillyard/Number/issues/643) — why the parsers, and not the `Field`
  edges, were the binding constraint.
