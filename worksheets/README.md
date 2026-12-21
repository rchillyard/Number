# worksheets

This module exists so that the repository's `.sc` worksheets are compiled, and so that what
they print is checked. Its only source is the transcript runner, in its test tree.

A `.sc` file sits on no source path, so `sbt compile` never looks at one. Five worksheets
stopped compiling in a package move and nobody noticed until they were opened by hand — that
is [issue #684](https://github.com/rchillyard/Number/issues/684).

The `generateWorksheetWrappers` task in `build.sbt` finds every `.sc` in the repository, wraps
each one in an `object`, and writes the result into this module's **test** source tree
(`worksheets/target/.../src_managed/test/worksheets/`). `sbt Test/compile` and `sbt test` —
both of which CI runs — then compile them against `top`, and so against every module. A
worksheet that stops compiling now fails the build.

The generated files are build output. They are never committed, and editing one changes
nothing: edit the `.sc` file it names in its header.

## What this does and does not catch

Compiling catches a moved package, a renamed member or a changed signature. It does **not**
catch a worksheet that compiles and computes the wrong answer, which is what
[#606](https://github.com/rchillyard/Number/issues/606) was. The transcripts catch that.

## Transcripts

`WorksheetTranscripts` runs each worksheet through the Scala 3 REPL, in a JVM forked with this
module's test classpath, and keeps what the REPL prints: one line per value, as in
`val res4: String = "2670.7725±0.25%"`. Anything that varies from run to run is replaced by a
fixed token. A function value becomes `<function>`, and an identity hash code becomes `@<hash>`.
The results are committed in [`docs/worksheets`](../docs/worksheets), one `.txt` per worksheet
([#972](https://github.com/rchillyard/Number/issues/972)).

- `sbt worksheetTranscriptCheck` regenerates the transcripts in memory and fails if any differs
  from the committed one, naming the worksheet and its first differing line. CI runs it.
- `sbt generateWorksheetTranscripts` writes them. Run it when a change alters what a worksheet
  prints, read the diff, and commit it if the new value is right. If it isn't, the change is
  wrong.

So a change to what a worksheet prints shows up as a diff in the pull request that causes it.
Nothing is copied from the worksheet, so nothing can drift from it.

Mirror specs in `top/src/test` stay where a value should be asserted against an outside
authority, such as Wolfram. They are no longer needed just to notice a change.

Two worksheets are compiled but not transcribed, and `WorksheetTranscripts.excluded` says why:
- `piWorksheet` is a random Monte Carlo estimate that takes about 100 seconds.
- `Flog template` uses Flog, which isn't on the published classpath.

## Why a module of its own

A worksheet is a scratchpad: it discards values, leaves imports unused, and ends on an
expression. The build's shared options (`-Werror`, `-Wvalue-discard`, `-Wnonunit-statement`,
`-Wunused:all`) forbid all three, so they are switched off for the generated wrappers — and
only for them. Generating into `top`'s test tree instead would have cost `top`'s own tests
`-Werror`.

The wrappers are in the **test** scope, and this module has no `Compile` sources at all,
because `packageGraphCheck` reads `Compile / classDirectory` across the aggregated modules: 34
generated objects in `Compile` would move the package-graph component counts that check exists
to hold still.

Unlike `mermaid`, this module **is** aggregated by `root`. A module outside the aggregate is
only reached by the commands that name it, which is the same silence this module was written
to remove.
