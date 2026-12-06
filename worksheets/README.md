# worksheets

This module has no sources. It exists so that the repository's `.sc` worksheets are compiled.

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

It catches compilation, and nothing else: a moved package, a renamed member, a changed
signature. It does **not** catch a worksheet that compiles and computes the wrong answer —
which is what [#606](https://github.com/rchillyard/Number/issues/606) was. For that a worksheet
needs a mirror spec in `top/src/test`; seven have one.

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
