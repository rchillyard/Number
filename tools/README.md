# tools

Developer scripts that are not part of the build and not published. Nothing here is
compiled by sbt, and nothing in `src` may depend on it.

Python 3, standard library only, so that a fresh clone can run them without setting
anything up. Keep it that way: a tool that needs installing is a tool nobody runs.

## find_hollow_tests.py

Finds ScalaTest declarations that exist in the source and run nothing — three
populations, all of which report success because they did nothing:

| kind | what it is |
| --- | --- |
| `EMPTY` | `it should "..." in { }`, a body with nothing in it |
| `HOLLOW` | a body holding only comments; ScalaTest runs it and reports it as passing |
| `COMMENTED` | the declaration is itself inside a comment, so it is never compiled |

```bash
python3 tools/find_hollow_tests.py
```

Scans the repository (every `*Spec.scala` outside `target`), prints one line per
finding, and **exits 1 if it finds any**, so it can be wired into CI. That is the point
of having it: the whole problem with a test that checks nothing is that nobody notices,
so the check has to be mechanical rather than a thing somebody remembers to look for.

```bash
python3 tools/find_hollow_tests.py --selftest
```

Checks the tokenizer against eight cases, each of which the scanner got wrong at some
point. Run this if you change it.

### Why it is not a grep

Two of the three populations are invisible to one. A regex cannot tell whether the
declaration it just matched is itself inside a comment, and `[^\n]*` backtracks past a
`}` that appears in a comment, closing a body early and calling a good test hollow. The
first version of this scanner was a regex and reported **32 hollow and 79 commented**
where the truth was **3 and 80** — and those figures reached issue #677 before the
mistake was found. So it tokenizes: comments before string literals, and a
triple-quoted string closed at the **last** quote of a run, which is what Scala does
(`"""work for "1""""` ends after four) and what a naive scanner gets wrong, silently,
for the whole rest of the file.

### Provenance

Written for #674 (53 empty bodies) and #677 (80 commented-out declarations plus 3
hollow). On `17ecec1a`, the commit before #677's fix, it reports exactly 83; on the
commit after, zero. See `docs/HISTORY.md` under 1.12.0 for what the 83 turned out to be
— they were not one kind of thing, and two of them were reporting real defects.
