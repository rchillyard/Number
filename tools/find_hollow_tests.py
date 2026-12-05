#!/usr/bin/env python3
"""Find ScalaTest declarations that exist in the source and run nothing.

Three populations, all of which report success because they did nothing:

  EMPTY      `it should "..." in { }` -- a body with nothing in it at all.
  HOLLOW     a body holding only comments. ScalaTest runs it, it throws
             nothing, and it is reported as passing.
  COMMENTED  the declaration itself is inside a comment, so it is not even
             compiled. These are tests somebody wrote, ran and switched off.

The first two were issue #674 (53 of them), the third #677 (80), and between
them they had been accumulating since the multi-module restructure. See
docs/HISTORY.md under 1.12.0 for what they turned out to be.

Usage:
    python3 tools/find_hollow_tests.py [ROOT]      # default: the repo root
    python3 tools/find_hollow_tests.py --selftest  # check the tokenizer

Exits 1 if anything is found, 0 if clean, so it can be wired into CI. That is
the point of having it: the whole problem with a test that checks nothing is
that nobody notices, so the check has to be mechanical.

WHY THIS IS NOT A GREP. Two of the three populations are invisible to one, and
a regex that tries gets them wrong -- the first version of this scanner
reported 32/79/111 where the truth was 3/80/83, and the figures were published
on #677 before the mistake was found. A regex cannot tell whether the
declaration it just matched is itself inside a comment, and `[^\\n]*` happily
backtracks past a `}` that appears in a comment, closing a body early and
calling a perfectly good test hollow. So this tokenizes first.

No dependencies beyond the standard library, deliberately: it has to be
runnable by anyone who has just cloned the repository.
"""
import pathlib
import re
import sys

# `it should "..."` and `they should "..."`, with the escapes a Scala string
# literal allows. The name is captured for reporting only.
DECL = re.compile(r'\b(?:it|they)\s+should\s+"((?:[^"\\]|\\.)*)"')

SKIP_DIRS = {'target', '.git', '.idea', '.bsp'}


def live_mask(src):
    """Return a list of bools, one per character, True where src is live code.

    Comments and the insides of string literals are False. String literals are
    marked True because a brace inside one must not close a body -- what
    matters is only that the scanner stays in step with the source.
    """
    mask = [False] * len(src)
    i, n = 0, len(src)
    while i < n:
        # NOTE comments must be recognised BEFORE string literals. A lone `"`
        # inside a line comment would otherwise open a string literal and
        # swallow the rest of the file. This was the scanner's first bug.
        if src.startswith('//', i):
            j = src.find('\n', i)
            i = n if j < 0 else j
        elif src.startswith('/*', i):
            # Scala nests block comments, but no file here does, and treating
            # them as flat only risks ending one early -- which shows up as a
            # desynchronized count, and the self-test below would catch it.
            j = src.find('*/', i)
            i = n if j < 0 else j + 2
        elif src[i] == '"':
            if src.startswith('"""', i):
                j = src.find('"""', i + 3)
                if j < 0:
                    j = n
                else:
                    # NOTE Scala closes a triple-quoted string at the LAST of a
                    # run of quotes, so `"""work for "1""""` has the content
                    # `work for "1"` and ends after FOUR quotes. Taking the
                    # first `"""` leaves a stray quote that opens a new string
                    # literal and desynchronizes everything after it -- which
                    # is why RealSpec and NumberSpec were missing from the
                    # first scan entirely. This was the scanner's second bug,
                    # and neither was found by reading it.
                    j += 3
                    while j < n and src[j] == '"':
                        j += 1
            else:
                j = i + 1
                while j < n and src[j] != '"':
                    j += 2 if src[j] == '\\' else 1
                j = min(j + 1, n)
            for k in range(i, j):
                mask[k] = True
            i = j
        else:
            mask[i] = True
            i += 1
    return mask


def _matching_brace(src, mask, start):
    """Index of the `{` opening a body at or after start, and of its `}`.

    Returns None if no body is found before the enclosing block closes, which
    is the case for `it should "..." taggedAs X in pending` and friends.
    """
    i = start
    while i < len(src):
        if mask[i]:
            if src[i] == '{':
                break
            if src[i] == '}':
                return None
        i += 1
    else:
        return None
    depth, j = 0, i
    while j < len(src):
        if mask[j]:
            if src[j] == '{':
                depth += 1
            elif src[j] == '}':
                depth -= 1
                if depth == 0:
                    return i, j
        j += 1
    return None


def findings(path):
    """Yield (kind, line, name) for each declaration in path that runs nothing."""
    src = path.read_text(encoding='utf-8')
    mask = live_mask(src)
    for m in DECL.finditer(src):
        line = src.count('\n', 0, m.start()) + 1
        if not mask[m.start()]:
            yield 'COMMENTED', line, m.group(1)
            continue
        span = _matching_brace(src, mask, m.end())
        if span is None:
            continue
        i, j = span
        body = src[i + 1:j]
        bmask = mask[i + 1:j]
        code = ''.join(c for c, live in zip(body, bmask) if live).strip()
        if not code:
            yield ('EMPTY' if not body.strip() else 'HOLLOW'), line, m.group(1)


def scan(root):
    rows = []
    for p in sorted(root.rglob('*Spec.scala')):
        if SKIP_DIRS & set(p.parts):
            continue
        for kind, line, name in findings(p):
            rows.append((kind, p.relative_to(root), line, name))
    return rows


# --------------------------------------------------------------------------
# Self-test. Each case is one the scanner got wrong at some point; they are
# cheap to run and they are the only reason to trust the counts.
# --------------------------------------------------------------------------
CASES = [
    # (source, expected findings as (kind, name) pairs)
    ('class S { it should "live" in { x shouldBe 1 } }', []),
    ('class S { it should "empty" in { } }', [('EMPTY', 'empty')]),
    ('class S { it should "hollow" in {\n // x shouldBe 1\n } }',
     [('HOLLOW', 'hollow')]),
    ('class S {\n //  it should "off" in {\n //    x shouldBe 1\n //  }\n }',
     [('COMMENTED', 'off')]),
    # A `"` inside a line comment must not open a string literal.
    ('class S {\n // a lone " quote\n it should "after" in { x shouldBe 1 }\n }',
     []),
    # A `}` inside a comment must not close the body early.
    ('class S { it should "brace" in {\n'
     '  // mkString("{",",","}")\n  x shouldBe 1\n } }', []),
    # Scala closes a triple-quoted string at the LAST quote of a run.
    ('class S {\n it should """work for "1"""" in { x shouldBe 1 }\n'
     ' it should "after" in { y shouldBe 2 }\n }', []),
    # A block comment holding a declaration.
    ('class S {\n /**\n it should "scaladoc" in {\n x shouldBe 1\n }\n */\n }',
     [('COMMENTED', 'scaladoc')]),
]


def selftest():
    failed = 0
    for n, (src, expected) in enumerate(CASES, 1):
        path = pathlib.Path(f'<case {n}>')
        # findings() reads a file; inline the two lines it needs instead.
        mask = live_mask(src)
        got = []
        for m in DECL.finditer(src):
            if not mask[m.start()]:
                got.append(('COMMENTED', m.group(1)))
                continue
            span = _matching_brace(src, mask, m.end())
            if span is None:
                continue
            i, j = span
            body, bmask = src[i + 1:j], mask[i + 1:j]
            code = ''.join(c for c, l in zip(body, bmask) if l).strip()
            if not code:
                got.append(('EMPTY' if not body.strip() else 'HOLLOW',
                            m.group(1)))
        if got != expected:
            failed += 1
            print(f'FAIL {path}: expected {expected}, got {got}')
    if failed:
        print(f'{failed} of {len(CASES)} self-tests failed')
        return 1
    print(f'all {len(CASES)} self-tests pass')
    return 0


def main(argv):
    if '--selftest' in argv:
        return selftest()
    if '-h' in argv or '--help' in argv:
        print(__doc__)
        return 0
    args = [a for a in argv if not a.startswith('-')]
    # Default to the repository root, which is this file's parent's parent.
    root = pathlib.Path(args[0]) if args else pathlib.Path(__file__).resolve().parent.parent
    rows = scan(root)
    for kind, path, line, name in sorted(rows, key=lambda r: (r[0], str(r[1]), r[2])):
        print(f'{kind}\t{path}:{line}\t{name}')
    counts = {k: sum(1 for r in rows if r[0] == k)
              for k in ('EMPTY', 'HOLLOW', 'COMMENTED')}
    total = len(rows)
    print(f'--- {total} declarations run nothing '
          f'({counts["EMPTY"]} empty, {counts["HOLLOW"]} hollow, '
          f'{counts["COMMENTED"]} commented out) ---')
    return 1 if total else 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
