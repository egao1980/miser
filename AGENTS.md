# Working on Miser

Miser is an economical implementation of ANSI Common Lisp. We develop
it with AI assistance. The people who maintain Miser decide what
belongs in it and stand behind what ships.

AI can write code and tests that agree with each other and are both
wrong. Be your own first reviewer. Earn trust by making each change
easy to understand and being candid about what you couldn't verify.

## General

- Correctness first. Follow the Common Lisp HyperSpec and
  [documented deviations](docs/ansi.md#deliberate-deviations), not host
  quirks. Fix root causes. Don't add special cases just to satisfy a
  test or library.
- Small binaries and low RAM use are primary goals for Miser and the
  programs it builds. Accept a larger footprint when gains in speed
  or functionality far outweigh the cost.
- Prefer simple, direct code. Reuse what exists. Avoid speculative
  abstractions and unnecessary dependencies.
- Be pragmatic. Don't sacrifice clarity or portability for marginal gains.
- Evaluate proposals critically. A request to discuss a change is not
  a request to make it.
- Make routine decisions independently. For consequential design choices,
  discuss the tradeoffs and your recommendation with the user before coding.
- Solve the general problem, but keep the change focused. Check what
  else depends on the current behavior. Leave unrelated issues alone
  unless they block progress.
- Before 1.0.0, favor simplicity over backward compatibility.
- Measure the intended improvement and any plausible regressions before
  every PR, not every turn. Compare before and after under the same conditions.
  [Application benchmarks](tests/bench) build `HEAD`, not local edits.
- Original designs are welcome, as are ideas from other Lisp
  implementations. Before copying or adapting their code, verify what
  the license permits and requires and discuss the reuse with the user.

## Source hygiene

The source code is as much the product as the executable, written for
humans first and agents second. Before finishing a change, audit your
diff for what can be removed or unified:

- Delete superseded code in the same change: old helpers, dead branches,
  unused `#define`s, and obsolete fallbacks, scaffolding, or tests. Check
  callers repo-wide; if nothing outside the file uses a symbol, drop its
  header declaration or `:export` (and make C helpers `static`).
- Search before adding a helper. Reuse existing kernel, stream, and OS
  helpers, and standard CL where already loaded. Put logic shared by
  POSIX and Windows in `os_common.c` or `os_socket.h`, not duplicated in
  both.
- Factor repeated boilerplate, but do not trade away hot-path speed or
  interrupt safety (in particular, never introduce a function-entry
  safepoint or allocation between acquiring an OS resource and entering
  `unwind-protect`, or inside a non-deferred lock transition).
- Keep cold-world and tape bloat out of file-private code: use top-level
  `macrolet` (or `(eval-when (:compile-toplevel :execute) ...)`) for
  private Lisp macros, and add `(:copier nil)`, `(:predicate nil)`, and
  `:read-only t` on internal `defstruct`s whose generated functions are
  unused.

## Source conventions

- Prefer Lisp for language features.
- Follow the [Lisp style guide][style]:
  - Quote keywords used as data, e.g. `(getf options ':report)`. Leave
    keyword argument markers and unevaluated syntax unquoted.
  - Prefer `cond` to `if` with `progn`.
  - Use `when` or `unless` for error guards.
  - Start each internal Lisp file with one `defpackage` named for its path:
    `src/compiler/regalloc.lisp` defines `miser-internal/compiler/regalloc`.
- Files marked `:host t` in [build order](src/build-order.lisp) must load
  in SBCL and Clozure CL without target-only packages.
- CI checks that SBCL and Clozure CL produce identical tapes and cold worlds.
- For compiler or bootstrap changes, run `make self-host` before submitting.
  This checks that Miser reproduces the cross-compiled world byte for byte.
- Write portable ISO C11 for the VM. Keep builds warning-free.
  End C sources and headers with a newline.
- Define the Lisp/VM interface in `src/layout.lisp`. Numbered tables are
  append-only within a release. Regenerate headers with `make headers`
  and include them in the change.

## Testing

- Test behavior and invariants, not implementation details. A correct
  rewrite should pass the same tests.
- Focus on subtle edge cases and regressions. Skip cosmetic changes
  and discarded designs.
- Keep iteration fast. Run the smallest set of tests that covers the
  change. Save full suites for final PR checks, not every turn.
- [Test targets](README.md#testing): `make test` (C VM only),
  `make test-lisp` (Lisp), `make test-xc` (cross-compiler).
- Select affected ANSI chapters, e.g. `make ansi-test ANSI_FILES=numbers/`.

## Documentation

- Write for people. Use plain, concrete language. Cut filler and hype.
- Prefer a maintainer's own words for important passages. If you draft
  one, ask a maintainer to review it.
- `docs/design.md`: Explain major compiler and runtime decisions and why
  they matter. Revise in place. Don't log changes or list optimizations.
- `docs/manual.md`: Document user-visible behavior.
- `docs/ansi.md`: Document ANSI conformance — suite results, deliberate
  deviations, extensions, implementation choices, and remaining known
  issues. Delete resolved entries when fixing them; don't log fixes or
  past failures there.
- `README.md`: Include build and test instructions and headline
  performance charts.
- Keep local rationale near the code and history in commits.

## Commit and pull request descriptions

- Give each commit a short, precise subject in the imperative. Use the
  body to explain what changed, why, and how so humans and agents can
  understand the change without the original discussion.
- Don't add `Co-authored-by` trailers for agents.
- In pull requests, list the changes in short, concrete bullets.
- Explain the approach when it helps reviewers. Include benchmark
  results when relevant.
- Skip boilerplate and recaps of tests added or passed.

[style]: https://github.com/stylewarning/lisp-coalton-style
