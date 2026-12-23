# ANSI conformance

Run the upstream [`ansi-test`](https://gitlab.common-lisp.net/ansi-test/ansi-test)
suite with `make ansi-test` or, on Windows, `build.bat msvc ansi-test`.
Miser does not ship a copy of the suite. The runner, `tools/ansi-test.lisp`,
fetches a pinned revision into `build/ansi-test/` (ignored by Git) and
runs each test file in a separate Miser process.

## Results

- Miser revision: `53f22e6`
- `ansi-test` revision: `941290a6`
- Timeout: 60 seconds per file

**Miser passed 21,821 of 21,871 tests (99.77%).** The other 50 failed.
All 740 files ran without load errors, crashes, or timeouts.

| Chapter | Pass | Fail |
|---|---:|---:|
| symbols | 1,144 | 0 |
| eval-and-compile | 318 | 0 |
| data-and-control-flow | 1,422 | 4 |
| iteration | 836 | 7 |
| objects | 859 | 4 |
| conditions | 671 | 0 |
| cons | 1,882 | 0 |
| arrays | 1,354 | 2 |
| hash-tables | 166 | 0 |
| packages | 499 | 0 |
| numbers | 1,433 | 10 |
| sequences | 3,281 | 3 |
| structures | 1,394 | 0 |
| types-and-classes | 616 | 5 |
| strings | 463 | 1 |
| characters | 259 | 0 |
| pathnames | 214 | 1 |
| files | 87 | 0 |
| streams | 782 | 11 |
| printer | 2,443 | 0 |
| reader | 673 | 0 |
| system-construction | 75 | 2 |
| environment | 210 | 0 |
| misc | 740 | 0 |
| **Total** | **21,821** | **50** |

## Deliberate deviations

Miser deliberately departs from the standard in two cases. The runner
disables the corresponding `ansi-test` notes, so the totals above exclude
the affected tests.

- **A `(vector nil)` is not a string.** The Common Lisp HyperSpec (CLHS)
  defines `string` as the union of `(vector c)` over all subtypes `c` of
  `character`. Since `nil` is such a subtype, `(make-array 0 :element-type nil)`
  would be a string. In Miser, `stringp`, the string functions, and the
  printer recognize only strings stored as UTF-8, not vectors of element
  type `nil`. The disabled note is `:nil-vectors-are-strings`.
- **`make-condition` rejects compound type specifiers.** Miser accepts a
  condition class or its name. A call such as
  `(make-condition '(or program-error type-error))` signals a `type-error`.
  The suite flags this case as a likely problem in the specification.
  The disabled note is `:make-condition-with-compound-name`.

## Extensions

These extensions affect standard Common Lisp operators. For Gray streams,
the CLOS metaobject protocol, threads, and the FFI, see the
[manual](manual.md#extensions).

- **Character names.** [CLHS 13.1.7](https://www.lispworks.com/documentation/HyperSpec/Body/13_ag.htm)
  requires `Newline` and `Space`. Miser supports all six semi-standard
  names: `Backspace`, `Tab`, `Linefeed`, `Page`, `Return`, and `Rubout`.
  The reader and `name-char` also accept `Nul`, `Null`, `Bell`, `Bel`, `Bs`,
  `Lf`, `Vt`, `Ff`, `Cr`, `Escape`, `Esc`, `Sp`, `Delete`, and `Del`, as
  well as hexadecimal character codes prefixed with `U` or `U+`. For example,
  `#\Vt` and `#\U+0B` both denote a vertical tab.
- **Hash tables.** `make-hash-table` accepts custom tests registered with
  `miser-ext:define-hash-table-test` or paired with `:hash-function`. It
  also accepts `:weakness` for weak references and `:synchronized t` for
  per-operation locking.
- **`loop` clause order.** The [CLHS grammar](https://www.lispworks.com/documentation/HyperSpec/Body/m_loop.htm)
  puts `for` clauses before termination tests. Miser also allows `while`,
  `until`, and `repeat` before or between `for` clauses.
- **`make-instance` accepts condition classes.** If `some-condition` names
  a condition class, `(make-instance 'some-condition :initarg value)` calls
  `make-condition`. The standard leaves this behavior undefined. Coalton's
  `define-exception` depends on it.
- **Non-finite floats.** Miser supports IEEE infinities and NaNs. A NaN
  satisfies `float` but not `(float * *)`.
- **Package-local nicknames.** `defpackage` accepts `:local-nicknames`.
  `find-package` checks the local nicknames of `*package*` before global
  names and nicknames.
- **Slot access.** `slot-value` works on conditions and structure objects.
  The [CLHS](https://www.lispworks.com/documentation/HyperSpec/Body/f_slt_va.htm)
  leaves both cases unspecified.
- **`subtypep` accepts undefined type names.** A macro can ask about a type
  that the same file defines later. If the answer depends on the missing
  definition, `subtypep` returns two values, both `nil`. Otherwise, it can
  give a definite answer: `(subtypep 'x 'x)` and `(subtypep 'x t)` both
  return two true values even if `x` is undefined. The standard requires
  valid type specifiers. Coalton's match compiler relies on this extension.
  `typep` still signals an error for an undefined type.
- **Symbolic links.** `(directory pattern :resolve-symlinks nil)` returns
  pathnames as found instead of resolving symbolic links.

## Implementation choices

**Generic function keywords.** As [CLHS 7.6.5](https://www.lispworks.com/documentation/HyperSpec/Body/07_fe.htm)
specifies, `&key` on the generic function or any method enables keyword
checking, even if that method is not applicable. Only the generic function
and the applicable methods contribute keyword names. `&rest` alone
contributes none. When all applicable methods take `&rest` without `&key`,
the `program-error` for unrecognized keywords offers an `accept-keywords`
restart. It passes the original arguments unchanged for this call only.
To forward arbitrary keywords, use `&rest options &key &allow-other-keys`
on the forwarding method.

**Handler order.** When a handler declines, Miser tries the next applicable
handler in the same `handler-bind` before looking outside it. This follows
the [macro description](https://www.lispworks.com/documentation/HyperSpec/Body/m_handle.htm)
rather than [CLHS 9.1.4](https://www.lispworks.com/documentation/HyperSpec/Body/09_ad.htm).

**Mixed `loop` termination tests.** [CLHS 6.1.1.5.3](https://www.lispworks.com/documentation/HyperSpec/Body/06_aaec.htm)
allows multiple tests. Neither it nor [CLHS 6.1.4](https://www.lispworks.com/documentation/HyperSpec/Body/06_ad.htm)
says which default takes precedence when `thereis` (`nil`) appears with
`always` or `never` (`t`). Miser signals a `style-warning` at macroexpansion.
Like SBCL and Clozure CL, it defaults to `t` in either clause order.
The first of these tests to end the loop still returns immediately, skipping
`finally`. On normal termination a `return` in `finally` overrides the default.

**Pathname versions.** [CLHS `equal`](https://www.lispworks.com/documentation/HyperSpec/Body/f_equal.htm)
requires corresponding pathname components to be equivalent. Like SBCL and
Clozure CL, Miser treats all versions of a physical pathname as equivalent:
neither POSIX nor Windows namestrings encode a version. `equal`, `equalp`,
and hashing therefore ignore the version of a physical pathname, even
`:wild` or a number. Logical pathname versions remain significant.

This does not change `pathname-version` or [the merging rules](https://www.lispworks.com/documentation/HyperSpec/Body/f_merge_.htm).
For example, `(merge-pathnames "cap/" "/root/")` has version `:newest`
but is `equal` to `#P"/root/cap/"`, whose version is `nil`. Only `nil`
can inherit a version in a later merge.

[CLHS `*print-readably*`](https://www.lispworks.com/documentation/HyperSpec/Body/v_pr_rda.htm)
requires a similar object on reading, and [CLHS 3.2.4.2.2](https://www.lispworks.com/documentation/HyperSpec/Body/03_bdbb.htm)
defines pathname similarity component by component. A literal reading
would require preserving the version too. Like SBCL and Clozure CL, Miser
treats the physical version as insignificant here and prints `#P"/root/cap/"`
for both pathnames, even when `*print-readably*` is true.

**Structure redefinition.** An incompatible `defstruct` redefinition signals
a continuable error. The `continue` restart installs a new layout, so existing
instances no longer have that type. If the slot count is unchanged, Miser
also offers `update-layout` to reuse the old layout in place.

**Scope of `optimize` proclamations.** A top-level proclamation such as
`(declaim (optimize (debug 3)))` applies to the rest of the file, not to
files compiled afterward. Both `compile-file` and `load` restore the
previous optimization policy when they return, just as they restore
`*package*` and `*readtable*`. This holds whether `load` reads source
or a compiled tape.

Other proclamations, such as `special`, `inline`, `notinline`, and `ftype`,
remain in effect after `compile-file` and `load` return. Outside a file,
for example at the REPL or with `-e`, `proclaim` and `declaim` change the
global optimization policy.

The CLHS leaves it unspecified whether the compile-time effects of
`declaim` persist after compilation. It says that `proclaim` establishes
a declaration in the global environment. Restoring the policy after `load`
departs from a literal reading of that rule. SBCL makes the same choice.

## Known issues

These are the 50 failures at the revision above, grouped by cause. Names in
parentheses identify the tests. Some tests require more than the standard does.

### Evaluation and macros

- When assigning to symbol macros, `psetq` and `multiple-value-setq` evaluate
  the subforms of the places after the value forms instead of evaluating
  everything from left to right (`psetq.7`, `multiple-value-setq.5`,
  `multiple-value-setq.8`).
- `(values-list '(a b c . d))` signals a `type-error` with `list` as the
  expected type. The reported datum is the entire dotted list, which
  satisfies that type (`values-list.error.4`).
- A free `special` declaration in the body of `dolist` does not extend to
  its result form (`dolist.17`). In `with-output-to-string`, it does not
  extend to the `:element-type` form (`with-output-to-string.16`).

### `loop`

- In `when x collect it and collect it`, the second `it` refers to the
  value of the test rather than to a user variable named `it` (`loop.14.29`).
- In `for x from 1 to 5`, Miser increments `x` once more before the loop
  ends. The `finally` clause sees `6` rather than `5`. With
  `of-type (integer 1 5)`, that last step takes `x` outside its declared
  type. The suite flags these tests with a note (`loop.1.39` through
  `loop.1.43`).

### CLOS and compilation

- When `compile-file` saves objects using `make-load-form`, the creation
  and initialization forms do not run in the order their dependencies
  require (`make-load-form.order.8`, `make-load-form.order.13`,
  `make-load-form.order.14`).
- Given a relative pathname, `compile-file` leaves `*compile-file-truename*`
  and related pathnames relative (`compile-file.16`).
- The message printed by `(load stream :verbose t)` differs from what the
  test expects (`load.8`).

### Types

- `upgraded-array-element-type` does not preserve the subtype relationship
  for some pairs of types in the suite (`upgraded-array-element-type.8`).
- `subtypep` gives an incorrect answer for complex types with bounded
  component types (`subtypep-complex.8`).
- For a positive bignum, `type-of` returns a type that is not a subtype of
  `unsigned-byte`, even though the number itself is an `unsigned-byte`
  (`type-of.1`).
- CLOS represents the built-in stream classes as instances of
  `structure-class`, but the type system does not recognize `stream` as a
  subtype of `structure-object`
  (`all-structure-classes-are-subtypes-of-structure-object`,
  `all-structure-classes-are-subtypes-of-structure-object.2`).
- When `x` is an empty `(vector nil)`, `(stringp x)` and `(typep x 'string)`
  disagree. Under Miser's policy, both should return `nil` (`stringp.1`).

### Union result types

`make-sequence`, `map`, `concatenate`, and `coerce` accept a result type
such as `(or (vector bit) (vector t))` and choose one representation.
The tests expect an error. Whether Miser should reject these result types
remains an open policy question (`make-sequence.error.15`, `map.error.10`,
`concatenate.error.6`, `coerce.error.10`).

### Streams

- Given a non-stream, `read-byte`, `write-byte`, `clear-input`, `clear-output`,
  `finish-output`, and `force-output` dispatch to Gray stream methods before
  checking the argument's type. When no method applies, they signal a
  `simple-error` instead of a `type-error` (`read-byte.error.5`,
  `write-byte.error.4`, `clear-input.error.5`, `clear-output.error.3`,
  `finish-output.error.3`, `force-output.error.3`).
- In the run above, `peek-char` with a peek type of `t` skipped a fixed set
  of whitespace characters (`peek-char.20`, `peek-char.21`). It now uses
  the current readtable.
- On an empty broadcast stream, `fresh-line` returns `t` instead of `nil`
  (`make-broadcast-stream.4`).
- When the first component of a concatenated stream is exhausted, `listen`
  returns `nil` instead of checking the next component
  (`make-concatenated-stream.30`).

### Pathnames

In the run above, physical pathnames with only a `:wild` or `:newest`
version printed as `#P""` and were not `equal` to the pathname read back
(`pathnames-print-and-read-properly`). Miser now ignores physical versions
in `equal`, as described under [Implementation choices](#implementation-choices).

### Results the standard permits

- On underflow, `exp` and `expt` return zero instead of signaling
  `floating-point-underflow`. The CLHS leaves this choice to the
  implementation. The suite flags these tests with a note (`exp.error.8`
  through `exp.error.11`, `expt.error.8` through `expt.error.11`).
- In the run above, `max` and `min` converted the selected fixnum to a
  float (`max.2`, `min.2`). This also affected the `max` method combination
  (`defgeneric-method-combination.max.5`). Miser now returns the selected
  argument unchanged, even when mixing rationals and floats or different
  float formats. The [CLHS](https://www.lispworks.com/documentation/HyperSpec/Body/f_max_m.htm)
  permits either choice.
- `vector-push-extend` grows a displaced vector to 10 elements where the
  test expects exactly 9. The `extension` argument specifies a minimum
  increase, not an exact one (`vector-push-extend.24`).
