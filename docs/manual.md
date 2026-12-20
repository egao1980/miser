# The Miser manual

## Running Miser

```
miser [OPTION...] [FILE [ARGUMENT...]]
```

With no arguments, `miser` starts the REPL. It prompts only on a terminal.
Quit with `(miser-sys:exit)` or end-of-file.

| Option | Meaning |
|---|---|
| `-e FORM`, `--eval FORM` | Evaluate FORM without printing its values. |
| `-l FILE`, `--load FILE` | Load Lisp source or a compiled tape. |
| `-i`, `--interactive` | Enter the REPL after evaluating forms and loading files. |
| `-h`, `--help` | Print usage and exit. |
| `--version` | Print the version and exit. |
| `--` | End option processing. Use before a file name starting with `-`. |

You can repeat `-e` and `-l`. Miser processes them in order, runs FILE
if given, then exits unless you specified `-i`.

**Files.** Miser recognizes source files, compiled tapes, and saved worlds
by their contents. A script may start with `#!/usr/bin/env miser`.

**Arguments.** Options must precede FILE. Everything after FILE goes to
the program, even if it looks like an option:

```
miser -i script.lisp     # Load the script with the debugger enabled.
miser script.lisp -i     # Pass "-i" to the script.
```

`(miser-sys:program-arguments)` returns `nil` in the first example and
`("-i")` in the second. `miser-sys:*command-line*` holds the entire
command line, including the program name.

### Environment variables

| Variable | Use |
|---|---|
| `MISER_PRELOAD` | Source file or tape to load before `-e`, `-l`, and FILE in interactive sessions. |
| `MISER_GC_VERBOSE` | Print one line per collection on standard error. |
| `HOME`, `USERPROFILE` | Home directory for `user-homedir-pathname`, in order of preference. |
| `PATH` | On Unix, locate `miser` when invoked by name. |

Miser has no default initialization file. It announces the preload file
on standard error and warns if it's missing. Batch runs and programs with
their own entry point ignore `MISER_PRELOAD`.

### Exit status

| Status | Meaning |
|---|---|
| 0 | Normal completion. |
| 1 | Command-line error or unhandled error in batch mode. |
| 70 | An error occurred before or outside normal error handling. |

`miser` includes `MISER-DEBUG` by default. Interactive sessions enable the
debugger. In batch mode an unhandled error prints a backtrace on standard error.

`(miser-sys:exit :code 2)` exits with status 2 after unwinding the stack,
running the exit hooks, and flushing the standard streams. Add `:abort t`
to exit immediately.

## Developing programs

### Looking things up

In the full release, every symbol exported by Miser's extension packages has a docstring.
`describe` prints it at the REPL; `documentation` returns it as a string:

```lisp
(describe 'miser-sys:run-program)
(documentation 'miser-ext:*module-provider-functions* 'variable)
```

For details on a symbol mentioned in this manual, consult its docstring.

### Loading libraries

Miser is relatively new. Many libraries that rely on extensions to ANSI
Common Lisp don't yet have upstream support for Miser.

**ASDF** is not loaded by default but is included in release archives as
`modules/asdf.tape`.

```lisp
(require "asdf")
(asdf:load-system "miser-socket")
(asdf:load-system "my-system")
```

ASDF finds the shipped [extension systems](#extensions) automatically.
In an `.asd` file, name them in `:depends-on`, for example
`:depends-on ("miser-socket")`. The `miser-concurrency` and `miser-prof`
systems also load `miser-thread`. Without ASDF, `(require "miser-socket")`
still works. Load an extension before reading forms that refer to its package.

If you move `miser`, keep the `modules` directory next to it. Release
builds from source put the extension tapes and `.asd` files in
`build/modules/`, but do not build ASDF itself.

**Module search.** Without explicit pathnames, `require` tries the
functions in `miser-ext:*module-provider-functions*` in order.

The default provider searches `miser-ext:*module-directories*`, starting
with `modules` next to the executable if present. In each directory it
tries `name.tape` before `name.lisp`, using the lowercase module name.

**Quicklisp.** The [client from Git](https://github.com/quicklisp/quicklisp-client)
supports Miser, but the published installer and the client it downloads
don't yet. With a Miser release, clone the client into a new directory
and load it:

```
git clone -c core.autocrlf=false https://github.com/quicklisp/quicklisp-client.git quicklisp
miser -i -l quicklisp/setup.lisp
```

The Git option keeps a stray carriage return out of Quicklisp's HTTP
`User-Agent` header on Windows. The first load downloads the distribution
indexes into the checkout. At the REPL, try `(ql:quickload "cl-ppcre")`.

For later REPL sessions, repeat the `miser` command above.

> [!IMPORTANT]
> Miser does **not** automatically read the `.miserrc` file that
> `(ql:add-to-init-file)` writes. To load Quicklisp whenever you start
> the REPL, set `MISER_PRELOAD` to the absolute path of `quicklisp/setup.lisp`.
> If you already ran `(ql:add-to-init-file)`, you can point `MISER_PRELOAD`
> at `.miserrc` instead.

### Compiling files

`compile-file` writes a **tape** (`.tape`) containing the compiled code.

```lisp
(compile-file "foo.lisp")   ; Write foo.tape.
(load "foo.tape")           ; Load it without invoking the compiler.
```

Run a tape from the command line with `miser foo.tape`.

**File selection.** If no file named `foo` exists, `(load "foo")` chooses
the newer of `foo.lisp` and `foo.tape`. A file with a `.tape` extension
must be a tape.

**Bundles.** To combine tapes in load order:

```lisp
(miser-ext:concatenate-tapes "all.tape" '("a.tape" "b.tape"))
```

ASDF uses this for `compile-bundle-op` and `monolithic-compile-bundle-op`.

### Debugging

Run `miser -i script.lisp` to enter the debugger on an unhandled error.
Type `:bt 10` to see the ten innermost stack frames, or `:help` to list
commands. Invoke a restart by number or by name, as in `:abort`. You can
also enter Lisp forms to evaluate. An error in a command opens a nested
debugger. Use `:abort` to return to the previous level.

**Changing a local variable.** Compile the function at `debug` 3 to
inspect and change its lexical variables. Try this at the REPL:

```lisp
(defun reciprocal (x)
  (declare (optimize (debug 3)))
  (when (zerop x) (break "Zero denominator."))
  (/ 1 x))

(reciprocal 0)
```

Use `:bt` to find the number of the `reciprocal` frame. If it's frame 1,
enter `:frame 1`, then `:locals` to see `x`. Enter `:eval (setq x 4)` and
`:continue`. The call returns `1/4`.

| Command | Action |
|---|---|
| `:frame n`, `:up`, `:down` | Select frame *n*, its caller, or its callee. |
| `:locals`, `:source` | Show the selected frame's variables or source position. |
| `:eval form` | Evaluate a form with the frame's lexical variables. |
| `:return form` | Return the form's values from the selected frame. |
| `:restart-frame` | Retry the call with its original arguments after redefining the function. |
| `:break-on-return` | Stop just before the frame returns normally. |

**Stepping.** Try `(step (reciprocal 2))`. Choose `:step-into` to enter
a call, `:step-next` to step over an expression, `:step-out` to resume in
the caller, or `:continue` to finish without stepping.

Frame control and entry breakpoints need `debug` 2 or 3. To step through
expressions in a function, compile it at `debug` 3. See
[Compilation and optimization](#compilation-and-optimization).
For help setting breakpoints and examining the stack from Lisp, evaluate
`(describe (find-package "MISER-DEBUG"))`.

**SLIME.** From a source build, run `sbcl --script tools/libraries.lisp slime`
to prepare [SLIME](https://github.com/slime/slime) with the Miser Swank
backend. In a fresh Emacs session with the repository root as the current
directory, evaluate:

```elisp
(add-to-list 'load-path (expand-file-name "build/libraries/miser-slime"))
(require 'slime)
(slime-setup '(slime-fancy))
(setq inferior-lisp-program (expand-file-name "build/miser"))
```

On Windows use `build/miser.exe`. Start Miser with `M-x slime`. In a Lisp
buffer, use `C-u C-c C-c` to compile a definition at `debug` 3. In SLIME's
debugger, `t` shows the frame's locals, `v` visits the source, and `e`
evaluates a form in the frame. After fixing and recompiling a definition,
use `r` to retry its call.

## Common Lisp on Miser

Use `#+miser` for Miser-specific code. See [ANSI conformance](ansi.md)
for deviations from the standard and known issues.

### Extensions

| Package | Availability | Facilities |
|---|---|---|
| `MISER-EXE` | Built in | Saving, stripping, and running worlds and executables |
| `MISER-SYS` | Built in | Processes, arguments, environment, native file names, cryptographic random bytes, interrupts, and hooks |
| `MISER-EXT` | Built in | Global variables (`defglobal`), package locks and local nicknames, weak objects, finalizers, hash tables, string/octet encoding, readtable iteration, float modes, compiler source locations, debugging, GC, tapes, and modules |
| `MISER-DEBUG` | Built in | [Debugging](#debugging) and stack inspection |
| `MISER-MOP` | Built in | The CLOS metaobject protocol and Closer MOP utilities |
| `MISER-GRAY` | ASDF system `miser-gray` | User-defined streams |
| `MISER-THREAD` | ASDF system `miser-thread` | Native threads, locks, condition variables, semaphores, timeouts, atomic operations, and interrupt deferral |
| `MISER-CONCURRENCY` | ASDF system `miser-concurrency` | Concurrent data structures built on `MISER-THREAD`, including thread-safe FIFO mailboxes |
| `MISER-SOCKET` | ASDF system `miser-socket` | [Sockets](#sockets), IPv4 and IPv6 addresses, DNS, TCP, UDP, and readiness polling |
| `MISER-TERM` | ASDF system `miser-term` | [Terminal](#terminal) raw mode, dimensions, timed raw input with resize notification, and Unicode display widths |
| `MISER-FFI` | ASDF system `miser-ffi` | [Foreign function interface](#foreign-function-interface), memory, shared libraries, calls, and callbacks |
| `MISER-PROF` | ASDF system `miser-prof` | [Statistical profiling](#statistical-profiling) |
| `MISER-DEFLATE` | ASDF system `miser-deflate` | [DEFLATE, zlib, and gzip compression](#compression) |

These packages and `COMMON-LISP` are locked.

### Files

**Current directory.** `*default-pathname-defaults*` names the directory
where Miser started. Changing `(miser-sys:current-directory)` doesn't
update it. Bind it to `#p""` to follow the process's current directory.

- `truename`, `probe-file`, and `directory` resolve symbolic links.
- `directory` with `:resolve-symlinks nil` returns the names as found.
- `rename-file` replaces an existing destination.
- `miser-sys:replace-file` atomically installs a regular source file at a target path
  (`:if-exists :supersede` preserves existing mode/owner on POSIX and ACLs/attributes
  on Windows; `:if-exists :error` fails without clobbering an existing target) and
  never falls back to truncation.
- `file-write-date` returns `nil` for a missing file.

On Windows, you can use file paths of 260 characters or more without
changing system settings. Windows still limits individual names in a path
and the paths used to change directories, start programs, or load libraries.

### Compression

`miser-deflate:deflate` compresses data and `miser-deflate:inflate`
decompresses it. Both accept an octet vector or read a binary input stream
to EOF. By default they return a new octet vector.

All three formats use DEFLATE. Choose `:format` to match the file or
protocol, and use the same setting in both directions.

| `:format` | Use it for |
|---|---|
| `:raw` (default) | Bare DEFLATE data, as used inside ZIP entries (not whole `.zip` files). |
| `:zlib` | HTTP responses with `Content-Encoding: deflate` and other data in zlib format. |
| `:gzip` | `.gz` files and HTTP responses with `Content-Encoding: gzip`. |

To process a large file without holding it all in memory, pass a binary
output stream as `:destination`. Both functions leave your streams open.

```lisp
(require "miser-deflate")

(with-open-file (in "notes.txt.gz" :element-type '(unsigned-byte 8))
  (with-open-file (out "notes.txt" :direction ':output :element-type '(unsigned-byte 8))
    (miser-deflate:inflate in :format ':gzip :destination out)))
```

You can also pass an octet vector as `:destination`. It must be large
enough for the result. Both functions return the supplied destination and
the number of octets written. To limit the total size of decompressed data,
pass `:max-output-size` in octets to `inflate`. If an error occurs, discard
any output already written.

### Subprocesses

`miser-sys:run-program` takes a list to run a program directly, or a
string to run a shell command. It returns a process object.

| Value of `:input`, `:output`, or `:error` | Meaning |
|---|---|
| `nil` (default) | Use the null device. |
| `t` | Inherit the corresponding standard stream. |
| Pathname designator | Redirect to or from a file. |
| Stream | Use the stream directly for files, otherwise copy through a pipe. |
| `:stream` | Open a pipe to Lisp. Requires `:wait nil`. |
| `:output` | Merge standard error into standard output (`:error` only). |

**Waiting.** By default `run-program` waits for the child to exit.
With `:wait nil`, use `miser-sys:process-wait` to wait for the exit code.
Read any piped output before waiting so the child can't block on a full pipe.

### Threads and shared data

**Special variables.** New threads see global values, not their creator's
dynamic bindings.

**Global variables.** All threads share a variable defined with
`miser-ext:defglobal`. You can't bind it locally or dynamically, declare
it special, redefine it as a constant or symbol macro, or make it unbound.

**Atomic updates.** These three macros return the value the place held
before the operation:

```lisp
(require "miser-thread")

(let ((cell (list 0)))
  (miser-thread:atomic-incf (car cell) 3)            ; returns 0, stores 3
  (miser-thread:atomic-decf (car cell))              ; returns 3, stores 2
  (miser-thread:compare-and-swap (car cell) 2 'done) ; returns 2, stores DONE
  (car cell))                                       ; => DONE
```

`atomic-incf` and `atomic-decf` require a fixnum counter and a fixnum
delta (default `1`). The result wraps around at the fixnum limits.

`compare-and-swap` can store any Lisp object. It replaces the value only
if it is `eq` to the expected value. For example, two distinct lists
don't match even if they are `equal`. The update is atomic for one
place, not for the contents of the object it holds.

All three macros accept `car` or `first`, `cdr` or `rest`, `svref`,
`symbol-value` (the current thread's binding, if any, otherwise the
global value), a writable structure slot accessor, or `slot-value` for
a CLOS instance or class slot.

**Floating point.** Each thread starts with overflow, invalid operation,
and division by zero traps enabled. Rounding is to nearest, ties to even.

**Hash tables.** `make-hash-table` accepts three additional options:

- `:hash-function` supplies a hash function for a custom test.
- `:synchronized t` locks the table for each operation. Use
  `miser-ext:with-locked-hash-table` across several operations.
- `:weakness` selects weak keys, values, or both. With `:key-and-value`
  both must stay live to retain the entry. With `:key-or-value` either suffices.

### Sockets

`miser-socket:with-socket` closes the socket when its body exits. This
example opens a TCP listener on the loopback address and prints the
port the operating system assigned:

```lisp
(require "miser-socket")
(miser-socket:with-socket (listener (miser-socket:tcp-listen "127.0.0.1" 0))
  (multiple-value-bind (address port) (miser-socket:socket-local-address listener)
    (format t "~A:~D~%" (miser-socket:format-address address) port)))
```

`miser-socket:tcp-accept` returns a socket with a character stream
attached by default. Use `miser-socket:socket-stream` to get the stream.

`miser-socket:with-socket-descriptor` binds the operating system's
descriptor for a socket during its body: the file descriptor on POSIX,
the `SOCKET` handle on Windows. Use it to call system socket functions
through `miser-ffi`:

```lisp
(miser-socket:with-socket-descriptor (fd socket)
  (use-descriptor fd))
```

The descriptor stays open and is not reused until the body exits, even
if the socket is closed meanwhile: `socket-close` then shuts the
connection down and the descriptor is closed on exit. The socket still
owns the descriptor: do not close it, and restore whatever the body
changed, such as non-blocking mode, before using the socket through
`miser-socket` again.

An event loop registers a descriptor in one place and removes it in
another. For that, `miser-socket:acquire-socket-descriptor` returns
the descriptor and holds it, with the same guarantee, until a matching
`miser-socket:release-socket-descriptor`. Stop polling before the
release.

### Terminal

`miser-term:with-raw-mode` puts standard input into raw mode and restores
the previous terminal settings on unwind or exit. `miser-term:terminal-size`
returns `(values rows cols)` or `nil` if there's no terminal.

`miser-term:read-bytes` waits for input and returns a byte count and a
status. You can limit the wait with `:timeout` in seconds. If you resize
the terminal while it waits, it returns `0` and `:resize`.

```lisp
(require "miser-term")
(miser-term:with-raw-mode ()
  (let ((buf (make-array 64 :element-type '(unsigned-byte 8))))
    (multiple-value-bind (n status) (miser-term:read-bytes buf :timeout 0.1)
      (format t "status=~S bytes=~D~%" status n))))
```

`miser-term:combining-char-p`, `miser-term:char-display-width`, and
`miser-term:string-display-width` report terminal cell widths for
Unicode characters and strings.

### Foreign function interface

`MISER-FFI` provides low-level foreign primitives for calling C libraries
directly or building higher-level interfaces such as CFFI.

- **Types.** All supported foreign type designators resolve at runtime for
  the running VM:
  - Fixed-width: `:uint8`, `:int8`, `:uint16`, `:int16`, `:uint32`, `:int32`,
    `:uint64`, `:int64`, `:float`, `:double`, `:pointer`, and `:void` (return
    type only).
  - Standard C: `:char`, `:signed-char`, `:unsigned-char`, `:short`,
    `:unsigned-short`, `:int`, `:unsigned-int`, `:long`, `:unsigned-long`,
    `:long-long`, `:unsigned-long-long`, `:size-t`, `:ssize-t`, `:intptr-t`,
    `:uintptr-t`, `:ptrdiff-t`, and `:wchar-t`.
  - Aggregates: `(:struct field...)` and `(:array element count)` (for
    fixed-size arrays inside a struct).

  Use `miser-ffi:foreign-type-size` and `miser-ffi:foreign-type-alignment`
  rather than hardcoding platform sizes in portable worlds.
- **Libraries and calls.** `miser-ffi:open-foreign-library` opens a shared
  library (or `nil` for the current process), `miser-ffi:foreign-symbol-pointer`
  resolves a symbol, and `miser-ffi:make-foreign-signature` prepares a
  signature for `miser-ffi:foreign-call`, `miser-ffi:foreign-call-into`
  (struct return), or `miser-ffi:foreign-call-var`.
  `miser-ffi:foreign-last-error` reads or sets the per-thread `errno`
  (POSIX) or `GetLastError` (Windows) captured across calls.
- **Symbol lookup.** Pass a handle as `:library` to search only that
  library. Keep it open while using its pointers. Without a handle,
  `miser-ffi:foreign-symbol-pointer` searches named libraries in reverse
  order of opening. It searches the process's global scope first on POSIX.
  On Windows it tries the process last: the executable, `kernel32.dll`,
  then the system `ucrtbase.dll` if available. Use the same explicit
  library for operations that share C runtime state, such as `fopen` and
  `fclose`.
- **Memory and pinning.** `miser-ffi:foreign-alloc`, `miser-ffi:foreign-free`,
  and `(setf) miser-ffi:foreign-ref` manage raw memory. On Windows (`/MT`),
  `foreign-free` must only be passed pointers returned by `foreign-alloc`.
  `miser-ffi:with-vector-data-pointer` pins a specialized vector or string
  and keeps it live across its body.
- **Callbacks, structs by value, and `libffi`.** Dynamic builds link
  `libffi` by default (`:miser-ffi-full` in `*features*`), supporting
  `single-float`, variadic calls, passing and returning C structs by value,
  and `miser-ffi:make-foreign-callback`. Signatures must have fewer than
  `call-arguments-limit` arguments. Use `miser-ffi:foreign-call-vector` or
  `miser-ffi:foreign-call-var-vector` when the pointer and signature would
  put the Lisp call over that limit. Callbacks live for the process
  lifetime, must be entered on a thread currently inside `foreign-call`,
  and cannot unwind across C frames. Builds without `:miser-ffi-full` use
  a fixed signature table without `float`, varargs, structs by value, or
  callbacks; static musl builds cannot load shared libraries (no
  `:miser-ffi-libraries`).
- **Saved worlds.** Saving a world zeroes every `miser-ffi:foreign-pointer`
  address in the image and marks saved `miser-ffi:foreign-library` handles
  closed when the world restarts. Reopen libraries from
  `miser-sys:*init-hooks*`.

## Performance

### Compilation and optimization

Miser compiles to bytecode, including code passed to `eval`.

- **Tail calls** reuse the caller's frame at `debug` 0 and 1, even through
  `funcall` and `apply`. A special binding or `unwind-protect` can prevent
  a tail call. At `debug` 2 and 3, recursive calls consume stack space.
- **Safety.** Primitives always check their operands. At safety 1 and above,
  Miser also checks declared types on binding and assignment, and `the`
  outside tail position.
- **Optimization declarations.** `speed` has no effect on code generation.
- **Proclamations in files.** `compile-file` and `load` restore the
  `optimize` policy when they return, as they restore `*package*`. A
  `(declaim (optimize ...))` in a file applies to the rest of that file
  only. The other proclamations of a file, such as `special` and `inline`,
  stay in effect. To change the policy of a session, evaluate `declaim` or
  `proclaim` at the REPL or with `-e`.

Set `debug` in a function's `optimize` declaration to choose how much
information the [debugger](#debugging) can show. Levels 2 and 3 cost
time and space at run time.

| `debug` | Information available |
|---|---|
| 0 | Function name and bytecode offset |
| 1 (default) | Also the lambda list and docstring |
| 2 | Also the original arguments and a separate frame for tail calls |
| 3 | Also the current expression and its visible lexical variables |

`miser-ext:*source-tracking-policy*` controls whether `compile-file`, `load`,
and `eval` record definition source locations:

- `t` (default) — always record source locations, even at `debug` 0 (without
  recording lambda lists or docstrings at `debug` 0).
- `(debug n)` — record only when the effective `debug` quality is at least `n`
  (`0` to `3`).
- `nil` — never record source locations, saving space and avoiding embedded
  source pathnames while keeping lambda lists, docstrings, and `debug` 2/3
  frame information.

To remove already-recorded source locations when saving a world or executable,
use [stripping](#stripping) (`:level 1` or `:keep-source-locations nil`).

**Portable source paths.** Two alists control how Miser records and looks
up source paths. Each entry is a `(from . to)` pair of directory pathname
designators without wildcards. The longest matching directory prefix wins.
On Windows, matching ignores case.

- `miser-ext:*source-tracking-translations*` — rewrites paths as `compile-file`
  and `load` record them (for example, `(cons (truename ".") #P"myapp/")` or
  `#P""` in a build script so saved worlds and tapes do not embed local
  absolute paths).
- `miser-ext:*source-lookup-translations*` — rewrites recorded paths when
  `miser-ext:resolve-source-pathname` is called (as Swank does before opening a
  file, while `miser-ext:definition-source` keeps returning the recorded path
  verbatim). For example, `(push (cons #P"src/" #P"/path/to/miser/src/")
  miser-ext:*source-lookup-translations*)` lets SLIME locate Miser's built-in
  sources from any working directory.

Both translation lists are cleared when `:source-locations` is stripped.

### Data representation

- **Numbers.** Fixnums are 62 bits. Single-floats and most ordinary
  double-floats are immediate.
- **Strings.** UTF-8. Random access to long non-ASCII strings can be
  expensive; sequential access is cheap.
- **Characters.** `char-code-limit` is `#x110000`. Case conversion and
  alphabetic properties cover only Latin-1.

### Garbage collection

Miser uses a precise, nonmoving mark-region collector. All Lisp threads
pause during collection.

- **Frequency.** Allocation triggers collection. Miser adjusts the
  allocation threshold based on the size of the live heap and the time
  spent collecting.
- **Pause time.** The heap has no generations. A large list built at
  startup is traced on every collection while it remains reachable.
  If you build the list before saving the world and leave it unchanged,
  ordinary collections skip that traversal.

`time` reports allocation and GC time for a form. `room` reports heap
usage and cumulative GC time. Set `MISER_GC_VERBOSE` to see the duration
of each collection and how much memory it freed.

### Statistical profiling

`miser-prof` samples Lisp stacks while a program runs. It loads
`miser-thread` automatically. To see where the compiler spends its time:

```lisp
(require "miser-prof")
(defparameter *run* (miser-prof:profile () (compile-file "foo.lisp")))
(miser-prof:print-report *run*)
```

For help interpreting the report, querying samples and comparing runs,
evaluate `(describe (find-package "MISER-PROF"))`.

## Delivering programs

A **world** (`.mir`) is a saved Lisp image with an entry point. An
**executable** bundles a world with its VM so that the program can run
without a Miser installation.

### Saving a world

```lisp
(miser-exe:save-the-world "work")   ; Write work.mir and keep working.
```

`save-the-world` returns the file's truename. The saved world doesn't
resume execution where you called `save-the-world`.

**Entry point.** A world's *toplevel* is the function called at startup.
When it returns, the process exits.

`save-the-world` selects the toplevel rather than inheriting it from the
running world.

- Without `:toplevel`, the world uses Miser's usual command line.
  In the example above, `miser work.mir` starts the REPL.
- With `:toplevel 'main`, Miser calls `(main)` instead.

**Replacing the current world.** `(miser-exe:run-world "work")` starts
`work.mir` in the same process. *No Lisp objects, definitions, or bindings
carry over from the old world.*

> [!IMPORTANT]
> Stop all other threads before saving or replacing a world. Otherwise:
>
> - `save-the-world` and `save-executable` signal `miser-exe:world-save-error`.
> - `run-world` signals `miser-exe:world-run-error`.

### Making an executable

Put the following in `hello.lisp`:

```lisp
(defun main ()
  (let ((name (or (first (miser-sys:program-arguments)) "world")))
    (format t "Hello, ~A!~%" name)))

(miser-exe:save-executable "hello" :toplevel 'main :level 3)
```

`miser hello.lisp` writes `hello` (`hello.exe` on Windows) and exits.
Run `./hello Ada` or `.\hello.exe Ada` to print `Hello, Ada!`.

**Platform.** `save-executable` copies the running VM. Build the program
and its libraries on the target operating system and architecture.

**Signing.** Use `signtool` on Windows or `codesign` on macOS. Miser
signs macOS executables ad hoc. Linux executables can be stripped with
`strip`.

### Save options

`miser-exe:save-the-world` and `miser-exe:save-executable` share most options.

| Option | Applies to | Meaning |
|---|---|---|
| `:toplevel FUNCTION` | Both | Call FUNCTION with no arguments. Exit when it returns. |
| `:level N` | Both | Set the [stripping level](#stripping) (0 to 4, default 0). |
| `:control-stack-size N` | Both | Reserve N MB for the main thread's control stack (default 224). |
| `:report FILE` | Both | Write a stripping report to FILE. |
| `:exit t` | `save-the-world` | Exit instead of returning the file's truename. |
| `:run-hooks nil` | `save-the-world` | Skip the save and init hooks during the save. |
| `:verbose t` | `save-the-world` | Report file size, elapsed time, and hooks called. |

**Toplevel.** By default, a saved program uses Miser's command line.
With your own toplevel, `(miser-sys:program-arguments)` returns *all*
the program's arguments, including options.

**Debugger.** A program with its own toplevel inherits the debugger
setting at save time.

- Batch mode disables the debugger. To enable it, call
  `(miser-ext:enable-debugger)` before saving.
- `:keep-debugger nil` removes the interactive debugger, `MISER-DEBUG`
  facilities, and installed breakpoints. This is the default at stripping
  levels 2 and above. Instrumented code still runs, but `step` evaluates
  its form without stopping. Unhandled errors still print a backtrace.
- `:keep-debugger t` retains the debugger without changing whether it's
  enabled. Keep the compiler for evaluation and `:keep-source-locations t` for
  source locations.

**Stack size.** The bare VM can override the saved setting:
`miser-vm --control-stack-size 32 work.mir`.

### Save and startup hooks

Miser saves global values, not the saving thread's dynamic bindings.
It initializes the standard streams, current directory, command line,
and platform features at startup.

| Hook | When it runs |
|---|---|
| `miser-exe:*save-hooks*` | Before stripping and saving |
| `miser-sys:*init-hooks*` | At startup before the toplevel, and when `save-the-world` returns |
| `miser-sys:*exit-hooks*` | On normal exit or before replacing the world |

Each variable holds a list of functions of no arguments, called in list
order. For example, a save hook can close a file and an init hook reopen it.

### Stripping

Stripping reduces the size of a world or executable. Levels are cumulative.

| Level | Additional removals |
|---|---|
| 0 (default) | Unreachable objects only |
| 1 | Docstrings and source locations |
| 2 | Compiler, interactive debugger, debug information, and `MISER-EXE` |
| 3 | Internal and empty packages, unreferenced symbols, unused classes, conditions, generic functions, methods, and pretty-printer entries |
| 4 (experimental) | Currently the same as level 3 |

`save-executable` always exits. `save-the-world` requires `:exit t` when
stripping anything other than source locations, debug information, and `MISER-EXE`.

**Feature overrides.** Pass `t` to keep a feature or `nil` to remove it,
regardless of level.

| Option | Feature |
|---|---|
| `:keep-documentation` | Docstrings |
| `:keep-source-locations` | Definition source locations |
| `:keep-compiler` | Source loading, `eval`, `compile`, and `compile-file` |
| `:keep-debugger` | Interactive debugger and `MISER-DEBUG` facilities |
| `:keep-debug-info` | Debug information, including the VM's symbol table on Linux |
| `:keep-exe` | Saving worlds and executables |

**Compiler.** Tapes load without it. Some method combinations need it
to compute effective methods. If removing the compiler signals
`miser-exe:world-save-error`, use `:keep-compiler t` or invoke the
`continue` restart to save anyway.

**Name lookup at levels 3 and 4.** A string passed to `find-symbol`
doesn't keep a symbol alive. Specify what the program looks up by name:

| Example | What it keeps |
|---|---|
| `:keep-packages '("APP")` | The package `APP` and its symbols |
| `:keep-symbols '(start stop)` | The symbols `start` and `stop` |
| `:keep-functions '(size (setf size))` | A reader and its `setf` function |
| `:keep-classes '(widget)` | The class `widget` |
| `:keep-all-methods t` | All generic functions, methods, classes, and condition types |

In place of a list, `t` keeps all names of that kind.

**Build-time libraries.** At levels 3 and 4, `:drop-packages` deletes
the listed packages and their definitions.

- A trailing `*` matches a prefix, as in `"ASDF/*"`.
- Locked packages, `KEYWORD`, and `COMMON-LISP-USER` are exempt.
- Check the `:report` file for references to dropped definitions.

## Implementation subsets

**Miser Complete** (`complete`) is the normal release. **Miser MicroCL**
(`microcl`) is the smallest subset that can develop and run Lisp programs.
You can build either or specify a set of features in between. All run on
the same VM. Choosing a subset determines which definitions go into the
world; [stripping](#stripping) determines what to discard when saving it.

MicroCL keeps the reader, REPL, interactive debugger, evaluator, compiler,
and source and tape loaders. It supports closures, macros, dynamic binding,
nonlocal exits, multiple values, structures, conditions, handlers, restarts
and type reasoning. It keeps packages, collections, sequences, arrays, hash
tables, pathnames, built-in streams, ordinary printing, and
[Reduced FORMAT](#reduced-format). Numbers include bignums, ratios,
floats and complex numbers.
The [optional features](#optional-features) below are all absent in MicroCL.

From the source root, with the usual build prerequisites:

```sh
make subset SUBSET=microcl
build/miser-vm build/subsets/microcl.mir
make subset SUBSET=microcl SUBSET_FLAGS=--strip
build/miser-vm build/subsets/microcl.stripped.mir
```

On Windows:

```bat
build.bat clang-cl subset microcl
build\miser-vm.exe build\subsets\microcl.mir
build.bat clang-cl subset microcl --strip
build\miser-vm.exe build\subsets\microcl.stripped.mir
```

With the bare VM already built you can also run
`sbcl --script tools/build-world.lisp --implementation-subset microcl`.
Only the bare VM and the chosen `.mir` are needed to run it. The build
leaves the ordinary release alone.

**Stripping is opt-in.** The subset builder's `--strip` doesn't select a
numbered [stripping level](#stripping). It removes docstrings, source
locations, debug information, and `MISER-EXE`, but you can still compile
code and use the interactive debugger.

Omit `--strip` if you want to save another world, produce an executable,
or switch worlds. For example, run this in unstripped MicroCL:

```lisp
(defun main () (write-line "Hello!"))
(miser-exe:save-executable "hello" :toplevel 'main :level 3)
```

This produces a fixed application, not a smaller development Lisp.
[Level 2](#stripping) retains the tape loader without a source compiler.
Levels 3 and 4 may also remove the package identities that compiled code
needs, even with `:keep-compiler t`. Use a subset, not level 3, for a
reusable compiler.

### Custom subsets

Pass a **subset specification** instead of a preset. It contains one
property list, not executable code. For example, [worker.sexp](../tools/worker.sexp)
adds subprocesses and development tools without requiring CLOS:

```lisp
(:name "worker"
 :base :microcl
 :enable (:processes :loop :pretty-printer :development-tools :transcendentals))
```

`make subset SUBSET=tools/worker.sexp` or `build.bat clang-cl subset tools\worker.sexp`
writes `build/subsets/worker.mir`. The name must consist of lowercase ASCII
letters, digits or hyphens and must not be a preset name. `:base` defaults
to `:complete`. `:enable` adds features to the base and `:disable` removes
them. A feature cannot appear in both lists. This specification selects
Reduced FORMAT and keeps every other feature of Miser Complete:
`(:name "simple-io" :disable (:extended-format))`.

### Optional features

In a December 2026 development build, Complete took 2.916 MiB unstripped
and 1.953 MiB stripped. MicroCL took 2.273 MiB unstripped and 1.472 MiB
stripped. These are `.mir` file sizes, excluding the VM and on-demand
modules.

The table shows **savings in KiB** from disabling one feature at a time in
Complete. The savings overlap, so don't add the rows.

| Feature | Unstripped | Stripped | What disabling it removes |
|---|---:|---:|---|
| `:clos` | 462.5 | 352.2 | Classes, generic functions (including `print-object`), methods and the MOP. Structures and conditions still work. |
| `:pretty-printer` | 54.0 | 37.9 | Pretty printing, dispatch tables, logical blocks and pretty `format` directives. |
| `:development-tools` | 48.5 | 33.8 | `describe`, `inspect`, `apropos`, tracing, disassembly, `time`, `room`, `function-lambda-expression` and related introspection. |
| `:processes` | 30.3 | 18.7 | Running and managing subprocesses, not file access or program arguments. |
| `:loop` | 29.2 | 23.5 | Extended `loop`. Simple `(loop ... (return ...))` remains. |
| `:extended-format` | 26.3 | 21.4 | Directives not supported by [Reduced FORMAT](#reduced-format). |
| `:transcendentals` | 13.7 | 9.7 | Trigonometric, hyperbolic, exponential and logarithmic functions, `phase`, `cis` and noninteger powers. `sqrt` and integer `expt` remain. |

Development tools work without CLOS; in this case `describe-object` is an
ordinary function. Debugger frame inspection and stepping do not require
the development tools. You cannot select individual symbols or arbitrary
source files.

### Reduced FORMAT

In MicroCL and other subsets without `:extended-format`, `format` and
`formatter` accept `~A`, `~S`, `~C`, `~D`, `~B`, `~O`, `~X`, `~F`, `~T`,
`~%`, `~&`, `~|` and `~~`.
Widths, padding, `v` and `#` parameters, line continuations and ordinary
modifiers work. For example:

```lisp
(format nil "~A: ~4,'0X (~,2F)" "sample" 42 1.25d0)
;; => "sample: 002A (1.25)"
```

Other directives, including groups, iteration, indirection and user
directives, signal `simple-error`. `formatter` rejects them at macro
expansion; `format` rejects them when called. Pretty directives (`~W`,
`~_`, `~I`, section tabs `~:T` and `~<...~:>`) require **both**
`:extended-format` and `:pretty-printer`. You can use `pprint` with
Reduced FORMAT or use iteration in `format` without a pretty printer.

### Compatibility between subsets

**Detecting capabilities.** A language subset has `:miser-subset` instead of
`:ansi-cl` in `*features*`, and a `:miser-no-` entry for each omission, for
example `:miser-no-clos`. Use `#-miser-no-clos` to guard a class definition.
Standard symbol names are still readable; this does not imply that their
definitions are installed. Stripping can additionally record `:miser-no-documentation`,
`:miser-no-source-locations`, `:miser-no-debug-info`, `:miser-no-exe`,
`:miser-no-compiler` and `:miser-no-debugger`. A removed facility may have
an error-signaling stub, so `fboundp` is not a stripping test.

**Compiled code.** Compile libraries with the language selection that will
load them. Tapes work across equivalent selections, including stripped and
unstripped variants, regardless of the subset's name. For example, a tape
from `microcl.mir` loads in `microcl.stripped.mir`, but not in Complete.
The release's module tapes, including `asdf.tape`, are for Complete.

**On-demand modules.** Threads and Gray streams are modules, not world
switches. The subset build writes a matching `miser-thread.tape` and,
when CLOS is present, `miser-gray.tape` under `build/subsets/NAME/modules/`.
Use the world filename without `.mir` for `NAME`, including `.stripped`
if present. Put that `modules` directory next to the VM or add it to the
[module search path](#loading-libraries) before calling `require`:

```lisp
(push (merge-pathnames "build/subsets/worker/modules/") miser-ext:*module-directories*)
(require "miser-thread")
```

`run-program` loads `miser-thread` on demand when copying data between a
subprocess and a Lisp stream that isn't a file stream.

## Compatibility

### Upgrading

- **Tapes:** recompile. The Miser version, VM fingerprint and selected language features must match.
- **Worlds:** rebuild for the new VM.
- **Executables:** no action needed. Each carries its own VM.

`load` and `miser-ext:concatenate-tapes` signal `miser-ext:invalid-tape`
on a mismatch. If you cache compiled files, include the version and
`(miser-ext:abi-fingerprint)` in the cache key.

### Versions and features

`(lisp-implementation-type)` returns `"Miser"`. Both `miser --version`
and `(lisp-implementation-version)` report the build version:

- Release: `major.minor.patch`, e.g., `0.1.0`.
- Prerelease: append a label, e.g., `0.1.0-rc1`.
- Development build: `dev` or a build-specific version such as `dev+1a2b3c4`.

| Platform | Entries in `*features*` |
|---|---|
| All | `:miser`, `:common-lisp`, `:64-bit`, `:little-endian`, `:ieee-floating-point`, `:package-local-nicknames`, `:unicode` |
| Miser Complete | `:ansi-cl` (see [implementation subsets](#implementation-subsets) for subset flags) |
| Architecture | `:x86-64` or `:arm64` |
| Windows | `:win32`, `:windows` |
| Linux | `:unix`, `:linux` |
| macOS | `:unix`, `:bsd`, `:darwin` |
| BSD | `:unix`, `:bsd`, and one of `:freebsd`, `:netbsd`, `:openbsd` |
| FFI | `:miser-ffi-libraries` (dynamic library loading), `:miser-ffi-full` (arbitrary signatures, `float`, varargs, structs by value, callbacks) |

### API compatibility

Patch releases preserve the public interfaces documented here and in
Miser's docstrings. In `0.x.y`, a breaking change increments `x` and
resets `y` to zero.

| Area | What may change in any release |
|---|---|
| Stripping | Levels 3 and 4 may remove more, but explicit `:keep-` options take precedence. |
| Experimental features | Stripping level 4 and `miser-exe:define-executable-feature` |
| Diagnostics | Formats of backtraces, GC logs, and stripping reports |
| Source locations | Which definitions `miser-ext:definition-source` finds and the positions it reports |
| Environment | `MISER_GC_` variables except `MISER_GC_VERBOSE` |
| Bare VM | `miser-vm` options except `--version` and `--control-stack-size` |
