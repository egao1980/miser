@comment This is the README.md of a release zip, which tools/release.sh makes
@comment for each platform: it replaces @VERSION@ (the version that miser
@comment reports, such as 0.1.0), @SYSTEM@, @MISER@, @EXE@
@comment (.exe on Windows), @RUN@ (the command that runs miser), @VM@ and
@comment @WORLD@ (the bare VM and the world, as a command names them), and
@comment @VMFILE@ (the bare VM, as Lisp names it), and keeps the lines between
@comment "@if NAME" and "@end" only on the system NAME (linux, macos, or
@comment windows) or for the C runtime NAME (glibc, musl, static-crt or
@comment ucrt). These lines are dropped.
# Miser @VERSION@ for @SYSTEM@

Miser is an economical 64-bit implementation of ANSI Common Lisp. Its
compiler, standard library, and runtime need nothing beyond the operating
system's C library, and compile Lisp programs to a compact, portable bytecode
that a small virtual machine runs. Miser is distributed under the MIT
license, comes with no warranty, and lives at
<https://github.com/coalton-lang/miser>, with its manual and issues.

## What's here

| File | What it is |
|---|---|
| `@MISER@` | Miser: the REPL, the compiler, and the runtime, with its world inside. It is the only file you need. |
| `modules/asdf.tape` | ASDF 3.3.7, ported to Miser and compiled. |
| `modules/miser-*.tape`, `modules/miser-*.asd` | Miser's on-demand extensions and their ASDF system definitions. |
| `@VMFILE@` | The bare virtual machine, which runs the world that its command line names. |
| `toolkit/cl.mir` | The world inside `@MISER@`, as a file of its own. |
| `NOTICES` | Copyright notices and license terms for Miser and its dependencies. |

## Running Miser

@if windows
Unpack the zip, open a terminal in the `miser` folder, and run `miser`:
@end
@if linux
Unpack the zip and run `miser` from the `miser` directory, or put that
directory on your `PATH`:
@end
@if macos
Unpack the zip and run `miser` from the `miser` directory, or put that
directory on your `PATH`:
@end

```
@RUN@                    # the REPL; (miser-sys:exit) leaves it
@RUN@ hello.lisp a b     # run a program with arguments a and b, and exit
@RUN@ -i hello.lisp      # load a program, then run the REPL
@RUN@ --help             # the options
```

A program finds its arguments with `(miser-sys:program-arguments)`. The file
can be Lisp source, a compiled tape, or a saved world.

The VM normally compiles hot bytecode to native code. Set `MISER_JIT=0`
before starting Miser to use the interpreter, or use `miser-jit:disable-jit`
and `miser-jit:enable-jit` at run time.

`miser-exe:save-executable` bundles the program with the running VM.
Include `NOTICES` when redistributing Miser, the VM, or a saved executable,
even if you disable the JIT at run time.
Build on the target platform. This example strips unused code at level 3:

```lisp
(defun main () (write-line "Hello, world!"))
(miser-exe:save-executable "hello@EXE@" :toplevel 'main :level 3)
```

@if linux
## glibc or musl

There are two zips for each processor. This one's programs, `miser`, the
bare VM, and the executables that it saves, are
@end
@if glibc
linked against glibc 2.17, so they run on any distribution with glibc 2.17
or later, which is nearly all but Alpine. They are a little faster than the
static ones, and can load shared libraries. Take the `-musl` zip to run on
Alpine or another distribution without glibc.
@end
@if musl
linked statically against musl, so they need no C library of the system's
and run on any Linux distribution, Alpine included. They cannot load shared
libraries, and are a little slower than those of the `-glibc` zip,
which needs glibc 2.17 or later.
@end
@if linux

@end
@if windows
## Windows C runtime

@end
@if static-crt
This zip links the C runtime statically. Use it if you don't want to
depend on the system Universal CRT. The smaller `-ucrt` zip uses the
runtime supplied by Windows.
@end
@if ucrt
This smaller zip uses the Universal C Runtime supplied with Windows 10
and later and Windows Server 2016 and later. If the system UCRT is
unavailable, use the `-static` zip, which links it statically.
@end
@if windows

The choice applies to `miser.exe`, the bare VM, and every executable you
save. Neither zip requires a separate Visual C++ Redistributable installation.

@end
## Modules

Keep `modules/` next to `@MISER@` if you move it. Load ASDF once;
it finds the shipped extension systems automatically:

```lisp
(require "asdf")
(asdf:load-system "miser-socket")
(asdf:load-system "my-system")
```

The extension systems are `miser-gray`, `miser-thread`, `miser-fiber`,
`miser-concurrency`, `miser-ffi`, `miser-socket`, `miser-term`, `miser-prof`,
and `miser-deflate`. Name them in `:depends-on` in your own system definitions.
Loading `miser-concurrency`, `miser-fiber`, or `miser-prof` also loads
`miser-thread`. Without ASDF, you can still load an extension with `require`.

## The toolkit

`@VM@ @WORLD@` runs the same world as `@MISER@` and takes the same
options. To run a world saved with `(miser-exe:save-the-world "app")`,
use `@VM@ app.mir`.

The bare VM has no `modules/` directory next to it. To load a module from
the `miser` directory, use `(load "modules/asdf.tape")` (or
`miser-gray.tape`, `miser-thread.tape`, `miser-ffi.tape`,
`miser-socket.tape`, `miser-term.tape`, `miser-deflate.tape`). Load
`modules/miser-thread.tape` before `modules/miser-concurrency.tape`,
`modules/miser-fiber.tape`, or `modules/miser-prof.tape`.
@if macos

## Running an unsigned download

These programs are signed ad hoc, not by a registered developer, so macOS
refuses to run them when a web browser downloaded the zip. Remove the
quarantine from the unpacked directory first:

```
xattr -dr com.apple.quarantine miser
```

Executables that Miser saves are signed ad hoc too; `codesign` can sign them
with your own identity.
@end
@if windows

## Running an unsigned download

These programs are not signed. Before unpacking the zip, unblock it, so that
Windows doesn't warn about every program in it: open its Properties and check
Unblock, or in PowerShell run `Unblock-File` on it. If SmartScreen still says
"Windows protected your PC", choose More info, then Run anyway. Smart App
Control, if it is on, blocks unsigned programs altogether.
@end
