# Miser

<a href="https://discord.gg/cPb6Bc4xAH">
  <img alt="Discord" src="https://img.shields.io/discord/888196168067199046?logo=discord" />
</a>

Miser is an economical 64-bit implementation of the full ANSI Common Lisp standard. The compiler,
standard library, and runtime need nothing beyond the operating system's standard C library, and occupy
about 3 MB of disk and 3 MB of memory.

Except for a small bytecode virtual machine written in ISO C11, Miser is written in Common Lisp. It
is self-hosting, and can be bootstrapped with major open-source Lisp compilers. Miser compiles
Lisp programs to a compact, portable bytecode. Miser is suited for applications that benefit from
compact disk or memory usage, portability, or non-executable memory.

Miser is distributed under the MIT license. It is built with AI assistance, and comes
with no warranty.

## How it compares

Release builds on Linux x86-64, December 2026: Miser 0.1.0, SBCL 2.6.11,
Clozure CL 1.14, CLISP 2.49.95, and ECL 24.5.10.

|                                          | Miser  | SBCL    | CCL     | CLISP  | ECL             |
|------------------------------------------|-------:|--------:|--------:|-------:|----------------:|
| Size on disk (executable + image)        | 3.1 MB | 36.4 MB | 26.0 MB | 6.4 MB | 4.0 MB + shared libraries |
| "Hello, world" executable                | 3.1 MB (1.1 MB stripped) | 36.5 MB (12.0 MB compressed) | 26.0 MB | 6.4 MB | 0.05 MB + 4.0 MB libecl |
| [Idle REPL (RSS)](tools/measure-rss.sh)  | 3.4 MB | 16.0 MB | 16.8 MB | 9.4 MB | 12.7 MB        |
| After [warm-up](tools/warm-repl.lisp)    | 3.9 MB | 30.3 MB | 25.1 MB | 9.8 MB | 12.8 MB        |
| Compiling Alexandria                     | 0.23 s | 0.32 s  | 0.22 s  | 0.23 s | 6.8 s (via C)   |
| Compiling CL-PPCRE                       | 0.53 s | 0.78 s  | 0.40 s  | 0.51 s | 9.5 s (via C)   |

Disk sizes exclude shared system libraries; RSS includes their resident
pages. "Stripped" means [level 3](docs/manual.md#stripping). Miser's static
`-musl` build is 3.2 MB including libc, idles in 1.3 MB, and produces a
1.2 MB stripped "hello, world".

The [application benchmarks](tests/bench) use Miser `b6153b4` on Linux
x86-64 under WSL2. The [results](tests/bench/comparison.tsv) are medians
of three runs. Bold numbers mark the lowest values.

![Elapsed time, peak RSS and idle RSS for eleven workloads across five Common Lisps](tests/bench/comparison.svg)

## Getting Miser

Download the zip for your system from the
[releases](https://github.com/coalton-lang/miser/releases), unpack it, and put
its `miser` directory on your `PATH`. Each zip's `README.md` says how to run
an unsigned download on macOS and Windows. Choose `x64` or `arm64` for
your processor. On Linux, the `-glibc` zips need glibc 2.17 or later;
the `-musl` zips are static and run on any distribution.
On Windows, the `-static` zips link the C runtime statically.
The smaller `-ucrt` zips use the Universal CRT supplied with Windows 10 and
later and Windows Server 2016 and later. Neither Windows variant needs a
separate Visual C++ Redistributable. To build from source, see [Building](#building).

## Using Miser

```
miser [OPTION...] [FILE [ARGUMENT...]]
```

`miser` is one file, which holds its own world. With no arguments, it runs
the REPL. FILE is a Lisp source file, a tape, or a world, which Miser runs
with the ARGUMENTs and exits; a script can start with `#!/usr/bin/env miser`.

| Option | Meaning |
|---|---|
| `-e FORM`, `--eval FORM` | Evaluate FORM. |
| `-l FILE`, `--load FILE` | Load FILE. |
| `-i`, `--interactive` | Run the REPL after the other options and FILE. |
| `-h`, `--help`, `--version` | Print usage or the version and exit. |
| `--` | End the options. |

`-e` and `-l` run in order, before FILE. A session that runs the REPL loads
the file that `MISER_PRELOAD` names first, and has the debugger; otherwise an
unhandled error prints a backtrace and exits with status 1. See
[Running Miser](docs/manual.md#running-miser) for details.

`(miser-exe:save-the-world "app")` saves the running world as `app.mir`,
which `miser app.mir` starts, and the program goes on; with `:exit t`, it
exits. `miser-exe:save-executable` makes a standalone program, stripped of
what it doesn't need at a level from 0 to 4:

```lisp
(defun main () (write-line "Hello, world!"))
(miser-exe:save-executable "hello" :toplevel 'main :level 3)
```

The executable includes a copy of the running VM. Build it on the target
platform. You can sign it with `signtool` on Windows or `codesign` on
macOS, where Miser signs it ad hoc. On Linux you can use `strip`.

## Beyond ANSI

[docs/manual.md](docs/manual.md) describes the extensions, making programs,
and performance.

- `MISER-EXE`: saving worlds and executables, stripped of what a program doesn't need;
  save hooks.
- `MISER-EXT`: package locks and package-local
  nicknames; weak pointers, weak vectors, and weak hash tables; finalizers;
  user-defined hash table tests; IEEE float bits,
  infinities, and traps; debugger hooks and backtraces;
  module providers for `require`.
- `MISER-DEBUG`: [stack inspection, evaluation in a frame, stepping, and
  breakpoints](docs/manual.md#debugging).
- `MISER-THREAD`: threads, mutexes, condition variables, semaphores, timeouts,
  atomics, and interrupt control.
- `MISER-MOP`: the metaobject protocol.
- `MISER-GRAY`: Gray streams.
- `MISER-SOCKET`: [TCP and UDP sockets](docs/manual.md#sockets) and DNS.
- `MISER-DEFLATE`: [DEFLATE, zlib, and gzip compression](docs/manual.md#compression) in Common Lisp.
- `MISER-PROF`: [statistical profiling](docs/manual.md#statistical-profiling).
- `MISER-FFI`: foreign pointers, memory, shared libraries, calls, structs by value, and callbacks.
- `MISER-SYS`: the command line and program arguments, environment variables,
  the current directory and native file names, running programs, exiting,
  startup and exit hooks, and interrupts.
- ASDF, and the libraries in `tools/libraries.lisp`.

## Building

Miser needs SBCL (or Clozure CL) to bootstrap and a C11 compiler.

```sh
make release                   # build/miser, which holds build/miser.mir
build/miser
```

On Windows, with Visual Studio:

```bat
build.bat clang-cl release   &rem or msvc
build\miser.exe
```

Windows builds default to `static`. For the system UCRT, use
`build.bat msvc ucrt release` or `build.bat clang-cl ucrt release`.
Both choices write the same output paths. Executables saved by Miser
inherit the running VM's linkage; `.mir` files work with either VM.

`build/miser` is the only file required. To use the [optional modules](docs/manual.md#extensions),
keep the `build/modules` directory next to it. The build also produces the
bare VM, `build/miser-vm`, for running a world directly:
`miser-vm [--control-stack-size MEGABYTES] WORLD [ARGUMENT...]`.

The normal release is **Miser Complete**. For **Miser MicroCL**, the
smallest [implementation subset](docs/manual.md#implementation-subsets)
with a REPL and source compiler, run `make subset SUBSET=microcl`
(Windows: `build.bat clang-cl subset microcl`). Run the result with
`build/miser-vm build/subsets/microcl.mir`. You can also choose the
features you need and strip either implementation independently.

A build reports the version `dev` unless the environment variable
`MISER_VERSION` gives it one, as in `make MISER_VERSION=0.1.0 release` or
`set MISER_VERSION=0.1.0` before `build.bat`; the VM and the world must be
built with the same one.

### Testing

`make test` runs the C VM tests. With SBCL installed, `make test-lisp`
runs the Lisp tests, `make test-xc` the cross-compiler tests, and
`make test-subsets` the subset builds and delivery checks.
`make self-host` checks that Miser rebuilds itself byte for byte.

On Windows, run the VM, Lisp, cross-compiler, and subset tests with:

```bat
build.bat clang-cl test
sbcl --script tests\lisp\build.lisp
build\miser-vm.exe --control-stack-size 16 build\test.mir
sbcl --script tests\xc\run.lisp
sbcl --script tests\subsets\run.lisp
```

Run the [ANSI conformance suite](docs/ansi.md) with `make ansi-test` or
`build.bat clang-cl ansi-test` on Windows.

### WebAssembly

To run the bare VM under Node.js with WebAssembly memory64 (tested with
Emscripten 4.0.20 and Node.js 26), build the world natively first. Miser
requires 64-bit pointers, so Emscripten's default wasm32 target won't work.

```sh
make release-world
emcc -O2 -std=c11 -DMISER_NO_FFI -sMEMORY64=1 -sALLOW_MEMORY_GROWTH \
    -sSTACK_SIZE=2MB -sNODERAWFS src/vm/*.c -o build/miser.js
node build/miser.js --control-stack-size 16 build/miser.mir -e '(print (+ 20 22))'
```

This single-threaded build uses Node's filesystem directly. The smaller
Lisp stack matters because WebAssembly allocates the entire reservation
up front and cannot return individual pages to the host.