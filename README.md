# Miser

<a href="https://discord.gg/cPb6Bc4xAH">
  <img alt="Discord" src="https://img.shields.io/discord/888196168067199046?logo=discord" />
</a>

Miser is an economical implementation of the full ANSI Common Lisp standard. The compiler,
standard library, and runtime need nothing beyond the operating system's standard C library, and occupy
just a few MB of disk and memory.

Except for a bytecode virtual machine written in ISO C11, Miser is written in Common Lisp. It compiles
Lisp programs to a compact, portable bytecode. Miser is suited for applications that benefit from
compact disk or memory usage, portability, or non-executable memory.

Miser is distributed under the MIT license. It is built with AI assistance, and comes
with no warranty.

## How it compares

Executable sizes and launch times:

![Standalone executable sizes and launch times, ranked smallest to largest for each program](tests/bench/sizes.svg)

The [application benchmarks](tests/bench) use Miser `2b5eab8` on Linux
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

With no arguments, `miser` runs
the REPL. `FILE` is a Lisp source file, a tape, or a world, which Miser runs
with the `ARGUMENT`s and exits. A script can start with `#!/usr/bin/env miser`.

| Option | Meaning |
|---|---|
| `-e FORM`, `--eval FORM` | Evaluate `FORM`. |
| `-l FILE`, `--load FILE` | Load `FILE`. |
| `-i`, `--interactive` | Run the REPL after the other options and `FILE`. |
| `-h`, `--help`, `--version` | Print usage or the version and exit. |
| `--` | End the options. |

`-e` and `-l` run in order, before `FILE`. A session that runs the REPL loads
the file that `MISER_PRELOAD` names first, and has the debugger; otherwise an
unhandled error prints a backtrace and exits with status `1`. See
[Running Miser](docs/manual.md#running-miser) for details.

`(miser-exe:save-the-world "app")` saves the running world as `app.mir`,
which `miser app.mir` starts, and the program goes on; with `:exit t`, it
exits.

`miser-exe:save-executable` makes a standalone program, stripped of
what it doesn't need at a level from 0 (nothing stripped) to 4 (maximally stripped):

```lisp
(defun main () (write-line "Hello, world!"))
(miser-exe:save-executable "hello" :toplevel 'main :level 3)
```

Built executables can be signed with `signtool` on Windows or `codesign` on
macOS. On Linux you can use `strip`.

## Beyond ANSI

[docs/manual.md](docs/manual.md) describes the extensions, making programs,
and performance.

- `MISER-EXE`: saving worlds and executables with stripping/tree-shaking;
  save hooks.
- `MISER-EXT`: package locks and package-local
  nicknames; weak pointers, weak vectors, and weak hash tables; finalizers;
  user-defined hash table tests; IEEE float bits,
  infinities, and traps; debugger hooks and backtraces;
  module providers for `require`.
- `MISER-SYS`: the command line and program arguments, environment variables,
  the current directory and native file names, running programs, exiting,
  startup and exit hooks, and interrupts.
- `MISER-DEBUG`: [stack inspection, evaluation in a frame, stepping, and
  breakpoints](docs/manual.md#debugging).
- `MISER-JIT`: [native execution controls and diagnostics](docs/manual.md#just-in-time-compilation).
- `MISER-THREAD`: threads, mutexes, condition variables, semaphores, timeouts,
  atomics, and interrupt control.
- `MISER-FIBER`: fibers, cooperatively scheduled stacks that a thread switches between.
- `MISER-MOP`: the metaobject protocol.
- `MISER-GRAY`: Gray streams.
- `MISER-SOCKET`: [TCP and UDP sockets](docs/manual.md#sockets) and DNS.
- `MISER-DEFLATE`: [DEFLATE, zlib, and gzip compression](docs/manual.md#compression).
- `MISER-PROF`: [statistical profiling](docs/manual.md#statistical-profiling).
- `MISER-FFI`: foreign pointers, memory, shared libraries, calls, structs by value, and callbacks.
- ASDF, and the libraries in `tools/libraries.lisp`.

## Building

### Conventional 64-bit builds

Miser needs a host Lisp compiler (SBCL, CCL, and Miser itself tested)
 to bootstrap, and a C11 compiler.

```sh
make release                   # build/miser, which holds build/miser.mir
build/miser
```

On Windows, with Visual Studio (with `clang-cl` or `msvc`):

```bat
build.bat clang-cl release
build\miser.exe
```

Windows builds default to `static`. For the system UCRT, use
`build.bat msvc ucrt release` or `build.bat clang-cl ucrt release`.
Executables saved by Miser inherit the running VM's linkage.

`build/miser` is the only file required. To use the [optional modules](docs/manual.md#extensions),
keep the `build/modules` directory next to it. The build also produces the
bare VM, `build/miser-vm`, for running a world directly:

```
miser-vm [--control-stack-size MEGABYTES] WORLD [ARGUMENT...]
```

`miser` is self-contained, so neither the modules nor `miser-vm` are strictly
required.

### Implementation subsets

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

### Just-in-time compilation

On x64 and ARM64, Miser includes a just-in-time (JIT) compiler by default.
It can substantially speed up Lisp programs while adding about 128 KiB to
the executable on x64 Linux. For smaller executables on systems that don't
need or can't have a JIT, you can disable it at build time.

To build the JIT, Miser downloads and verifies a pinned
[SLJIT](https://github.com/zherczeg/sljit) source archive and links it
directly into the VM. For an offline build, set `SLJIT_DIR` to a checkout
containing `sljit_src/`.

To omit SLJIT altogether, use `make JIT=0 release`, or `set JIT=0`
before `build.bat` on Windows. Other architectures, 32-bit builds and
WebAssembly use the interpreter automatically.

### 32-bit builds

Miser supports 32-bit builds without changing any data layouts or
the portability of world files.

> [!IMPORTANT]
> 32-bit builds are **experimental**. The VM uses 32-bit native pointers,
> but Lisp words remain 64 bits wide and object layouts are unchanged.
> The 32-bit and 64-bit VMs from the same release can load each other's
> worlds and tapes.

Builds require a little-endian target.

For example, on x86-64 Linux with GCC multilib and 32-bit libffi installed,
run this from the repository root with an empty `build/` directory:

```sh
make CFLAGS="-O2 -m32 -msse2 -mfpmath=sse" release
build/miser -e '(print (machine-type))'
```

Pass `FFI=0` to build without libffi. When cross-compiling, build just
`build/miser-vm` with the target compiler and copy `build/miser.mir` from
a native `make release-world` of the same sources.

### WebAssembly

Miser can be built with `wasm32` or `wasm64`.

To run the bare VM under Node.js, build the world natively and the VM
with Emscripten (tested with Emscripten 4.0.20 and Node.js 26):

```sh
make release-world
make wasm
node build/miser.js build/miser.mir -e '(print (+ 20 22))'
```

`make wasm` builds wasm32 by default. For wasm64, use
`make wasm LDFLAGS=-sMEMORY64=1` and pass `--control-stack-size 16` before
the world name. WebAssembly allocates the entire stack reservation up
front and cannot return individual pages to the host. Both builds are
single-threaded and use Node's filesystem directly, not a browser's.

For a page, `make wasm-worker` builds `build/miser-worker.js` and
`build/miser-worker.wasm`, a wasm32 module for a web worker that keeps a
world loaded and calls its functions. See
[Running in a web worker](docs/manual.md#running-in-a-web-worker).
`make test-wasm-worker` tests it under Node.js. `make wasm-worker-threads`
and `make test-wasm-worker-threads` do the same with threads, for a page that
is [cross-origin isolated](docs/manual.md#threads-in-a-web-worker).

## Testing

`make test` runs the C VM tests, including native loops, calls and exits
when the JIT is built. `make JIT=0 test` tests the interpreter-only build.
With SBCL installed, `make test-lisp`
runs the Lisp tests, `make test-examples` runs the example scripts,
`make test-xc` the cross-compiler tests, and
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
