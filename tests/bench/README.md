# Application benchmarks

Run from the repository root on Linux with Python 3.9+, Git and GNU Make:

```sh
python3 tests/bench/run.py --runs 1 log fft       # two workloads on Miser
python3 tests/bench/run.py --lisp sbcl --lisp ccl maxima
python3 tests/bench/run.py --lisp all             # full comparison
```

The [runner](run.py) builds Miser from `HEAD`, not local edits, using
SBCL, a C11 compiler, the libffi development files and `tar`. It finds
`sbcl`, `ccl` (or `lx86cl64`), `clisp` and `ecl` on `PATH`. ECL needs
its C toolchain. The first run fetches [pinned sources](deps) into
`build/bench/`.

Each [workload](benchmarks) runs three times in fresh processes.
`build/bench/results.tsv` reports medians. A failed or unsupported workload
leaves its measurements blank; the runner continues and exits nonzero.
See `build/bench/LISP-NAME.log` for details.

To compare with Miser 0.0.1 or 0.1.0, copy this `tests/bench/` directory
into a fresh checkout of that release. Use `deps/maxima/miser.patch`
from `v0.1.0` there: those readers don't recognize `#\Vt`. For 0.0.1
also use `deps/trivial-gray-streams/miser.patch` from `cc64877`: Gray
streams were built in, not a module. Run the same command in both checkouts.

## Measurements

- **Time** includes the workload and result checks. Only `idle` measures
  startup, through the REPL's first response. Setup, execution and the
  return to idle each have a 300-second limit (`--timeout`).
- **Memory** covers the Lisp process, including application loading.
  Peak RSS is the largest of Linux's `VmHWM` and the two `smaps_rollup`
  readings: before two full heap collections and one second afterward, at
  idle.
- **Compilation** of ASDF and the drivers is untimed. `compile-coalton`
  starts with an empty cache. `load-coalton` reuses the last build or
  prepares one if run alone. If the build times out, the load is blocked.

## Chart

```sh
python3 tests/bench/chart.py                             # build/bench/results.tsv
python3 tests/bench/chart.py tests/bench/comparison.tsv  # saved results
```

The [generator](chart.py) writes an SVG beside the TSV. It needs a row
for each Lisp and workload, with the same timeout and sample count.
The [saved results](comparison.tsv) include the versions and platform
used for the [published chart](comparison.svg).

## JIT microbenchmarks

To compare the [JIT](../../docs/manual.md#just-in-time-compilation) with
the interpreter, run the [microbenchmarks](../../tools/benchmark.lisp)
twice with the same JIT-enabled executable from the repository root:

```sh
MISER_JIT=1 build/miser tools/benchmark.lisp
MISER_JIT=0 build/miser tools/benchmark.lisp
```

In the Windows Command Prompt, use `set MISER_JIT=1` or `set MISER_JIT=0`
before running `build\miser.exe tools\benchmark.lisp`.

## Executable sizes

```sh
python3 tests/bench/sizes.py --lisp all           # every program
python3 tests/bench/sizes.py --lisp sbcl hello grep
python3 tests/bench/sizes.py --reuse --lisp all   # reuse existing binaries
```

The [size runner](sizes.py) builds each [program](programs) as a
standalone executable, runs it on a small input and checks the result.
`--reuse` keeps existing size-runner executables and builds only missing ones.
If an executable exists but its smoke check cannot run, the result keeps its
size and marks its launch time unavailable; the corresponding
`build/bench/sizes-IMPLEMENTATION-PROGRAM-VARIANT.log` records why.
It needs the same tools as the benchmarks and reports bytes in
`build/bench/sizes.tsv`; the executables are in `build/bench/sizes/`.
`lisp` measures the implementation itself, including any core image it needs.
The ECL compiler row adds the configured C compiler as a separate dependency
(the driver and `cc1` for the recorded GCC 15.2 build, not the assembler,
linker, or development files).
The smoke test runs once and is untimed. The runner then times seven warm
runs, launch to exit, of an invocation that reaches the program's own entry
point, prints one line and exits without doing any work: `--version` for
Maxima and Mallet, and no arguments for the others (`hello` prints its
greeting; the rest print a usage line). The median is the launch time.
For a relocated ECL installation, set `ECLDIR` to the matching runtime
directory containing `help.doc` (with a trailing slash), and ensure the
dynamic linker can find the matching `libecl`.
ECL links its own bundled ASDF 3.1.8 into executables, whose
`UIOP:DEFINE-PACKAGE` doesn't accept `:local-nicknames`; the ECL patches for
`trivial-glob` and Mallet spell those package names out instead.

Regenerate the chart from the saved results with:

```sh
python3 tests/bench/sizes_chart.py tests/bench/sizes.tsv
```

The [chart generator](sizes_chart.py) writes `sizes.svg` beside the TSV. It
sorts each program's successful builds by total footprint, followed by gray
bars for failed builds, and labels them with the binary size and launch time.
Launch times of 100 ms or more are orange with a caution sign. Pale bar ends
show the C compiler for ECL itself, `libecl` for ECL applications, and
dynamically linked `libzstd` for compressed SBCL cores. Uncompressed SBCL
builds don't count `libzstd`: SBCL can be built without compression support.
Sizes do not include support data such as ECL's `help.doc`.

| Program | What it is |
|---|---|
| `hello` | Prints "Hello, world!" without loading ASDF. |
| `grep` | Prints the lines of standard input that match a CL-PPCRE regex. |
| `sha256sum` | Prints the SHA-256 digests of files with Ironclad. |
| `maxima` | Maxima's own command-line interface. |
| `mallet` | Mallet's own command-line linter. |
| `coalton` | Translates a Coalton source file to Common Lisp. |

The programs that use libraries load them with ASDF, and save with
`uiop:dump-image`; ECL links them with ASDF's `program-op`. Miser also
saves each program at stripping level 3, with the `:keep-` options that
program needs, and SBCL with core compression. The
[saved results](sizes.tsv) are the ones in the top-level README.
