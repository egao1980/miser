# Packed particles

[particles.lisp](particles.lisp) updates the x coordinate and sums mass
for an array of structures (AoS) and a structure of arrays (SoA). The
[manual](../docs/manual.md#packed-values) shows whole-record and field
access. Run from the root of the repository.

```sh
make release test-values
build/miser examples/particles.lisp
MISER_JIT=0 build/miser examples/particles.lisp
cc -std=c11 -O3 -ffp-contract=off -DPARTICLE_THREADS -pthread tests/bench/particles.c -o build/particles-c
build/particles-c
```

Omit `-DPARTICLE_THREADS -pthread` for a serial C build.
The update is `x += 0.5 * vx`. Each program runs one warm-up pass and
then 128 passes over 4,096 particles or 32 passes over 131,072. The
particle payload is 128 KiB or 4 MiB. The SoA update touches just two
columns, 32 KiB or 1 MiB. The scan adds mass in index order. Both
programs check the sums of x and mass outside the timed regions.
The Lisp DEFSTRUCT comparison stores only the three fields used.
The C SoA version also allocates only the three active columns.

## Preliminary measurements

Median nanoseconds per particle over nine runs on an Apple M4 with
Apple Clang 21.0.0. Miser used the default release build (-O2).
[Captured output](demo-output.txt) shows one run including allocation
counts and scalar field access. Short runs are sensitive to clock speed.

| 131,072 particles | Update | Ordered mass sum |
| --- | ---: | ---: |
| Miser AoS, VM kernels | 0.511 | 0.580 |
| Miser SoA, VM kernels | 0.085 | 0.559 |
| Miser AoS, JIT off | 0.535 | 0.591 |
| Miser SoA, JIT off | 0.095 | 0.562 |
| Miser specialized vectors, Lisp loop | 7.700 | 5.197 |
| Miser DEFSTRUCT, Lisp loop | 6.226 | 4.463 |
| C AoS | 0.408 | 0.491 |
| C SoA | 0.077 | 0.493 |

`value-axpy!` explicitly selects a VM operation. Clang vectorized the
portable C loop into four-wide ARM multiplies and adds. An isolated
16-float loop took 0.0807 ns per update with auto-vectorization, 0.0809
with explicit NEON and 0.242 with both loop and SLP vectorization disabled.
The VM checks for nonfinite results before each store block. The C
reference assumes finite inputs. These kernel timings apply to field
updates. A Lisp LOOP reading whole records with AREF creates snapshots.

### Longer SoA runs

The longer tests measure 1,024 passes after 32 warm-up passes. Each
program runs nine times, rotating the order of C, Miser and Miser with
the JIT off. Entries are median ns per particle per logical step.
All tests use 131,072 particles. The moving window updates 131,069.

| Update | Miser | JIT off | C -O3 |
| --- | ---: | ---: | ---: |
| Constant velocity, single pass | 0.08574 | 0.09488 | 0.08151 |
| Varying velocity, single pass | 0.08588 | 0.09574 | 0.08169 |
| Varying velocity, moving window | 0.08610 | 0.09655 | 0.10034 |
| Constant velocity, two threads | 0.05347 | 0.05996 | 0.04289 |
| Varying velocity, two threads | 0.05154 | 0.06026 | 0.04356 |
| Constant velocity, 32 steps | 0.01315 | 0.02035 | 0.01665 |
| Varying velocity, 32 steps | 0.03236 | 0.04002 | 0.01708 |

The varying case models a wind change every 32 passes. Positions span
about ±258 and horizontal velocities span about ±8, with 0.375 added
under the second wind condition. The two velocity samples occupy the
x and y velocity columns. Single, batched and threaded runs check every
final position against the single-pass result. The moving window cycles
through starting indices 0, 1, 2 and 3. All 27 CPU runs agreed on the
checksums for all three inputs.

- Full-column single passes took about 5% longer than C. For the moving
  window, Miser aligned its stores after a short scalar prefix and took
  14% less time than plain C. Adding the same alignment step to C brought
  C down to **0.08156** ns, ahead of Miser.
- The threaded examples split the column in half with a barrier after
  every pass. Thread creation and joining are outside the timed region.
  Miser uses `:start` and `:end` with one existing thread and one worker.
  The VM never starts threads on behalf of an update.
- The C batch holds 32 particles locally for 32 additions. Miser can
  predict the exact final result from two additions when the spacing
  between floats stays constant. The uniform input favors this check.
  Varying trajectories frequently cross exponent boundaries, forcing
  the VM to perform individual additions.

### Optional Metal probe on macOS

```sh
cc -O3 -ffp-contract=off -fobjc-arc -framework Foundation -framework Metal tests/bench/particles-metal.m -o build/particles-metal
build/particles-metal
```

This standalone probe uses preallocated shared buffers outside Miser.
It dispatches a separate kernel for every varying-velocity pass and
compares each final position with a CPU reference. One M4 run measured
263 µs per pass waiting after every dispatch, 17.1 µs waiting every 32,
and 7.3 µs waiting once after 1,024 dispatches. Wall time includes command
encoding, submission and completion. It excludes buffer initialization,
shader compilation and any transfer from Lisp. The last result measures
queued throughput. A synchronous Miser CPU pass took about 11.3 µs.

## Layout references

- [Unity Entities](https://docs.unity.cn/Packages/com.unity.entities%401.0/manual/concepts-archetypes.html)
  keeps related component arrays dense. [Cabana](https://kokkos.org/kokkos-core-wiki/usecases/SoA-and-AoSoA-with-Cabana.html)
  also groups columns into fixed-size blocks. Here, the batch size bounds
  time between safepoints and does not dictate the stored layout.
- [ISPC](https://ispc.github.io/perfguide.html) describes the cost of
  gathers and scatters. The contiguous kernel gives the C compiler
  adjacent loads and stores. [LLVM](https://llvm.org/docs/Vectorizers.html)
  explains the ordering constraint on floating-point reductions.
- [CUDA memory access](https://docs.nvidia.com/cuda/archive/13.1.1/cuda-programming-guide/02-basics/writing-cuda-kernels.html)
  favors neighboring threads reading neighboring elements. A SoA column
  has that layout. A shader reading packed records must also satisfy its
  [alignment rules](https://docs.vulkan.org/guide/latest/shader_memory_layout.html).
  This example runs on the CPU.
