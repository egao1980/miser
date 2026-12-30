# Packed particles

[particles.lisp](particles.lisp) updates the x coordinate and sums mass
for an array of structures (AoS) and a structure of arrays (SoA). The
[manual](../docs/manual.md#packed-values) shows whole-record and field
access. Run from the root of the repository.

```sh
make release test-values
build/miser examples/particles.lisp
MISER_JIT=0 build/miser examples/particles.lisp
cc -std=c11 -O3 -ffp-contract=off tests/bench/particles.c -o build/particles-c
build/particles-c
```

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
| Miser AoS, VM kernels | 0.510 | 0.572 |
| Miser SoA, VM kernels | 0.087 | 0.569 |
| Miser AoS, JIT off | 0.529 | 0.559 |
| Miser SoA, JIT off | 0.102 | 0.565 |
| Miser specialized vectors, Lisp loop | 7.662 | 5.113 |
| Miser DEFSTRUCT, Lisp loop | 6.181 | 4.440 |
| C AoS | 0.402 | 0.488 |
| C SoA | 0.074 | 0.490 |

The VM update processed four single floats per ARM vector instruction
on this build. Both VM operations check for exceptional arithmetic.
The C comparison uses finite inputs without Lisp trap handling.
The timing harness reported 56 bytes per timed region for both sizes.
Whole-record AREF materializes a snapshot and can allocate. The VM
kernel timings do not apply to a LOOP that reads those snapshots.
The release executable grew from 4,252,178 to 4,285,362 bytes versus
the fork's cl-stack commit b4d2ae8 on this machine.

### Repeated SoA updates

The longer test runs 1,024 passes over 131,072 particles after 32 warm-up
passes. It checks every final position. Both columns below report ns per
particle per logical step. The second groups 32 steps per call. The C
version keeps a tile of 32 particles local for all 32 additions.

| Implementation | Single pass | 32 steps |
| --- | ---: | ---: |
| Miser | 0.08693 | 0.01322 |
| Miser, JIT off | 0.10201 | 0.02121 |
| C, -O3 | 0.08068 | 0.01621 |

Single passes took 7.7% longer than C in the longer test. With
`:steps 32`, Miser delivered 1.23× the throughput of tiled C and 6.1×
that of single-pass C. This workload starts at zero with a constant
velocity of 2. It often lets Miser predict the exact rounded result
from two additions on a grid of equally spaced floats. C performs all
32 additions. When a block crosses an exponent boundary Miser falls
back to individual additions. Expect different results for changing
velocities, mixed exponents within a trajectory or intervening work.

The earlier SoA kernel (a014a80) took 0.161 ns per particle in the short
test. Isolating the kernel showed that block size and alignment mattered.
Fixed 16-float blocks, peeling two leading floats for misaligned payloads
and checking the final sum for nonfinite values brought the short test to
0.087 ns. The heap layout is unchanged. Rebuild worlds and compiled tapes
for the new VM primitive.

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
