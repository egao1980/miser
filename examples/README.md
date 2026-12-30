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

## Measurements

Median nanoseconds per particle over five runs on an Apple M4 with
Apple Clang 21.0.0. Miser used the default release build (-O2).
[Captured output](demo-output.txt) shows one run including allocation
counts and scalar field access. Short runs are sensitive to clock speed.

| 131,072 particles | Update | Ordered mass sum |
| --- | ---: | ---: |
| Miser AoS, VM kernels | 0.560 | 0.591 |
| Miser SoA, VM kernels | 0.161 | 0.619 |
| Miser AoS, JIT off | 0.584 | 0.599 |
| Miser SoA, JIT off | 0.171 | 0.588 |
| Miser specialized vectors, Lisp loop | 7.556 | 5.137 |
| Miser DEFSTRUCT, Lisp loop | 6.187 | 4.446 |
| C AoS | 0.414 | 0.490 |
| C SoA | 0.076 | 0.484 |

The VM update processed four single floats per ARM vector instruction
on this build. Both VM operations check for exceptional arithmetic.
The C comparison uses finite inputs without Lisp trap handling.
The timing harness reported 56 bytes per timed region for both sizes.
Whole-record AREF materializes a snapshot and can allocate. The VM
kernel timings do not apply to a LOOP that reads those snapshots.
The release executable grew from 4,252,178 to 4,285,346 bytes versus
the fork's cl-stack commit b4d2ae8 on this machine.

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
