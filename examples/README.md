# Packed particles

[particles.lisp](particles.lisp) updates the x coordinate and sums mass
for an array of structures (AoS) and a structure of arrays (SoA). The
[manual](../docs/manual.md#packed-values) shows whole-record and field
access. Run from the root of the repository.

## Game loop

[Meteor Net](meteor-net.lisp) replays six seconds of a game at 64 Hz.
A moving net catches falling meteors. Each tick advances 1,024 records
with two field updates, then runs collision detection, scoring and
recycling in Lisp. The same inputs produce 396 catches and 2,674 misses
with either layout. Each tick needs the intermediate positions, so it
uses single passes. After building Miser, run the headless replay with
`build/miser examples/meteor-net.lisp`.

## Particle benchmark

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

The nine-run tables and captured output below describe the initial
implementation (e1a2df1). The [single-pass comparison](#single-pass-comparison)
measures the change to polling inside the VM.

Median nanoseconds per particle over nine runs on an Apple M4 with
Apple Clang 21.0.0. Miser used the default release build (-O2).
[Captured output](demo-output.txt) shows one run including allocation
counts and scalar field access. Short runs are sensitive to clock speed.

| 131,072 particles | Update | Ordered mass sum |
| --- | ---: | ---: |
| Miser AoS, VM kernels | 0.514 | 0.597 |
| Miser SoA, VM kernels | 0.088 | 0.585 |
| Miser AoS, JIT off | 0.541 | 0.571 |
| Miser SoA, JIT off | 0.098 | 0.591 |
| Miser specialized vectors, Lisp loop | 6.009 | 5.277 |
| Miser DEFSTRUCT, Lisp loop | 6.191 | 4.455 |
| C AoS | 0.418 | 0.485 |
| C SoA | 0.077 | 0.486 |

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
| Constant velocity, single pass | 0.08536 | 0.09821 | 0.08063 |
| Varying velocity, single pass | 0.08571 | 0.09923 | 0.08130 |
| Varying velocity, moving window | 0.08654 | 0.09939 | 0.09957 |
| Constant velocity, two threads | 0.05346 | 0.06218 | 0.04320 |
| Varying velocity, two threads | 0.05358 | 0.06310 | 0.04300 |
| Constant velocity, 32 steps | 0.01319 | 0.02117 | 0.01669 |
| Varying velocity, 32 steps | 0.03248 | 0.04051 | 0.01713 |

The varying case models a wind change every 32 passes. Positions span
about ±258 and horizontal velocities span about ±8, with 0.375 added
under the second wind condition. The two velocity samples occupy the
x and y velocity columns. Single, batched and threaded runs check every
final position against the single-pass result. The moving window cycles
through starting indices 0, 1, 2 and 3. All 27 CPU runs agreed on the
checksums for all three inputs.

- Full-column single passes took 5–6% longer than C. For the moving
  window, Miser aligned its stores after a short scalar prefix and took
  13% less time than plain C. Adding the same alignment step to C brought
  C down to **0.08146** ns, ahead of Miser.
- The two-thread examples split the column in half with a barrier after
  every pass. Thread creation and joining are outside the timed region.
  Miser uses `:start` and `:end` with one existing thread and one worker.
  The VM never starts threads on behalf of an update.
- The C batch holds 32 particles locally for 32 additions. Miser can
  predict the exact final result from two additions when the spacing
  between floats stays constant. The uniform input favors this check.
  Varying trajectories frequently cross exponent boundaries, forcing
  the VM to perform individual additions.

### Single-pass comparison

For 131,072 particles with varying velocities, a contiguous update used
to make 32 calls into the VM. It now usually makes one. The VM checks
for pending work at least every 4,096 updates and returns to Lisp to
service it. Each single-pass block checks 32 results before storing them.

These measurements rotate the same C program, Miser at e1a2df1 and
Miser at fb0ca67 for 21 rounds. Each uses its own matching world and
modules. Times are ns per particle for a full-column single pass.

| Implementation | Median | Middle 50% |
| --- | ---: | ---: |
| Aligned C, -O3 | 0.08124 | 0.08063–0.08166 |
| Miser, Lisp polling | 0.08570 | 0.08532–0.08631 |
| Miser, VM polling | 0.08374 | 0.08333–0.08397 |

The new build was faster than the original in 20 rounds and slower
than C in all 21. The median gap to C fell from 5.5% to 3.1%.
All 63 runs agreed on the checksums. For the moving window the medians
were 0.08377 for Miser and 0.08136 for C with alignment handling.

### Reusing columns

The `Varying columns` run resolves the SoA fields once with `value-slice`.
Each pass selects a velocity vector and calls
`(miser-ext:single-float-axpy! x 0.5 vx)`. It checks every final position
against the named-field result. The JIT calls the same checked VM kernel
directly. The interpreter uses the ordinary primitive dispatcher.

Run the C and Miser commands above and
`sbcl --script tests/bench/particles-sbcl.lisp` for the
[SBCL comparison](../tests/bench/particles-sbcl.lisp). All three programs
use the same initial positions, velocities and wind changes. The SBCL
script uses typed simple vectors with speed 3 and safety 0. On ARM64
it also runs two four-way unrolled NEON loops. The second uses internal
SB-SIMD loads and stores specific to the tested SBCL version. It checks
the lengths and block size once before timing.

On the M4, 21 rounds rotated the three programs with Miser at 8927409. Times are
ns per particle for one pass over 131,072 particles on one thread,
averaged over 1,024 passes after 32 warm-ups. All 63 runs gave the
same checksum of 12579322.245244.

| Varying velocity | Median | Middle 50% |
| --- | ---: | ---: |
| Aligned C, Clang -O3 | 0.08126 | 0.08083–0.08174 |
| Miser, named fields | 0.08386 | 0.08361–0.08415 |
| Miser, resolved columns | 0.08257 | 0.08199–0.08284 |
| SBCL 2.6.11, scalar | 0.35730 | 0.35657–0.36351 |
| SBCL, public SB-SIMD | 0.18569 | 0.18508–0.18784 |
| SBCL, direct NEON loads and stores | 0.08151 | 0.08126–0.08208 |

Resolved columns beat named fields in 19 rounds and aligned C in two.
The median took 1.6% longer than C. At this size removing field lookup
saves about 0.17 µs from an 11 µs pass.

### Effect of column size

The VM checks a full block of 32 results in eight groups of four.
A nonfinite result makes its group sum nonfinite. Since the sum itself
can overflow, the VM checks individual results in a suspect block before
deciding to retry in Lisp. The sums never enter the output.

On the M4, grouping helped when both active columns fit in the L1 data
cache. Each row shows median ns per particle for 15 paired runs of the
resolved-column loop. Each run measured 134,217,728 updates after 32
warm-up passes, changing wind every 32 passes.

| Particles | Active columns | Individual checks (d5ca8c6) | Grouped checks |
| ---: | ---: | ---: | ---: |
| 4,096 | 32 KiB | 0.07128 | 0.06013 |
| 8,192 | 64 KiB | 0.06799 | 0.05695 |
| 16,384 | 128 KiB | 0.06990 | 0.06128 |
| 32,768 | 256 KiB | 0.08338 | 0.08295 |
| 65,536 | 512 KiB | 0.08234 | 0.08192 |
| 131,072 | 1 MiB | 0.08181 | 0.08220 |
| 262,144 | 2 MiB | 0.08156 | 0.08121 |

To exercise the same sizes in the full example, read the
`Varying columns` line after each size.

```sh
build/miser -l examples/particles.lisp -e '
  (loop for n = 4096 then (* 2 n) while (<= n 262144)
        do (print n)
           (miser-internal/examples/particles::varying-passes n (/ 134217728 n) 32))'
```

At 131,072 particles a separate 32-round comparison rotated aligned C,
SBCL, and both Miser builds. Medians were 0.08211 for C, 0.08273 for
direct NEON, 0.08273 for d5ca8c6 and 0.08280 for grouped checks.
Grouped checks beat both references in four rounds. All 128 runs
agreed on the varying-velocity checksum.

### Starting near the previous finish

`Varying wrapped` starts each pass 14,336 elements before the previous
start, wrapping once at the end of the column. The last 112 KiB of
positions and velocities are then the first data read on the next
pass. A wind change replaces the velocity column every 32 passes.
The offset is an M4 experiment chosen by the caller. The VM has no
cache-size setting or knowledge of previous passes.

```lisp
(miser-ext:single-float-axpy! x 0.5 vx :start (mod (* pass -14336) (length x)))
```

Each pass completes before the next one starts. All three programs
compare every final position with the forward result. If an update
signals, the modified elements follow the chosen traversal order.
Omit `:start` when the lowest indices must be updated first.

On the same M4, the three programs ran ten times in each of their six
launch orders. The table gives median ns per particle, one thread,
131,072 particles, 32 warm-ups and 1,024 measured passes. All 180
checksums matched.

| Implementation | Forward | Wrapped |
| --- | ---: | ---: |
| Aligned C, Clang -O3 | 0.08243 | 0.07960 |
| SBCL 2.6.11, direct NEON | 0.08251 | 0.08199 |
| Miser, resolved columns | 0.08330 | 0.08129 |

Wrapped Miser beat forward Miser in all 60 rounds and both forward
references in 46. With all three using the same order, wrapped Miser
beat wrapped SBCL in 42 rounds and wrapped C in two.

Longer runs gave the same ranking. Over 24 rounds of 8,192 passes,
wrapped Miser took 0.08010 ns per particle. It beat both forward
references in 22 rounds, wrapped SBCL (0.08073) in 23 and wrapped C
(0.07908) in two. All 72 checksums were 100687018.721654.

To reproduce the longer run, set `passes` to 8192 in `varying_passes`
in the C reference and in `benchmark` in the SBCL script. Rebuild C
and run the references as above. For Miser, read the last set of
varying-velocity results from this command.

```sh
build/miser -l examples/particles.lisp -e '
  (miser-internal/examples/particles::varying-passes 131072 8192 32)'
```

### Checking private columns once

`prepare-motion` in the particle example copies the positions and two
velocity columns. It returns a function that advances one tick and a
function that copies out the current positions. A tick selects one of
the two winds and updates every element once. No writable alias to the
private data escapes. Use one owner thread. Prepare new columns to
change the scale or either velocity field.

Preparation checks that every input is finite and that each rounded
displacement has magnitude at most 2^102. Under round-to-nearest,
overflow starts 2^103 above the largest finite binary32 value. Thus even
the largest position stays finite after one update. The same argument
applies again on the next tick. The internal `F32-AXPY-FINITE` primitive
uses this guarantee to skip result checks on full blocks. It retains
bounds checks and polls for pending work every 4,096 updates at most.
Ordinary vectors keep their existing trap and NaN handling. Adding the
primitive changes the ABI fingerprint, so rebuild the world with the VM.

The table shows median ns per particle on one M4 core. Velocities vary
by particle and switch every 32 ticks. Each launch measured four runs
of each traversal in the order FWWFWFFW after 32 warm-up passes per
run. Each entry is the median of the per-launch medians. Launch order
rotated across the four programs. All final checksums agreed.

| Particles | Traversal | Aligned C | SBCL NEON | Miser ordinary | Miser private |
| ---: | --- | ---: | ---: | ---: | ---: |
| 131,072 | Forward | 0.08166 | 0.08198 | 0.08190 | 0.08179 |
| 131,072 | Wrapped | 0.07898 | 0.08158 | 0.08017 | 0.07932 |
| 12,288 | Forward | 0.04740 | 0.07690 | 0.05573 | 0.04982 |
| 12,288 | Wrapped | 0.04595 | 0.07778 | 0.05772 | 0.05198 |

The larger case used 24 rounds of 8,192 timed passes with a 14,336
element shift. The smaller case used 16 rounds of 32,768 passes with
a 4,096 element shift. The active pair of columns then fits in 96 KiB.
Private updates beat ordinary Miser in every small run. On the larger
case they beat SBCL in 11 forward and 24 wrapped rounds, and C in six
forward and two wrapped rounds.

Copying and checking the three columns cost another 8.70 ms and 0.85 ms
respectively. Snapshots also cost a full column copy. Both costs are
outside the table. On the larger workload, setup alone cost more than
the time saved in 8,192 passes. Use the ordinary API for short runs.

To isolate polling, a native harness ran the same kernel with and
without the 4,096-element poll on identical addresses. Over 16 paired
rounds per traversal, removing the poll won seven times in each order.
The median paired difference was under 0.14% in either order. The VM
keeps the poll.

### Reducing velocity traffic

For a fixed time step, the demo also tries to store the displacements
more compactly. `prepare-motion` takes an optional `:units` hint for
the number of velocity samples per unit, and `:wind-bias` for the
offset in the second field. These hints describe the source grid.
They never authorize rounding a velocity onto that grid.

By default, 64 particles occupy 176 bytes of displacement data. The first
40 use signed 16-bit codes. The other 24 keep ordinary single-float
displacements. This saves 31.25% of the source bytes, excluding the
16-byte column header. Coding every lane was slower on the M4 because
it left more conversion work on the critical path. The position column
still contains one writable single float per particle.

Preparation checks both the reconstructed velocity and the separately
rounded displacement bit for bit, including the sign of zero. The
decoder splits the grid spacing into a high part and a residual. It
uses `fmaf` to reconstruct a sample. The final position update is a
separate addition. If a code fails or the length isn't a multiple of
64, the whole column uses the original dense path. Both paths require
the finite range described above. A caller can change the selected
field and starting index on every tick.

On one M4 core, 24 rounds used the same 131,072 particles, 32 warm-ups,
8,192 timed passes and FWWFWFFW order as above. Each row gives median
ns per particle. C and Miser used the same mixed layout in the last two
rows. The independent C reference directly generates the codes from
the input formula and checks its reconstruction.

| Implementation | Forward | Wrapped |
| --- | ---: | ---: |
| SBCL 2.6.11, direct NEON | 0.08193 | 0.08149 |
| Aligned C, dense | 0.08163 | 0.07901 |
| Packed C, Clang -O3 -mcpu=native | 0.07558 | 0.07466 |
| Packed Miser | 0.07505 | 0.07446 |

Miser beat both dense references in every round. Against packed C
it won 22 forward and 17 wrapped rounds. That margin is less than
1% and varies between launches. All 96 runs produced 100687018.721654.
Setup took 1.59 ms in Miser. At these medians it takes about 1,850
forward or 2,670 wrapped passes to recover that cost against dense C
if the dense input is already available. Timings exclude setup and
snapshots for all implementations.

An additional 16 rounds used two independent integer sequences on a
1/6143 grid and switched between them irregularly. Packed Miser won
12 forward and 14 wrapped rounds against packed C, and all 16 in
each order against direct NEON SBCL. A second SBCL variant decoded
40 signed codes with vector division and loaded 24 dense deltas.
It took 0.10335 and 0.10353 ns respectively. Direct NEON on the dense
columns was the faster SBCL implementation.

With the original fields and 32,768 timed passes, Miser won 12 of
12 forward rounds and 11 of 12 wrapped rounds against packed C.
The medians were 0.07522 versus 0.07571 forward and 0.07445 versus
0.07461 wrapped. All 24 checksums were 402770622.291325. These small
differences describe this machine and compiler.

Run the example command above and read the `Packed` lines. For the
standalone C comparison, run the following from the repository root.

```sh
cc -std=c11 -O3 -mcpu=native -ffp-contract=off tests/bench/particles-packed.c -o build/particles-packed -lm
build/particles-packed
```

### Keeping a particle range on each worker

For a simulation with independent ranges, each worker can start near
its own previous finish. `Local wrapped` divides 131,072 particles among
four threads. Each thread moves its start back by 14,336 within its own
32,768 particles. All four meet at a barrier after every pass, including
warm-ups. No worker advances the simulation by more than one tick.

The Lisp example splits the three columns once, outside the timer.
The C reference takes disjoint ranges of the original columns. Both
time the slowest thread, including the barriers. Both check every
final position against the forward result. A failure can leave other
ranges partly updated. Use one thread for a global trap order.

Each worker publishes its completed tick in a separate counter. A
worker waits until it has seen at least that tick from every peer.
Only the owner writes a counter. A negative tick releases waiters on
failure. The counters are spaced apart to reduce cache line sharing.

The table shows median ns per particle on the M4. Each of 24 rounds
rotated the launch order of all four programs. The earlier versions
at `78b83fc` shared one arrival counter. Use the longer run above with
`-DPARTICLE_THREADS -pthread` for C, 32 warm-ups and 8,192 timed passes.

| Traversal | Earlier Miser | Miser | Earlier C | C, Clang -O3 |
| --- | ---: | ---: | ---: | ---: |
| One thread, wrapped | 0.08010 | 0.08015 | 0.07895 | 0.07912 |
| Two threads, forward | 0.05045 | 0.04488 | 0.04309 | 0.04320 |
| Four threads, forward | 0.03403 | 0.02846 | 0.02645 | 0.02619 |
| Four threads, wrapped | 0.03175 | 0.02559 | 0.02231 | 0.02204 |

Four-thread wrapped Miser improved in all 24 rounds and took 19.4%
less time at the median. Wrapped C won 23 of 24 pairs at both one
and four threads. All 96 varying-velocity checksums matched.

With empty updates, the four-way barrier took 713 ns before and 99 ns
after in Miser, and 104 ns before and 70 ns after in C. These are
medians across eight launches, each taking the median of 16 runs of
65,536 barriers after 256 warm-ups. The Lisp measurement includes
calling an empty function. The C measurement omits the update call.

### Packed motion on four workers

`Four packed` uses the same independent ranges and barrier. Each
worker owns its positions and two private velocity columns. An
off-grid sample in a coded lane makes just that column fall back to
dense storage. The VM still checks for pending work at least every
4,096 updates. The example prepares the wind choices and local start
indices once for equal slices. Each call still advances one tick.

At startup the x86-64 VM checks for AVX2, FMA and operating system
support for saving the vector registers. When available, it updates
complete packed blocks eight positions at a time. Other hosts use the
portable loop. Both paths use the same packed data and rounding steps,
including a separately rounded bias addition. Partial blocks use the
scalar loop. The choice is independent of the Lisp JIT.

For forward traversal the demo uses 40 codes per block. For wrapped
traversal it uses 32 codes and 32 single floats, or 192 bytes per
block. The extra 16 bytes save eight conversions. On the M4 this
tradeoff paid off when starting closer to recently accessed data.
In 12 paired runs of Miser, 32 codes cut the wrapped median from
0.02403 to 0.02281 ns per particle and won 11 times. Forward times
were within 0.01% of each other, so forward keeps the smaller layout.
Both layouts use the same private primitives. The byte vector length
identifies the layout for a given particle count.

The example shares a read-only list of wind and start pairs. Each
worker advances its own cursor after publishing the completed tick.
Wind repeats every 64 ticks and the wrapped start repeats every 16.
The joint cycle therefore takes 64 pairs, or 2 KiB in Miser. The
previous two vectors used 128.5 KiB of payload for 8,192 passes and
32 warm-ups. A schedule shorter than one cycle stores only the steps
it needs. Unequal slices still compute their own starts.

These are median ns per particle on the M4 for 131,072 particles.
Each round rotated the launch order and compared the median of four
runs per order. Timings include the barrier on every tick and exclude
preparation, launch, joins and snapshots. Preparation in Miser took
a median 2.13 ms for 8,192 passes. C used the same cycle, packed
densities and barrier protocol. The forward C build also prefetched
the next tick's first 12 blocks during the wait.

| Timed passes | Order | Packed C | Miser | Miser wins |
| ---: | --- | ---: | ---: | ---: |
| 8,192 | Forward | 0.02512 | 0.02453 | 15/18 |
| 8,192 | Wrapped | 0.02277 | 0.02272 | 12/18 |
| 32,768 | Forward | 0.02452 | 0.02400 | 11/12 |
| 32,768 | Wrapped | 0.02237 | 0.02217 | 10/12 |

An independent 20-round run gave 13 forward and 17 wrapped wins
against the same C strategies. Against C computing starts on the fly,
Miser won 15 of those 20 in each order. The advantage depends on the
workload. With independently generated fields on a 1/6143 grid and
irregular switching, Miser won 15 of 22 forward and 10 of 22 wrapped
comparisons with scheduled C. That workload has no short joint cycle.

Run the longer `varying-passes` example above. From the repository
root, compare the `F` lines of the first build and the `W` lines of
the second. The optional prefetch flag requires a compiler supporting
`__builtin_prefetch`. The VM uses no compiler-specific hints.

```sh
cc -std=c11 -O3 -mcpu=native -ffp-contract=off -pthread \
    -DPARTICLE_THREADS -DPACKED_CODES=40 -DPARTICLE_PREFETCH \
    tests/bench/particles-packed.c -o build/four40 -lm
build/four40
cc -std=c11 -O3 -mcpu=native -ffp-contract=off -pthread \
    -DPARTICLE_THREADS -DPACKED_CODES=32 \
    tests/bench/particles-packed.c -o build/four32 -lm
build/four32
```

### Irregular velocity changes

`Irregular forward` and `Irregular wrapped` use two independent sequences
of signed samples on a 1/6143 grid. Bit 15 of the tick number times
40,503 selects the field. It changes 6,258 times during 8,192 timed
passes after 32 warm-ups. The schedule repeats every 65,536 ticks for
these slices. The 8,224 pairs use 257 KiB in Miser. The default demo
runs a shorter check of both orders.

Each worker still updates every position in its slice once per tick
and waits for all peers. Every run checks the full position vector
against a serial forward reference. The checksum includes warm-ups.

On the M4, the ARM64 JIT used a release store to publish each worker's
counter. The previous JIT emitted a full fence followed by a store.
The table combines two runs of 16 and 18 rounds at 8,192 passes and
12 rounds at 32,768 passes. Each round rotated launch order. As above,
each program's time is the median of four timings per order. The
percentages are the median reductions in time per paired round.

| Order | Wins over previous JIT | Time saved | Wins over scheduled C | Time saved |
| --- | ---: | ---: | ---: | ---: |
| Forward | 35/46 | 0.69% | 38/46 | 1.99% |
| Wrapped | 32/46 | 0.88% | 22/46 | −0.05% |

Wrapped times were effectively tied with scheduled C. In the 18-round
run, C also computed the wind and start directly. Miser beat that
version 14 times forward and five times wrapped. These small differences
depend on the machine, compiler and launch.

Run the comparison from the repository root. Compare the forward
timings with 40 codes and wrapped with 32. Add `-DPARTICLE_DIRECT`
to the C build to compute each command in the worker.

```sh
build/miser -l examples/particles.lisp -e '(in-package #:miser-internal/examples/particles)' \
    -e '(irregular-passes 131072 8192 32)'
for codes in 40 32
do
    cc -std=c11 -O3 -mcpu=native -ffp-contract=off -pthread \
        -DPARTICLE_THREADS -DPARTICLE_IRREGULAR -DPACKED_CODES=$codes \
        tests/bench/particles-packed.c -o build/irregular$codes -lm
    build/irregular$codes
done
```

The checksum for 8,192 timed passes is 105111981.797789. For 32,768
passes change the Lisp argument and add `-DPACKED_PASSES=32768` to
the C build. The expected checksum is 419320430.145413.

Run `sbcl --script tests/bench/particles-sbcl.lisp --irregular` with a
threaded SBCL for the four-worker dense comparison at 8,192 passes.
It uses direct NEON on ARM64 and a typed scalar loop elsewhere.
Each worker synchronizes after every tick. F and W give nanoseconds
per record for forward and wrapped traversal. Each run checks every
position against a serial result before reporting the time. C gives
the checksum.

In 12 paired rounds on an M4, packed Miser took a median 0.02528 ns
forward and 0.02371 ns wrapped per record. Dense SBCL 2.6.11 with
direct NEON took 0.03024 and 0.02890 respectively. Miser won 11 of
12 forward rounds and all 12 wrapped. These preliminary measurements
used the prototype driver before the command-line option was added.
They include synchronization and exclude setup. The representations
differ, so the comparison measures the whole update strategy.

### Optional Metal probe on macOS

```sh
cc -O3 -ffp-contract=off -fobjc-arc -framework Foundation -framework Metal tests/bench/particles-metal.m -o build/particles-metal
build/particles-metal
```

This standalone probe uses preallocated shared buffers outside Miser.
It dispatches a separate kernel for every varying-velocity pass and
compares each final position with a CPU reference. One M4 run measured
253 µs per pass waiting after every dispatch, 17.5 µs waiting every 32,
and 7.0 µs waiting once after 1,024 dispatches. Wall time includes command
encoding, submission and completion. It excludes buffer initialization,
shader compilation and any transfer from Lisp. The last result measures
queued throughput. A synchronous Miser CPU pass took about 11.2 µs.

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
