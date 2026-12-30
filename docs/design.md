# The design of Miser

Miser is a self-hosting implementation of ANSI Common Lisp. Its compiler
targets a single bytecode register machine, favoring code density and
portability over execution speed. Generating bytecode requires no executable
memory.

An executable pairs a [virtual machine](../src/vm) (VM) with a *world*,
a saved Lisp heap with an entry function. The VM implements the
instruction set, memory management, and operating system interface in
ISO C11. The standard world contains the compiler, library, and debugger,
all written in Common Lisp. Only the VM is platform-specific. The same
release world runs on every supported platform.

## Functions and frames

[`compile` and `compile-file`](../src/compiler/compile-file.lisp)
share a compiler. [`eval`](../src/compiler/eval.lisp) handles simple
forms directly and compiles the rest.

The [front end](../src/compiler/convert.lisp) expands macros and resolves
lexical references. Lexical scope alone doesn't tell us which variables
a function must capture:

```lisp
(defun lookup (key alist)
  (labels ((scan (pairs)
             (when pairs
               (when (eq key (caar pairs))
                 (return-from lookup (cdar pairs)))
               (scan (cdr pairs)))))
    (scan alist))
  (error "No entry for ~S." key))
```

`scan` has just one call site in `lookup` and recurs only in tail
position. By default, [contification](../src/compiler/contify.lisp)
turns it into a loop in `lookup`'s frame. Although `key` is free in
`scan`, the loop reads it directly, and `return-from` becomes an
ordinary return.

With `(declare (optimize (debug 2)))` in `lookup`, `scan` gets its
own restartable frame. Its closure now captures `key` and an exit
point for `lookup`'s implicit block. The compiler must therefore decide
which functions share a frame before it
[analyzes captures and nonlocal exits](../src/compiler/analyze.lisp).

A *template* is a heap object holding bytecode, constants, and a frame
size. With nothing to capture, the compiler uses the template itself
as the function. Otherwise it pairs the template with a flat sequence
of captured values to make a closure. Closures that capture the same
assignable binding share a cell.

[Escape analysis](../src/compiler/dx.lisp) then decides which short-lived
objects — conses, `&rest` lists, closures, vectors, value cells, and
exit points — can live on a thread's dynamic-extent stack instead of the
heap. Keeping them on a separate stack preserves the register stack's
uniform tagged words and lets the collector walk active dynamic-extent
allocations directly while ignoring stale pointers left in dead frame
registers. Control-stack entries record the dynamic-extent pointer so
nonlocal exits reclaim it alongside dynamic bindings. Objects that do not
fit fall back to the heap.

## Calls and returns

The [code generator](../src/compiler/codegen.lisp) emits
[symbolic instructions](../src/compiler/instructions.lisp) that name
virtual registers. Before unrelated values can share a stack slot,
[type propagation](../src/compiler/type-propagation.lisp) follows
assignments and branches. Where paths meet, it keeps only facts true
on every incoming path. These facts select instructions, not storage
representations.

Before [warning about a type conflict](../src/compiler/type-conflicts.lisp),
the compiler checks whether the preceding tests rule out that path.
It never uses this narrower view to select instructions. Even a branch
that looks unreachable must contain valid bytecode.

The [allocator](../src/compiler/regalloc.lisp) assigns the registers
stack slots, letting the [assembler](../src/compiler/assemble.lisp)
use short encodings for low register numbers. An implicit accumulator
saves operand bytes and holds the primary return value. Additional
values go in a per-thread buffer.

For an ordinary call, the allocator reserves a frame header above the
values that must survive the call. The caller puts the arguments just
above the header. The [interpreter](../src/vm/interp.c) changes the
frame pointer, making the arguments the callee's first registers
without copying them or recursing in C.

The header holds the caller's function and two fixnums: the return
offset in its bytecode and the index of its frame. The collector can
therefore scan the entire register stack as tagged Lisp values without
stack maps.

On x86-64 and ARM64 the [JIT](../src/vm/jit.c) normally compiles hot
loops and function bodies from the same bytecode. Native code uses the
same tagged frames and bytecode return offsets. Both engines can keep
intermediate results unboxed. If a guard fails, the interpreter must
have the tagged inputs to the instruction it resumes. It can restart
a sequence only if doing so won't repeat an observable effect.

The VM never saves native code in a tape or world, so a world can move
between VMs [with and without a JIT](manual.md#just-in-time-compilation).

A tail call moves its arguments down and reuses the header, regardless
of the callee's identity or arity (at `debug` 0 and 1, direct tail
self-calls compile to backward jumps instead). The caller must keep its
frame if it has a dynamic binding to restore, a `catch` to honor, a
cleanup to run, or a live dynamic-extent allocation to reclaim.

At `debug` 2, for instance, the compiler wraps `scan`'s body in a
private `catch`, so each recursive call leaves a frame for the
[debugger](../src/conditions/frames.lisp). To restart a call, the
debugger throws a thunk to its `catch`. Ordinary unwinding runs the
intervening cleanups before the thunk calls `scan` again.

VM traps use the same calling convention. Knowing that two operands
are fixnums lets the compiler select a fixnum addition, but doesn't
imply that the sum is a fixnum. On overflow, the VM calls a
[Lisp handler](../src/numbers/arithmetic.lisp)
and resumes at the next instruction with a bignum in the accumulator.

Because Lisp calls do not recurse in C, a thread can swap the four
stacks and interpreter registers it runs on for another
[fiber](../src/vm/fiber.c)'s. A `stack` object wraps each fiber's
suspended context; `SWITCH-STACK` exchanges the active context, swaps
non-main special bindings in and out of the thread's TLS slots (leaving
the thread's own bindings in place underneath), and clears the native
return cache. The collector traces reachable parked stacks and reclaims
unreachable ones automatically, while `RELEASE-STACK` frees them
eagerly. `MISER-FIBER` is built on these primitives in Lisp.

## Calls of generic functions

A generic function is an object that holds its *discriminating function*,
a closure over a [cache](../src/clos/dispatch.lisp). The cache maps the
wrappers of the arguments' classes to an *entry*, a method's function
with what `call-next-method` needs, or, for a slot's reader or writer,
to the slot's location. Where `:before`, `:after`, or `:around` methods
apply, the entry is a closure that calls them all with the same arguments;
other method combinations take the arguments as a list.

Calling the discriminating function, which then calls the method, costs
two calls and a lookup in C. So native code looks in the cache at the
call and jumps to the method. A [method site](../src/vm/jit.c) for each
call site records the generic function, where its cache is, and which
one or two arguments to dispatch on. If anything is unusual, such as an
obsolete instance, a miss, or a method without native code, the
discriminating function gets the call as if nothing had been tried.
Generic functions with `eql` specializers, `&optional` parameters, more
than six required arguments (three with `&rest` or `&key`), or more than
two arguments to dispatch on always use it.

A site could remember the last class instead, but would then have to be
told of every new method and class, and would gain nothing where the
classes vary. This way a site cannot be out of date: every call reads the
cache, which a new method or class empties. The site also compares the
discriminating function, so tracing, a custom one, and a new definition
work as before.

Threads share method sites without a lock: a single store publishes one,
which then doesn't change, and a call loads it once. Its references to
Lisp objects are weak. Each collection discards the method sites whose
generic function died or changed.

## Tapes and worlds

`compile-file` writes a *tape* of instructions for extending a running
Lisp. A world starts one.

For a global call to `lookup`, the caller's constant pool holds the
symbol, not its current definition. The VM fetches the definition at
each call, except for direct self-calls optimized under CLHS 3.2.2.3
(tail self-calls and statically matched self-calls in general-entry
functions). That definition may predate an `ftype` proclamation, so the
caller checks the primary value before relying on its proclaimed type.

A tape identifies the symbol by package and name. The
[loader](../src/compiler/load.lisp) builds objects as it executes
top-level forms, so a `defpackage` can run before the loader interns
symbols in that package. It needs no compiler.

Creating a tree node can require its children, but initializing each
child can require its parent. For cycles like this, the
[tape writer](../src/compiler/tape.lisp) orders the creation forms from
`make-load-form` first, then places each initialization as early as its
dependencies allow. The loader saves these objects by number, off the
operand stack, so it can create them in a different order than it uses them.

The VM saves the objects reachable from the world's roots, including
the new entry function. Objects reachable only from the saving thread's
stacks are left behind. [Stripping](../src/ext/stripping.lisp) can
temporarily weaken the links from packages to symbols. Otherwise,
keeping `lookup`'s package would keep its definition even if nothing
called it. The [executable writer](../src/ext/executables.lisp) embeds
the new world in a copy of the running VM without invoking a linker.

## Packed value arrays

The compiler expands a literal field path to a column number or an
offset within a record. SoA columns use specialized vectors. AoS uses
one unsigned word vector and reinterprets float bits at the point of
access. Both keep references out of the payload. The collector sees
the value-vector header's two references to a type name and backing
storage. Frames still carry tagged values. The header records the logical
length and never serves as raw storage for foreign pointers.

AREF1 and SET-AREF1 resolve displacement and check bounds as for other
vectors. For a whole record, a trap calls the type's generated reader or
writer. A read constructs an independent, read-only structure. Copying
between identical layouts moves the backing lanes directly.

The VM receives a vector, offset and stride for each field operation.
Contiguous updates stage 16 results so the C compiler can vectorize them.
Single passes handle up to three leading floats to align stores, then
use four-float blocks for short tails. A slice may start at any record.
A nonfinite result leaves that block unwritten. Lisp resumes at its first
element to preserve floating-point traps without replaying stores.
Summation preserves the order of additions. Each native call handles at
most 4096 field updates between safepoints, counting repeated steps.

For repeated updates with distinct columns the VM computes each scaled
increment once. For 32 to 256 steps it also checks whether every lane
stays within one sign and exponent. There the spacing between floats is
constant. After the first rounded addition the next change in units of
that spacing repeats, even for ties. The VM checks the predicted endpoint
and falls back to individual additions for a boundary or a failed check.
Aliased updates recompute the increment after every step.

## The mapped heap

Sharing a world across platforms requires more than portable bytecode.
Even on a 32-bit VM, [Lisp values](../src/vm/value.h) occupy tagged
64-bit little-endian words. [layout.lisp](../src/layout.lisp) defines
the object layouts and instruction set once, for both the compiler and
the VM's [generated headers](../tools/gen-headers.lisp). The VM checks
their fingerprint when loading a world.

Pointers are tagged machine addresses. When the
[image loader](../src/vm/image.c) maps the heap copy-on-write at its
preferred address, processes can share pages without any pointer
fixups. Mapping it elsewhere requires relocating the pointers.

The precise, nonmoving [mark-region collector](../src/vm/gc.c) stops
Lisp threads and marks the fixed-size *lines* occupied by live objects.
Within a heap block it can reclaim only whole lines, but it needs no
space for a second copy of the live heap.

Tracing the image on every collection would bring in pages the program
never uses. Only a store can make an image object point into the
dynamic heap. When `lookup` is redefined, for example, a
[write barrier](../src/vm/miser.h) marks the region of the image
(*card*) where the symbol now points to the new function. Ordinary
collections treat the image as live and scan only dirty cards for
such pointers. A full collection traces the image as well.

Most objects die soon after they are made, so retracing the whole heap
to free them wastes the work spent on the rest. Moving the survivors
elsewhere would change their addresses. Instead, a mark stays set until
a *major* collection clears them all, and a marked object counts as
*old*. A *minor* collection treats the old objects as live, like the
image. It marks the young objects reachable from the stacks and frees
the others. The same barrier finds the young objects that only old ones
refer to. Each heap block keeps cards in spare room in its header, and
a store into an old object dirties the card where the object starts.
Since that object's mark bit is there too, the collector finds every old
object on a dirty card without parsing the block. After any collection
the survivors are all old, so no heap card stays dirty.

Survivors stay where allocation put them, among the lines that it can
use again. The heap therefore grows by the lines that a minor collection
keeps, not by the bytes that it marks, and that is what counts toward
the next major collection.

## Building the first world

The [host Lisp](../src/bootstrap/host.lisp), SBCL or Clozure CL, loads
Miser's reader and compiler from source. Miser's reader then reads the
target sources, including its own, and the compiler translates them to
tapes. A separate
[compilation environment](../src/bootstrap/xc-environment.lisp) lets
the host run macro expanders without substituting its own macros for
Miser's.

[Genesis](../src/bootstrap/genesis.lisp) reuses the tape loader to
build a simulated heap. It creates packages and installs functions
without executing target bytecode. The *cold world* it writes has an
entry function that runs the remaining load-time forms in order.
The release build runs it once on the VM and saves the initialized
world. [Process initialization](../src/kernel/system.lisp) supplies
the standard streams and platform features at startup.

The two hosts must produce identical tapes and cold worlds. In the
[self-hosting build](../tools/self-host.lisp), the cross-compiled world
must reproduce itself byte for byte.
