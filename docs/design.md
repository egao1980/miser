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
of the callee's identity or arity. The caller must keep its frame if it
has a dynamic binding to restore, a `catch` to honor, or a cleanup to run.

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

## Calls of generic functions

A generic function is an object that holds its *discriminating function*,
a closure over a [cache](../src/clos/dispatch.lisp). The cache maps the
wrappers of the arguments' classes to an *entry*, a method's function
with what `call-next-method` needs, or, for a slot's reader or writer,
to the slot's location. It has one entry or a hash table of them.

Calling the discriminating function, which then calls the method, costs
two calls and a lookup in C. So native code does the lookup at the call,
and calls the method directly. The first call from a site makes a
[method site](../src/vm/miser.h), which records the generic function, its
discriminating function, the address of the cache, and which one or two
arguments to dispatch on. All sites share one copy of the code. It:

1. checks that the site still calls this generic function and that its
   discriminating function is the same, so tracing, a custom
   discriminating function, and a new definition all work as before;
2. reads the wrappers, which must be current;
3. looks in the cache for the entry;
4. adds three arguments for the method, moving `&key` and `&rest`
   arguments up, once it has checked the names of the former;
5. jumps to the entry as to any function, from the method site.

The last step compares the function with the one that the site called
last, as an ordinary call does. What the site remembers is a method, not
a class, so classes that inherit it count as one. A site that calls many
methods keeps the first and finds the others in the thread's table of
callees. If anything is unusual, such as an obsolete instance or a miss,
the discriminating function gets the call as if nothing had been tried.

A site cannot be out of date, since every call reads the cache that a
new method or class empties. A method site doesn't change after a single
store has published it, so threads need no lock and never see parts of
two. It refers to its Lisp values weakly: each collection discards the
method sites whose generic function died or changed. They are never saved.

A call can still go the slow way after step 4, because the method has no
native code yet, the stack is nearly full, or a collection waits. The VM
then undoes the step and calls the generic function. At that point these
are live, and nothing else is:

- the arguments, which a move up by three has to be reversed for;
- the register that holds the function. A tail call needs no frame
  header, so it can come right after the arguments, where the method's
  own ones went. The method site knows if it does and has the function;
- the accumulator and the machine registers for `nil` and `t`, which the
  lookup borrows. Every way out loads them again.

Values that outlive the call are below the arguments and not touched. All
other ways out come before step 4 and have only borrowed registers to
give back. Compiling the VM with `MISER_JIT_UNDO` makes a chosen way out
the only one, and [generated calls](../tests/shapes/shapes.lisp) compare
each with the interpreter.

Native code cannot collect, so it has to make sure of room before it
allocates, in the part of the heap where the object will go: objects of up
to a line, longer ones and conses each have their own. What there is no
room for is left to the interpreter. `make test-room` runs the Lisp tests
with a VM that ends when native code takes room that it has not asked for,
even if there happens to be enough.

With `eql` specializers, step 3 is a call of C, which compares the argument
with each of their objects and then looks in the cache. More than 32 of
them at one argument, numbers that `eq` can't compare, more than two
arguments to dispatch on, and `apply` go through the discriminating
function.

On an Apple M-series processor, in nanoseconds with the loop around the
call, before and after: one method 13.8 and 5.8, where a call of an
ordinary function takes 6.1; one method and 50 classes 14.5 and 6.5; 8
methods 15.0 and 7.3; 50 methods 19.7 and 7.7; a reader 12.4 and 4.5.

## Tapes and worlds

`compile-file` writes a *tape* of instructions for extending a running
Lisp. A world starts one.

For a global call to `lookup`, the caller's constant pool holds the
symbol, not its current definition. The VM fetches the definition at
each call. That definition may predate an `ftype` proclamation, so the
caller checks the primary value before relying on its proclaimed type.

A tape identifies the symbol by package and name. The
[loader](../src/compiler/load.lisp) builds objects as it executes
top-level forms, so a `defpackage` can run before the loader interns
symbols in that package. It needs no compiler.

The VM saves the objects reachable from the world's roots, including
the new entry function. Objects reachable only from the saving thread's
stacks are left behind. [Stripping](../src/ext/stripping.lisp) can
temporarily weaken the links from packages to symbols. Otherwise,
keeping `lookup`'s package would keep its definition even if nothing
called it. The [executable writer](../src/ext/executables.lisp) embeds
the new world in a copy of the running VM without invoking a linker.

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

Most collections are *young*. An object that has been marked keeps its
mark and counts as old, so a young collection marks only what was
allocated since the last one. The write barrier also marks one byte of a
table for each line of the heap that a pointer is stored in, which shows
where old objects may refer to new ones. When less is left of the heap's
allowance than a young collection is worth, the next one clears all
marks and traces everything.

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
