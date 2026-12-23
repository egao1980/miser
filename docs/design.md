# The design of Miser

Miser is a self-hosting implementation of ANSI Common Lisp. Its compiler
targets a single bytecode register machine, favoring code density and
portability over execution speed. Generating bytecode requires no executable
memory.

An executable consists of two parts:

- The **virtual machine** (VM) implements the instruction set, memory
  management, and operating system interface in ISO C11.
- The **world** is a saved heap with an entry point. The standard world
  contains the compiler, runtime library, and development environment,
  all written in Common Lisp.

Only the VM is platform-specific. The same release world runs on every
supported platform.

[layout.lisp](../src/layout.lisp) defines the Lisp/C interface: object
layouts, opcodes, primitives, traps, and image roots. Both the compiler's
target tables and the VM's generated headers derive from these definitions.
Table positions determine the numeric encodings, so entries are append-only
within a release. Compiled files and worlds carry an ABI fingerprint
computed from the headers.

## Compiler

`compile`, `compile-file`, and `eval` share one [compiler](../src/compiler).
There is no separate interpreter for Lisp forms.

The compiler decides which functions share a frame before it
[analyzes captures](../src/compiler/analyze.lisp). For example,
[contification](../src/compiler/contify.lisp) can turn mutually
tail-recursive local functions with a common continuation into labels
and jumps in the enclosing frame. They can then use the enclosing
function's registers directly. Likewise, a `block` or `tagbody` needs
a runtime exit point only if an exit crosses a frame boundary.

A code template contains bytecode, a constant pool, a frame size, and
optional debug information. A template with no free variables is directly
callable. A closure pairs a template with a flat sequence of captured
values. Closures that capture the same assignable binding share a cell.

The [code generator](../src/compiler/codegen.lisp) distinguishes four
contexts: effect, single value, multiple values, and tail position.
It emits instructions with virtual registers and symbolic labels.
The [assembler](../src/compiler/assemble.lisp) chooses compact encodings
after [register allocation](../src/compiler/regalloc.lisp) assigns
frame slots.

## Execution model

The [bytecode interpreter](../src/vm/interp.c) makes Lisp calls without
recursing in C. Each thread has a register stack, a dynamic binding
stack, and a control stack. The accumulator holds the primary value;
secondary values occupy a per-thread buffer.

Registers are slots in a Lisp stack frame. The caller places arguments
in consecutive slots just above the new frame header. These become the
callee's first registers without copying. Every word on the register
stack is tagged, including the frame headers, so the collector needs
no stack maps.

On x86-64 and ARM64 the [JIT](../src/vm/jit.c) normally compiles hot
loops and function bodies from the same bytecode. Native code uses the
same tagged frames and bytecode return offsets. If a guard fails, the
interpreter resumes at the original instruction with its inputs intact.
The VM never saves native code in a tape or world, so a world can move
between VMs [with and without a JIT](manual.md#just-in-time-compilation).

A tail call reuses the caller's frame regardless of the callee's identity
or arity. The frame must stay live if the caller still has a dynamic
binding to restore, a `catch` to honor, or a cleanup to run.

The [debugger](../src/conditions/frames.lisp) relies on this rule.
To make a frame restartable, the compiler wraps the function body in a
private `catch`. Restarting the frame throws a thunk to that `catch`,
so ordinary unwinding runs the intervening cleanups before the function
is called again.

Both [generic function dispatch](../src/clos/dispatch.lisp) and VM traps
use ordinary Lisp calls. A generic function's discriminating function
selects and tail-calls an effective method. When a fixnum addition
overflows, the VM calls a Lisp handler and uses its bignum result as
the value of the instruction.

## Storage management

To share worlds across platforms, Miser uses the same tagged 64-bit
little-endian words even on a 32-bit VM. Pointers are tagged machine
addresses. Fixnums, characters, and single-floats are immediate. Most
double-floats of moderate magnitude also fit in one word by exploiting
[redundant exponent bits](../src/vm/value.h). The rest are boxed.
UTF-8 keeps ASCII strings compact and directly indexable. Finding a
character by index in a non-ASCII string can require a scan.

The [mark-region collector](../src/vm/gc.c) is precise and nonmoving.
Threads allocate from private regions of a shared heap and stop for
collection. The collector reclaims whole lines within blocks. A live
object can keep a partly occupied line in use, but the VM need not
reserve space for a second copy of the live heap.

The [image loader](../src/vm/image.c) maps the saved heap copy-on-write.
At its preferred address the image needs no relocation. Otherwise the
VM adjusts the tagged pointers. Docstrings and debug information occupy
a separate, demand-paged section.

Tracing the whole image on every collection would bring in pages the
program never uses. Ordinary collections treat image objects as live.
A write barrier marks the regions of the image (*cards*) that may now
point into the dynamic heap. Only those cards need scanning. A full
collection traces the image as well.

## Compiled files and saved worlds

A compiled file, or *tape*, describes how to construct objects in an
existing Lisp. A world contains the objects themselves.

The [tape loader](../src/compiler/load.lisp) builds objects as it
executes top-level forms. A `defpackage` can therefore run before the
loader resolves symbols in that package. An object table preserves
sharing, cycles, and the identity of uninterned symbols. Loading a tape
requires no compiler.

Saving a world lays out reachable objects in breadth-first order,
independently of their original addresses. [Stripping](../src/ext/stripping.lisp)
changes what the roots retain. For example, a package normally keeps
every interned symbol alive, and each symbol can keep a function alive.
Weakening the package table lets an unused function and its name
disappear together.

[Implementation subsets](manual.md#implementation-subsets) share the
VM's image ABI. Tapes also depend on the selected language features:
a macro expansion can refer to a helper absent from another subset.
Stripping a world does not change its tape ABI.

The [executable writer](../src/ext/executables.lisp) replaces the world
in a copy of the running VM. No linker is needed.

## Bootstrapping and self-hosting

The bootstrap runs Miser's compiler as a cross-compiler under SBCL or
Clozure CL. It requires no preexisting Miser binary.

```
Host Lisp:  sources  --compile-->  tapes  --genesis-->  cold.mir
Miser VM:   cold.mir  --initialize and save-->  miser.mir
```

The [build order](../src/build-order.lisp) groups sources into stages.
Each Lisp source file starts with a `defpackage` whose dependencies
determine file order within the stage. Package names follow file paths
except for `COMMON-LISP`, `MISER-XC`, and the public extension packages.
Lisp sources follow the [Common Lisp and Coalton style guide](https://github.com/stylewarning/lisp-coalton-style).

Stages can load into the host (`:host`), compile into the new world
(`:target`), or both. The reader and compiler do both, so their source
cannot depend directly on target-only packages. Conversely, the build
can use extended `loop` even for a world with only simple `loop`.

The [host loader](../src/bootstrap/host.lisp) substitutes `MISER-XC`
for `COMMON-LISP` in package definitions. The host reads the
cross-compiler's source; Miser's reader reads target source, including
its own. Macro expansion runs in the host but uses Miser's definitions
from a separate [compilation environment](../src/bootstrap/xc-environment.lisp).

[Genesis](../src/bootstrap/genesis.lisp) builds a heap from the tapes
without executing target bytecode. It leaves the remaining load-time
forms for the VM to run in source order. The release world thus contains
an initialized Lisp system, but each process establishes its own standard
streams and platform features at startup.

The [self-hosting build](../tools/self-host.lisp) must reproduce the
cross-compiled world byte for byte. Neither host state nor build paths
may affect the result. Even definition order matters: a compiler macro
defined late in the build may already be available when Miser compiles
itself but absent at the same point in the cross-compilation.
