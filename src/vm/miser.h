/* miser.h -- The VM's state and the interfaces between its parts. */

#ifndef MISER_MISER_H
#define MISER_MISER_H

#include <stdatomic.h>

#include "value.h"
#include "opcodes.h"
#include "abi.h"
#include "os.h"

#define WORD_BYTES MISER_WORD_BYTES
#define BLOCK_BYTES MISER_BLOCK_BYTES
#define LINE_BYTES MISER_LINE_BYTES
#define LINES_PER_BLOCK (BLOCK_BYTES / LINE_BYTES)
#define GRANULES_PER_BLOCK (BLOCK_BYTES / WORD_BYTES)
#define LINE_SHIFT 7
#define CARD_SHIFT 9
#define CARDS_PER_BLOCK (BLOCK_BYTES >> CARD_SHIFT)

_Static_assert(LINE_BYTES == 1 << LINE_SHIFT, "line size");
_Static_assert(MISER_CARD_BYTES == 1 << CARD_SHIFT, "card size");
_Static_assert(MISER_CARD_BYTES == 64 * WORD_BYTES, "one word of mark bits covers a card");
_Static_assert(BLOCK_BYTES % 4096 == 0, "blocks are whole pages");
_Static_assert(LINE_BYTES % (2 * WORD_BYTES) == 0, "a cons lies in one line");

#define REGISTER_RESERVE ((size_t)64 * 1024)
#define SMALL_RESERVE ((size_t)16 * 1024)

/* Stack sizes are in megabytes; zero in an image selects the default.
 * Byte distances within the stack, including the overflow reserve, must
 * fit in ptrdiff_t even when the pointers being subtracted are value *. */
static inline int valid_stack_size(uint64_t mb)
{
    return mb < (UINT64_C(1) << 20) && mb <= (PTRDIFF_MAX - REGISTER_RESERVE) / (1024 * 1024);
}

/* Status returned by vm_call when the function returned normally;
 * otherwise vm_call returns the status the process should exit with. */
#define VM_RETURNED (-1)
/* Status returned by vm_call when RUN-WORLD asks to replace the world with
 * next_world. */
#define VM_RUN_WORLD (-3)

/* Bits of a thread's pending word, polled at safepoints. */
#define PENDING_INTERRUPT 1
#define PENDING_FINALIZERS 2
#define PENDING_STOP 4          /* another thread is stopping the world */
#define PENDING_CTRL_C 8        /* with PENDING_INTERRUPT: Ctrl-C is a cause */
#define PENDING_SAMPLE 16       /* with PENDING_STOP: time the trip to the poll */

/* A safe thread is blocked in the system with its registers saved and
 * touches no Lisp objects. A stopped thread is waiting at a safepoint
 * for another thread to restart the world. */
enum { THREAD_RUNNING, THREAD_SAFE, THREAD_STOPPED, THREAD_EXITED };

/* Control stack entries: eight tagged words. */
enum {
    ENTRY_KIND, ENTRY_FP, ENTRY_FN, ENTRY_PC, ENTRY_BINDINGS, ENTRY_DEPTH, ENTRY_DATUM,
    ENTRY_DX, ENTRY_WORDS
};
enum { KIND_CATCH, KIND_PROTECT, KIND_EXIT_POINT };

/* A stack of words that is reserved large and committed as it grows.
 * The words between limit and end are a reserve zone, opened when the
 * stack overflows so that the handler of the trap can run. */
struct stack {
    value *base;
    value *fast;      /* min(committed, limit): the bound checked inline */
    value *committed;
    value *limit;
    value *end;
    size_t reserve;   /* words in the reserve zone */
    size_t step;      /* commit and trim granularity in bytes */
};

/* A run of memory a thread allocates from by bumping a pointer. */
struct region {
    uintptr_t ptr;
    uintptr_t limit;
    struct block *block;
    unsigned line;    /* the next line of block to look at for a hole */
};

#define THREAD_HANDLES 1024

#ifdef MISER_JIT
struct landing {
    size_t pc;                  /* offset in the function's bytecode */
    uintptr_t address;
};

struct native_code {
    struct call_site *sites;
    size_t nsites;
    /* What a direct call needs. It compares CALLEE with the function, or
     * with the template of a closure. The clock hand clears it to a
     * sentinel value, so the next call must stop to show that the code
     * is still in use. */
    _Atomic value callee;
    uintptr_t entry;            /* with the arguments in place, or 0 for a loop */
    uintptr_t tail_entry;       /* with the arguments still to be moved */
    uint32_t frame;             /* bytes */
    uint32_t arity, optional;   /* a direct call passes up to OPTIONAL more */
    /* For more arguments than that: the entries once each parameter has its
     * value, or 0, and what the parameters after the positional ones are. */
    uintptr_t full_entry, full_tail_entry;
    const value *keys, *keys_end;   /* pairs of keyword and default */
    uint32_t positional, key_bytes; /* bytes in the frame */
    uint32_t rest, allow_other_keys;
    value template;             /* weak */
    const unsigned char *pc;
    struct landing *landings;   /* where nonlocal exits to the function go on */
    size_t nlandings;
    size_t loop_bytes;          /* different back edges can share pc */
    size_t code_bytes;          /* space held for the code and its call sites */
    void *code;                 /* C entry point */
    uintptr_t body;             /* with the rest of the frame cleared too */
    unsigned char evicted;      /* marked while sweeping dead or cold blocks */
};

struct method_site;

/* What the code that makes all calls needs to know about one of them.
 * Threads can race to set the target. Any callee of the right arity will
 * do, and a single pointer cannot be torn. */
struct call_site {
    _Atomic(struct native_code *) target;   /* the first direct callee */
    _Atomic(struct method_site *) methods;  /* for calls of a generic function */
    const value *function;      /* the word that holds a global function */
    uintptr_t resume;           /* return address, or 0 for a tail call */
    uint32_t first;             /* the first argument, in bytes from FP */
    uint32_t count;
    uint32_t pc, return_pc;     /* bytecode offsets, the second a fixnum */
    int resumable;              /* whether to come back after interpreting */
};

#define JIT_CALLEES 2048
/* Sets of two sites in a thread's table, each a power of two. */
#define JIT_MIN_SETS 128
#define JIT_MAX_SETS 4096
#define JIT_MIN_BYTES ((size_t)4 * 1024 * 1024)
#define JIT_MAX_BLOCKS 8192
#define JIT_THRESHOLD 128
/* Calls from native code before the callee is compiled too, or 0 to
 * compile it at the first one. */
#define JIT_CALLEE_THRESHOLD 8
#define JIT_DEPTH 64

struct jit_site {
    const unsigned char *pc;
    struct native_code *compiled;
    unsigned countdown;
};

/* A single optional continuation, invalidated when code is retired.
 * Losing it (including to a nested exit) just means interpreting. */
struct jit_continuation {
    const unsigned char *pc;
    value *fp;
    void *code;
    uintptr_t address;
};

struct jit_return {
    uintptr_t address;
    value *fp;                  /* the frame that returns, or NULL */
    value *caller_fp;
    uintptr_t unused;           /* offsets wrap at a power of two */
};
#endif

/* The interpreter keeps acc, fn, fp, and pc in local variables and
 * stores them here before anything that can collect or trap. */
struct thread {
    value acc;
    _Atomic value fn;    /* THREAD-FRAMES samples just this word before stopping */
    value *fp;
    value *sp;
    const unsigned char *pc;
    unsigned nargs;
    unsigned mv_count;
    /* Native code tests this pair with one load before a call. */
    atomic_int pending;
    unsigned nread_deadlines;
    value *mv_buf;      /* values after the first */
    value *bsp;         /* top of the binding stack */
    value *csp;         /* top of the control stack */
    value *dxp;         /* top of the dynamic-extent allocation stack */
    /* The control stack entries that no exit can reach, which belong to
     * the code that called the foreign function now calling back. */
    size_t exit_floor;
    unsigned callbacks;     /* foreign functions now calling back */
    int64_t foreign_errno;  /* errno / GetLastError saved across foreign calls */
    struct stack regs, binds, ctl, dx;
    unsigned nhandles;
    value handles[THREAD_HANDLES];
    value trap_args[3];
    struct region small, medium, conses;
    unsigned float_traps;
    /* While any unwind-protect cleanup runs, safepoints leave interrupts
     * and finalizers pending. */
    size_t cleanup_depth;
    int exit_code;
#ifdef __EMSCRIPTEN__
    unsigned polls;         /* safepoints passed, for REENTER in interp.c */
#endif
    int interrupt_hold;     /* resumer holds interrupt deferral across a fiber switch */
    /* Per-frame SO_RCVTIMEO deadlines carried across interrupted socket reads
     * that resume without unwinding past their calling frame. */
#define THREAD_READ_DEADLINES 8
    struct read_deadline {
        int64_t fp_offset;
        const unsigned char *pc;
        long fd;
        int64_t rcvtimeo;
        int64_t deadline;
    } read_deadlines[THREAD_READ_DEADLINES];
    /* The last characters found in non-ASCII strings, most recent first,
     * as (string, layout, character index, byte offset), where layout is
     * the string's layout word when it was found; a string of 0 is unused. */
    struct string_position {
        value string, layout;
        size_t character, offset;
    } string_cache[2];
#ifdef MISER_JIT
    int jit_inhibited;          /* dynamic extent of WITHOUT-JIT */
    /* Where the thread counts toward compiling a loop or a function and
     * then finds its code. A site that loses its place counts again. */
    struct jit_site (*sites)[2];
    unsigned site_sets;
    unsigned site_losses;       /* sites of use displaced since the table grew */
    /* Direct callees by template, for call sites that have several. */
    struct native_code *jit_callees[JIT_CALLEES];
    struct jit_continuation jit_resume;
    uintptr_t jit_next;         /* a side exit's successor, or zero */
    struct call_site *jit_site; /* of the last call that left native code for C */
    /* Recent native returns, the newest at the byte offset jit_head. If
     * that isn't for the current frame, it returns by way of the ordinary
     * bytecode offset in its header. */
    struct jit_return jit_returns[JIT_DEPTH];
    unsigned jit_head;
    uint64_t jit_entries;
#endif
    /* The thread's values of special variables, by thread-local index,
     * with tls_words of them committed. */
    value *tls;
    size_t tls_words;
    struct thread *next;           /* in vm.threads */
    int state;
    int id;
    int joining;
    int foreign;                   /* C made it, and a callback attached it */
    void *os_thread;               /* to join it, or 0 for the main and foreign threads */
    /* Scratch for a sampling stop, not GC roots. */
    value sampled_fn;              /* last saved function at the request, or 0 if none */
    int64_t sample_us;             /* request time, then delay to the poll */
    /* Fibers: the active stack, this thread's own main stack (created lazily),
     * the unmasked inherited hold and debugger lift depth of the active stack
     * (interrupt_hold above caches the effective hold for fast checks), and
     * the usable register stack size this thread started with. */
    struct fiber *fiber;
    struct fiber *main_fiber;
    int raw_hold;
    unsigned hold_lifted;
    size_t stack_bytes;
};

static inline int interrupts_deferred(const struct thread *th)
{
    return th->cleanup_depth > 0 || th->interrupt_hold > 0;
}

/* Suspended execution state of a fiber. Kept separate from struct thread so
 * thread hot fields and JIT layout assertions stay untouched. */
struct context {
    value *fp;
    value *sp;
    const unsigned char *pc;
    value *bsp;
    value *csp;
    value *dxp;
    struct stack regs, binds, ctl, dx;
    size_t cleanup_depth;
    unsigned float_traps;
    int64_t foreign_errno;
#ifdef MISER_JIT
    int jit_inhibited;
#endif
    int raw_hold;
    unsigned hold_lifted;
    unsigned nread_deadlines;
    struct read_deadline *read_deadlines; /* NULL unless nread_deadlines > 0 */
};

/* Owning thread id (bits 8..39), active-on-call-chain flag (bit 7), and
 * MISER_STACK_STATE_* (bits 0..6) share one atomic word. */
#define FIBER_META_STATE_MASK 0x7Fu

static inline int fiber_meta_state(uint64_t meta)
{
    return (int)(meta & FIBER_META_STATE_MASK);
}

/* A VM fiber backing a MISER_WIDETAG_STACK object. Owned by one OS thread id
 * at a time. Live fibers sit on vm.fibers so GC can reclaim unreachable parked
 * fibers and sweep dead ones under stop-the-world. */
struct fiber {
    _Atomic uint64_t meta;  /* fiber_meta_pack(owner_id, state, active) */
    int main;
    int own_defer;          /* deferral (0/1/2) held by this fiber while parked in a call */
    struct fiber *caller;   /* active call-stack caller on owning thread, or NULL */
    int dirty;              /* suspended since the last collection */
    size_t stack_bytes;     /* requested register stack size for NEW, or 0 */
    size_t charged_bytes;   /* off-heap stack bytes counted in vm.heap.parked_stack_bytes */
    value fn;               /* entry function (NEW) or saved th->fn (SUSPENDED) */
    value object;           /* MISER_WIDETAG_STACK heap wrapper (weak on sweep) */
    struct context context;
    struct fiber *prev, *next;
};

/* Heap memory. An object is old once a collection has marked it, and young
 * until then. Its mark stays set until a major collection clears them all,
 * so a minor collection, which leaves old objects alone, must find the
 * young objects that old ones refer to. The write barrier dirties a card
 * for each store into an old object, and a minor collection traces from
 * the old objects on dirty cards. No card is dirty after a collection,
 * since nothing young is left. */

enum { BLOCK_OBJECTS, BLOCK_CONSES };

struct block {
    /* First, in a cache line of their own, which is all that a minor
     * collection reads of a block with no stores. */
    atomic_uchar cards[CARDS_PER_BLOCK];         /* stores into the objects that start in each */
    struct block *next;           /* in a list of blocks with free lines, or of recent blocks */
    unsigned char kind;
    unsigned char released;       /* pages decommitted since last used */
    unsigned char recent;         /* allocated from since the last collection */
    unsigned short marked;        /* lines that were marked when a collection last swept it */
    unsigned char lines[LINES_PER_BLOCK];        /* line marks */
    uint64_t marks[GRANULES_PER_BLOCK / 64];     /* a mark bit per word */
};

_Static_assert(BLOCK_BYTES / 4096 <= 8 * sizeof(((struct block *)0)->released),
               "released page mask fits");

#define FIRST_LINE ((sizeof(struct block) + LINE_BYTES - 1) / LINE_BYTES)

static inline struct block *block_of(const void *p)
{
    return (struct block *)((uintptr_t)p & ~(uintptr_t)(BLOCK_BYTES - 1));
}

/* A contiguous run of blocks from one OS reservation, at most 64. */
struct chunk {
    struct chunk *next;
    char *base;
    size_t bytes;
    unsigned nblocks;
    uint64_t free;      /* bit i: block i is unused */
    uint64_t warm;      /* bit i: unused block i is still committed */
};

/* The prefix of a large object, which has its own reservation. Its cards
 * come before the prefix, one for each CARD_BYTES of the object, the
 * first of them last, so that a store finds its card without reading
 * the prefix. */
struct large {
    struct large *next;
    size_t bytes;                 /* the whole reservation */
    size_t cards;                 /* the bytes of it before this prefix */
    unsigned char mark;
    atomic_uchar dirty;           /* whether any card is */
};

_Static_assert(sizeof(struct large) % WORD_BYTES == 0, "large objects start on a word boundary");

static inline atomic_uchar *large_card(struct large *l, size_t word)
{
    return (atomic_uchar *)l - 1 - word / (MISER_CARD_BYTES / WORD_BYTES);
}

struct heap {
    struct chunk *chunks;
    struct block *partial[2];     /* blocks with free lines, by kind */
    struct block *small_partial;  /* partial object blocks skipped for medium holes */
    struct block *recent;         /* blocks allocated from since the last collection */
    struct large *large;          /* the newest first */
    struct large *old_large;      /* the newest that a collection has seen */
    size_t allocated;             /* bytes handed out since the last collection */
    uint64_t total_allocated;     /* bytes handed out before it */
    size_t threshold;             /* collect when allocated reaches this */
    size_t growth;                /* bytes the heap may grow by between major collections */
    /* Of them, the lines and large objects that minor collections have
     * kept since the last major one: not what they marked, since a line
     * with one survivor is of no more use than a full one. */
    size_t promoted;
    size_t live;                  /* bytes marked by the last major collection */
    size_t survived;              /* and by minor collections since */
    size_t warm_blocks;           /* unused blocks kept committed */
    unsigned long collections;
    unsigned long minor_collections;
    /* After a minor collection that kept most of what it looked at, none
     * runs until minor_wait more bytes are allocated: minor_backoff growth
     * periods, twice as many each time that happens again. */
    size_t minor_wait;
    unsigned minor_backoff;
    int64_t gc_time;              /* microseconds spent collecting */
    int64_t period_time;          /* of them, since the last major collection */
    int64_t last_gc;              /* when the last major collection finished */
    unsigned scale;               /* growth in half-lives, 1 or 2 */
    int verbose;                  /* print a line about each collection */
    int stress;                   /* collect at every allocation */
    /* Debugging: collect whenever this many bytes are allocated, if not
     * 0, and check the write barrier at each collection. */
    size_t fixed_threshold;
    int verify;
    size_t parked_stack_bytes;
    size_t parked_stack_threshold;
};

/* The loaded image. */
struct image {
    char *base;                   /* where the object segment is mapped */
    int copied;                   /* if it was read into memory instead */
    long backing_fd;              /* kept until unmapping, or 0 */
    uint64_t preferred_base;      /* where it was meant to be, and saving puts it */
    size_t objects_bytes;
    size_t conses_offset;
    size_t conses_bytes;
    size_t span;                  /* bytes from base to the end of the conses */
    const uint32_t *starts;       /* the object-start table */
    size_t starts_count;
    void *starts_map;
    size_t starts_map_bytes;
    const unsigned char *cold;    /* the cold section */
    size_t cold_bytes;
    void *cold_map;
    size_t cold_map_bytes;
    size_t cards_count;
    atomic_uchar *cards;          /* one per CARD_BYTES of the span */
    size_t cards_bytes;
    unsigned long relocations;
    size_t control_stack_bytes;   /* the main thread's, or 0 for the default */
};

#if defined(__EMSCRIPTEN__)
#define DX_SLOT_SHIFT 17
#define DX_ARENA_MAX_SLOTS 8
#elif UINTPTR_MAX <= UINT32_MAX
#define DX_SLOT_SHIFT 17
#define DX_ARENA_MAX_SLOTS 256
#else
#define DX_SLOT_SHIFT 18
#define DX_ARENA_MAX_SLOTS 16384
#endif
#define DX_SLOT_BYTES ((size_t)1 << DX_SLOT_SHIFT)

struct dx_slot {
    struct thread *thread;  /* non-NULL when active on this thread */
    struct fiber *fiber;    /* non-NULL when suspended in this fiber */
    int next_free;          /* freelist or retired link, or -1 */
    atomic_uchar written;   /* an object here was stored into since the last collection */
};

/* One contiguous reservation holds every DX stack for the life of the VM so
 * heap pointers never fall inside it and stale pointers into freed slots are
 * rejected in O(1) without touching unmapped memory. */
struct dx_arena {
    uintptr_t base;
    size_t bytes;
    size_t nslots;
    size_t used;
    struct dx_slot *slots;
    int free_head;
    int retired_head;
    int initialized;
};

/* Process-wide state, shared by every thread. */
struct vm {
    value roots[MISER_ROOT_COUNT];
    value nil;
    value t;
    value safepoint;              /* the template safepoint traps return through */
    struct heap heap;
    struct image image;
    char **argv;                  /* the command line, as OS-COMMAND-LINE returns it */
    int argc;
    int first_argument;           /* the index in argv of the program's first argument */
    struct thread *threads;
    unsigned tls_count;           /* thread-local indices given out */
    size_t tls_words;             /* words of each thread's tls committed */
    /* The world lock guards the threads, the heap's blocks, and the
     * following; world_changed is broadcast when they change. */
    void *world, *world_changed;
#define STRING_LOCK_BITS 6
#define STRING_LOCKS (1 << STRING_LOCK_BITS)
    void *string_locks[STRING_LOCKS]; /* striped locks for string mutations */
    /* A version for each lock, odd while a thread that holds it changes a
     * string, each in a cache line of its own. */
    struct {
        value number;
        char pad[128 - sizeof(value)];
    } string_versions[STRING_LOCKS];
    int stopping;                 /* a thread is stopping the world */
    unsigned running;             /* threads in THREAD_RUNNING */
    int last_thread_id;
    size_t stack_bytes;           /* the main thread's, and foreign threads' too */
    value *callbacks;             /* the functions that foreign callbacks call */
    size_t callback_count, callback_capacity;
    void *callback_list;          /* the callbacks, which ffi.c frees */
    struct fiber *fibers;         /* live fibers, guarded by world_lock / STW */
    struct dx_arena dx_arena;     /* contiguous reservation for all DX stacks */
#ifdef MISER_JIT
    int jit_enabled;            /* changed only with the world stopped */
    unsigned jit_callee_threshold;  /* JIT_CALLEE_THRESHOLD but for the C tests */
    struct native_code **jit;
    _Atomic(struct method_site *) method_sites;
    size_t njit, jit_capacity, jit_hand, jit_code_bytes;
    /* The code for calls, returns, and the write barrier, shared by all
     * blocks. */
    struct {
        void *code;
        uintptr_t call_global, call, return_one, return_values, remember, remember_cons;
    } jit_shared;
    uint32_t *jit_table;        /* open-addressed pc -> index + 1 */
    size_t jit_table_mask;
    uint64_t jit_compilations, jit_evictions;
#endif
};

extern struct vm vm;

#ifdef MISER_PROFILE_IMAGE
/* Record a store into the image (image.c). */
void image_profile_write(const void *p);
#endif

/* The pointer may be outside the image, so subtract unsigned addresses. */
static inline size_t image_offset(const void *p)
{
    return (uintptr_t)p - (uintptr_t)vm.image.base;
}

/* A symbol's thread-local index, 0 if it has none. */
#define TLS_INDEX_SHIFT (MISER_HEADER_INFO_SHIFT + MISER_TLS_INDEX_SHIFT)

static inline unsigned tls_index(value symbol)
{
    return (unsigned)(word_load(obj(symbol)) >> TLS_INDEX_SHIFT);
}

/* The cell of a special variable's value in thread th: its innermost
 * binding there, or else its global value. */
static inline value *special_cell(const struct thread *th, value symbol)
{
    unsigned i = tls_index(symbol);

    return i && th->tls[i] != MISER_NO_BINDING_MARKER ? &th->tls[i]
                                                      : &obj(symbol)[MISER_SYMBOL_VALUE];
}

static inline int in_image(const void *p)
{
    return image_offset(p) < vm.image.span;
}

static inline int in_dx_arena(const void *p)
{
    return (uintptr_t)p - vm.dx_arena.base < vm.dx_arena.bytes;
}

static inline struct dx_slot *dx_slot_of(const void *p)
{
    return &vm.dx_arena.slots[((uintptr_t)p - vm.dx_arena.base) >> DX_SLOT_SHIFT];
}

static inline int in_dx_active(const struct stack *dx, const value *dxp, const void *p)
{
    return (uintptr_t)p - (uintptr_t)dx->base < (uintptr_t)dxp - (uintptr_t)dx->base;
}

/* The write barrier records the stores that a collection must know of to
 * find pointers into the heap without reading clean image pages, and young
 * objects without tracing old ones: the stores into the image, into old
 * objects, and into objects on DX stacks. An image card is in one of
 * these states; a heap card is clean or dirty. */
enum {
    CARD_CLEAN,
    CARD_REFERS,        /* holds pointers into the heap, all to old objects */
    CARD_DIRTY          /* stored into since the last collection */
};

/* The card of a word of the image. */
static inline atomic_uchar *image_card(const value *slot)
{
    return &vm.image.cards[image_offset(slot) >> CARD_SHIFT];
}

/* The card of an object in a block, which starts at p. */
static inline atomic_uchar *block_card(const value *p)
{
    return &block_of(p)->cards[((uintptr_t)p >> CARD_SHIFT) % CARDS_PER_BLOCK];
}

/* Whether the object in a block that starts at p is old. Allocation only
 * uses lines with no mark, and an old object's lines are all marked. */
static inline int block_old(const value *p)
{
    return block_of(p)->lines[(uintptr_t)p % BLOCK_BYTES >> LINE_SHIFT] != 0;
}

/* Record a store into the object in a block that starts at p, if it is
 * old. A young one that survives is traced whole anyway, and its stores
 * would have a minor collection trace its old neighbors for nothing. */
static inline void dirty_block_card(const value *p)
{
    if (block_old(p)) {
        atomic_store_explicit(block_card(p), CARD_DIRTY, memory_order_relaxed);
    }
}

static inline void dirty_image_card(const value *slot)
{
#ifdef MISER_PROFILE_IMAGE
    image_profile_write(slot);
#endif
    atomic_store_explicit(image_card(slot), CARD_DIRTY, memory_order_relaxed);
}

/* A DX stack is a root while its thread runs. A collection otherwise
 * traces a suspended fiber's stacks only if something has changed them. */
static inline void dirty_dx_stack(const value *p)
{
    if (in_dx_arena(p)) {
        atomic_store_explicit(&dx_slot_of(p)->written, 1, memory_order_relaxed);
    }
}

/* After a store into the word at slot of the headered object at p. */
static inline void remember(const value *p, const value *slot)
{
    value header;

    if (in_image(slot)) {
        dirty_image_card(slot);
    } else if (!((header = word_load(p)) &
                 (HEADER_FLAG(MISER_FLAG_LARGE) | HEADER_FLAG(MISER_FLAG_DX)))) {
        dirty_block_card(p);
    } else if (header & HEADER_FLAG(MISER_FLAG_DX)) {
        dirty_dx_stack(p);
    } else {
        struct large *l = (struct large *)p - 1;

        if (l->mark) {
            atomic_store_explicit(large_card(l, (size_t)(slot - p)), CARD_DIRTY,
                                  memory_order_relaxed);
            atomic_store_explicit(&l->dirty, 1, memory_order_relaxed);
        }
    }
}

/* After a store into the word at slot of a cons, which has no header. */
static inline void remember_cons(const value *slot)
{
    if (in_image(slot)) {
        dirty_image_card(slot);
    } else if (in_dx_arena(slot)) {
        dirty_dx_stack(slot);
    } else {
        dirty_block_card(slot);
    }
}

/* Store v in word i of the headered object at p. Only a new object that
 * no collection can have seen yet may be filled without this. */
static inline void store(value *p, size_t i, value v)
{
    word_store(&p[i], v);
    remember(p, &p[i]);
}

static inline void store_cons(value *slot, value v)
{
    word_store(slot, v);
    remember_cons(slot);
}

/* Set a special variable's value in thread th. A thread-local cell is a
 * root and needs no barrier. */
static inline void set_special(const struct thread *th, value symbol, value v)
{
    value *cell = special_cell(th, symbol);

    word_store(cell, v);
    if (cell == &obj(symbol)[MISER_SYMBOL_VALUE]) {
        remember(obj(symbol), cell);
    }
}

/* Maximum size of a single object placed on a thread's DX stack;
 * larger objects fall back to the heap. */
#define DX_MAX_OBJECT_WORDS ((size_t)65536 / WORD_BYTES)

static inline int dx_eligible_widetag(unsigned widetag)
{
    return widetag != MISER_WIDETAG_WEAK_POINTER && widetag != MISER_WIDETAG_WEAK_VECTOR &&
           widetag != MISER_WIDETAG_TEMPLATE && widetag != MISER_WIDETAG_SYMBOL &&
           widetag != MISER_WIDETAG_FUNCTION_CELL && widetag != MISER_WIDETAG_STACK;
}

static inline void dx_restore(struct thread *th, value *to)
{
    if (to < th->dxp) {
        if (vm.heap.stress || vm.heap.verify) {
            memset(to, 0x5A, (size_t)(th->dxp - to) * WORD_BYTES);
        }
        th->dxp = to;
    }
}

/* Data vectors hold the elements of arrays. String buffers are the
 * only other objects with a widetag in this range. */
static inline int is_data_vector(value v)
{
    unsigned w = is_headered(v) ? widetag_of(v) : 0;

    return w >= MISER_WIDETAG_SIMPLE_VECTOR && w <= MISER_WIDETAG_DOUBLE_FLOAT_VECTOR &&
           w != MISER_WIDETAG_STRING_BUFFER;
}

/* Handles: values held by C code across an allocation. */
static inline void handle_push(struct thread *th, value v)
{
    th->handles[th->nhandles++] = v;
}

static inline void handle_pop(struct thread *th, unsigned n)
{
    th->nhandles -= n;
}

/* Templates. */

static inline value *template_of(value function)
{
    value *p = obj(function);

    return header_widetag(p[0]) == MISER_WIDETAG_CLOSURE
               ? obj(p[MISER_CLOSURE_TEMPLATE]) : p;
}

static inline value *template_constants(value *template)
{
    return template + MISER_TEMPLATE_FIXED_WORDS;
}

static inline const unsigned char *template_code(value *template)
{
    return (const unsigned char *)(template_constants(template) + header_info(template[0]));
}

static inline size_t template_frame_size(value *template)
{
    return (size_t)fixnum_value(template[MISER_TEMPLATE_FRAME_SIZE]);
}

static inline const value *specialization(const value *tp, size_t length)
{
    value flags = word_load(&tp[MISER_TEMPLATE_FLAGS]);

    if (is_type(flags, MISER_WIDETAG_SIMPLE_VECTOR) && header_length(word_load(obj(flags))) == length) {
        return obj(flags) + 1;
    }
    return NULL;
}

/* Arithmetic shortcuts must follow the live definition and respect
 * the handler's stack limit and debugger entry checks, even for tail calls. */
static inline value *arithmetic_target(value name, unsigned arity, size_t available)
{
    value f;
    const unsigned char *entry;

    if (!is_type(name, MISER_WIDETAG_SYMBOL)) {
        return NULL;
    }
    f = word_load(&obj(name)[MISER_SYMBOL_FUNCTION]);
    if (!is_type(f, MISER_WIDETAG_TEMPLATE) || template_frame_size(obj(f)) > available ||
        fixnum_value(obj(f)[MISER_TEMPLATE_BYTECODE_LENGTH]) <= 2) {
        return NULL;
    }
    entry = template_code(obj(f));
    return entry[0] == MISER_OP_ENTRY_EXACT && entry[1] == arity ? obj(f) : NULL;
}

/* The handler of an arithmetic trap, if a call would go straight to its
 * body: with no poll, debugger entry, or stack growth on the way. Set the
 * words available to its frame and to those of its tail calls. */
static inline value *trap_handler(struct thread *th, unsigned trap, unsigned arity,
                                  size_t *available)
{
    value vector = word_load(&vm.roots[MISER_ROOT_TRAP_VECTOR]);

    if (th->nread_deadlines || th->nhandles > THREAD_HANDLES - 2 ||
        atomic_load_explicit(&th->pending, memory_order_relaxed) ||
        th->regs.fast - th->sp < MISER_FRAME_HEADER_WORDS + 3 ||
        !is_type(vector, MISER_WIDETAG_SIMPLE_VECTOR) || trap >= header_length(obj(vector)[0])) {
        return NULL;
    }
    *available = (size_t)(th->regs.fast - th->sp) - MISER_FRAME_HEADER_WORDS;
    return arithmetic_target(word_load(&obj(vector)[1 + trap]), arity, *available);
}

/* Follow #(operation %binary) to #(*kinds* %complex-op i+ i- i* %float-op).
 * Neither the definition nor the kind table is a compile-time constant. */
static inline const value *arithmetic_path(const value *handler, size_t available,
                                           value *operation, value *kinds)
{
    const value *wrapper = specialization(handler, 2);
    const value *binary = wrapper ? arithmetic_target(word_load(&wrapper[1]), 3, available) : NULL;
    const value *path = binary ? specialization(binary, 6) : NULL;
    value name;

    if (!path) {
        return NULL;
    }
    name = word_load(path);
    if (!is_type(name, MISER_WIDETAG_SYMBOL)) {
        return NULL;
    }
    *operation = word_load(wrapper);
    *kinds = word_load(&obj(name)[MISER_SYMBOL_VALUE]);
    return is_type(*kinds, MISER_WIDETAG_S8_VECTOR) ? path : NULL;
}

/* Lower bound on the automatic collection threshold, in bytes. */
#define GC_MIN_THRESHOLD ((size_t)1024 * 1024)
/* The least that the heap may grow by between major collections: twice
 * that, so that the smallest heap has minor collections too. */
#define GC_MIN_GROWTH (2 * GC_MIN_THRESHOLD)

/* alloc.c */
void heap_init(void);
void heap_free(void);
/* Give a large object's reservation back to the system. */
void large_release(struct large *l);
value *alloc_slow(struct thread *th, size_t bytes);
value *alloc_cons_slow(struct thread *th);
/* Moving to another hole updates the collector's recent block list and
 * needs the world lock. Native fast paths can only use the current hole. */
static inline int region_room(struct region *r, size_t bytes)
{
    return r->limit - r->ptr >= bytes;
}
/* Whether alloc_raw can take bytes without a collection. */
int alloc_room(struct thread *th, size_t bytes);
/* Allocate words for an object with the header, which this marks as
 * large if it is; the other words are uninitialized. Return 0 if the
 * system has no memory. */
static inline value *alloc_raw(struct thread *th, size_t words, value header)
{
    size_t bytes;
    uintptr_t p = th->small.ptr;
    value *object;

    if (words > SIZE_MAX / WORD_BYTES) {
        return 0;
    }
    bytes = words * WORD_BYTES;
    if (bytes >= MISER_LARGE_OBJECT_BYTES) {
        object = alloc_slow(th, bytes);
        header |= HEADER_FLAG(MISER_FLAG_LARGE);
    } else if (th->small.limit - p >= bytes) {
        th->small.ptr = p + bytes;
        object = (value *)p;
    } else {
        object = alloc_slow(th, bytes);
    }
    if (object) {
        object[0] = header;
    }
    return object;
}

static inline value *try_alloc_cons(struct thread *th)
{
    uintptr_t p = th->conses.ptr;

    if (th->conses.limit - p < 2 * WORD_BYTES) {
        return NULL;
    }
    th->conses.ptr = p + 2 * WORD_BYTES;
    return (value *)p;
}

static inline value init_cons(value *cell, value a, value d)
{
    cell[0] = a;
    cell[1] = d;
    return tag_pointer(cell, MISER_CONS_LOWTAG);
}

value make_cons(struct thread *th, value car, value cdr);
value *dx_alloc_raw(struct thread *th, size_t words, value header);
value dx_make_cons(struct thread *th, value car, value cdr);
static inline value init_dx_cons(value *slot, value a, value d)
{
    slot[0] = 0;
    slot[1] = a;
    slot[2] = d;
    return tag_pointer(slot + 1, MISER_CONS_LOWTAG);
}
/* Allocate an object of the widetag with the header info, sized by its
 * layout, with tagged words NIL and other words zero; 0 on failure. A
 * string is an ASCII string of zero bytes. */
value alloc_object(struct thread *th, unsigned widetag, uint64_t info);
value dx_alloc_object(struct thread *th, unsigned widetag, uint64_t info);
/* Return the double as a flonum or a new boxed double; 0 on failure. */
value make_double(struct thread *th, double d);
static inline int room_to_box(struct thread *th)
{
    return region_room(&th->small, MISER_COMPLEX_DOUBLE_FLOAT_FIXED_WORDS * WORD_BYTES);
}

void heap_reset_regions(struct thread *th);

/* gc.c */
void gc_free(void);
/* The size in words of the headered object at p, header included. */
size_t object_words(const value *p);
/* Describe the words of the object at p that hold values. */
struct shape {
    uint32_t tagged;    /* bit i: word i (from 1) is tagged and strong */
    uint32_t weak;      /* bit i: word i is weak */
    size_t tail_start;  /* the tail's weak words [tail_start, weak_end) */
    size_t weak_end;    /* and strong words [weak_end, tail_end) */
    size_t tail_end;
    size_t words;
};
void object_shape(const value *p, struct shape *s);
/* object_shape for the object at p of an image, which must lie below
 * end: return 0 if its header is not one or it does not fit, as a
 * malformed image can have. */
int object_shape_within(const value *p, const value *end, struct shape *s);
/* The size in words of a new object of the widetag with the header
 * info, or 0 if the widetag is invalid or the object cannot fit. */
size_t layout_words(unsigned widetag, uint64_t info);
/* The bytes that a new object of the widetag with the info would take,
 * even an info too large for a header, at most 2^60, or 0 if the widetag
 * is not valid. */
uint64_t layout_bytes(unsigned widetag, uint64_t info);
/* Having stopped every other thread: collect when allocation is due for
 * it, the young objects alone unless the heap has grown as far as it may;
 * collect the whole heap; and do that giving unused pages back as well. */
void gc_collect_due(struct thread *th);
void gc_collect(struct thread *th);
void gc_collect_trim(struct thread *th);
/* The bytes of the heap that are committed: the blocks in use, less the
 * pages that a trim gave back, the unused blocks kept committed, and the
 * large objects. */
size_t heap_committed(void);
/* Collect, having stopped every other thread; if full, find the image
 * objects that nothing refers to as well, which weak objects then lose. */
void gc_collect_all(struct thread *th, int full);
#define ROOM_SUMMARY_WORDS 16
#define ROOM_DETAILED_WORDS (MISER_ROOM_CENSUS_OFFSET + 4 * (MISER_WIDETAG_COUNT + 1))
void gc_room_statistics(struct thread *th, value detailed, uint64_t *out);
/* WEAKEN-FROM-ROOTS: having stopped every other thread, clear the entries
 * of weak vectors for what the roots, with initial in place of the
 * initial function, do not reach, and then collect as gc_collect_all
 * does when full. Return 0, or -1 if memory runs out first. */
int gc_weaken_from_roots(struct thread *th, value initial);
int gc_is_live(value v);
/* Whether word i of an object of shape s is tagged and not weak. */
int strong_word(const struct shape *s, size_t i);
/* Collection and image saving share the handling of weak references.
 * The live predicate tells whether an object is reachable.
 * weak_trace makes live with keep the other half of each pair of the
 * weak vector p that survives with only one half live, and returns 1 if
 * keep made anything live. weak_clear clears the entries of the weak
 * pointer or weak vector p whose objects are dead: a broken weak pointer
 * holds the unbound marker, a dead element is NIL, and both words of a
 * dead pair are tombstones. The dead-entry count grows by the number of
 * entries cleared, and the link word becomes 0. */
int weak_trace(value *p, int (*live)(value), int (*keep)(value));
int weak_clear(value *p, int (*live)(value));
_Noreturn void vm_fatal(const char *message);

#ifdef MISER_JIT
/* Interpreter operations that cannot trigger a collection. */
value jit_callee(value f);
value jit_eql(value a, value b);
value jit_type_code(value v);
value jit_typep(value v, unsigned class);
int jit_step(struct thread *th, const unsigned char *pc, value acc);
int jit_vector_ref(value v, value index, struct thread *th);
int jit_vector_set(value v, value index, value x, struct thread *th);
int jit_replace_vector(struct thread *th, const value *args);

/* Include the low bits: an entry and its loop can be two bytes apart. */
static inline size_t jit_set_index(const struct thread *th, const unsigned char *pc)
{
    uintptr_t key = (uintptr_t)pc;

    return ((key >> 3) ^ (key >> 10) ^ (key << 4)) & (th->site_sets - 1);
}

/* Use a different hash for displaced sites. A change in bytecode size
 * can otherwise make three hot PCs compete for the same two slots. */
static inline size_t jit_secondary_index(const struct thread *th, const unsigned char *pc)
{
    return ((uintptr_t)pc * UINT64_C(0x9E3779B97F4A7C15) >> 32) & (th->site_sets - 1);
}

struct jit_site *jit_new_site(struct thread *th, const unsigned char *pc);

/* The site of pc, or else where a new one goes. Inserting can move the
 * table, so no site found earlier stays valid. */
static inline struct jit_site *jit_site(struct thread *th, const unsigned char *pc, int insert)
{
    struct jit_site *first = &th->sites[jit_set_index(th, pc)][0], *second;

    if (first->pc == pc) {
        return first;
    }
    second = &th->sites[jit_secondary_index(th, pc)][1];
    if (second->pc == pc) {
        return second;
    }
    return insert ? jit_new_site(th, pc) : first;
}

/* jit.c */
static inline int jit_enabled(const struct thread *th)
{
    return vm.jit_enabled && !th->jit_inhibited;
}

static inline struct jit_return *newest_return(struct thread *th)
{
    return (struct jit_return *)((char *)th->jit_returns + th->jit_head);
}

/* Return through the interpreter from every frame now on the stack. No
 * return gets past an entry that names no frame. */
static inline void jit_forget_returns(struct thread *th)
{
    newest_return(th)->fp = NULL;
    th->jit_resume.pc = NULL;
}

/* A zero span selects a function body after argument setup, not a loop. */
void jit_run(struct thread *th, value *tp, size_t bytes);
void jit_resume(struct thread *th);
uintptr_t jit_landing(struct thread *th, value fn, size_t pc);
int jit_land(struct thread *th);
void jit_return_to(struct thread *th, const value *fp);
uintptr_t jit_exit(struct thread *th, value point);     /* interp.c */
void jit_sweep(int all, size_t live_bytes);
void jit_clear_stack(struct thread *th, value *high);
void jit_clear_context(struct context *c, value *high);
int jit_prim(struct thread *th, unsigned prim, const value *args, value *result);
#endif

/* interp.c */
/* Index of the selected jump, or count for the fall-through path. */
unsigned switch_index(value key, value selector, unsigned count);
/* The widetag for a class represented by one object kind, else zero. */
unsigned class_widetag(unsigned class);
int fixnum_arithmetic(unsigned op, value a, value b, value *result);
/* Slots of an instance of NAME (including inherited layouts) with at
 * least NEED accessible slots, or NULL. Pass zero for a type test. */
value *structure_slots(value v, value name, size_t need);
/* Where STRUCTURE_SLOTS last found NAME among the inherited layouts, or -1. */
int structure_place(value name);
/* Collect an even COUNT of keyword arguments, returning the index of
 * the first unrecognized key, or COUNT if the arguments are valid. */
size_t collect_keywords(const value *args, size_t count, const value *keys, size_t nkeys,
                        int allow, value *values);
/* Set up a thread and list it in the given state; thread_init lists it
 * as running, for the thread that calls it. */
int thread_setup(struct thread *th, size_t stack_bytes, int state);
int thread_init(struct thread *th, size_t stack_bytes);
/* Free what a thread uses, leaving it listed. */
void thread_release(struct thread *th);
void thread_free(struct thread *th);
/* Make the template that traps at safepoints return through, if there is
 * none yet; return 0, or -1 if memory runs out. */
int make_safepoint(struct thread *th);
void thread_reset(struct thread *th);
/* Call the function f with the arguments from a fresh base frame and
 * run until it returns (VM_RETURNED) or the program exits. */
int vm_call(struct thread *th, value f, unsigned nargs, const value *args);
/* Call f as vm_call does, from a foreign function that FOREIGN-CALL called
 * on this thread, with the nargs arguments that argument(th, i, &x, data)
 * makes, returning PRIM_OK or a trap, and set *result to its value. Exits
 * cannot leave f, and the registers of the caller of FOREIGN-CALL are kept,
 * except mv_count, the number of f's values. */
int vm_callback(struct thread *th, value f, unsigned nargs,
                int (*argument)(struct thread *th, unsigned i, value *x, void *data), void *data,
                value *result);
/* The thread that last called vm_call on this system thread, or 0. */
struct thread *vm_current_thread(void);
void vm_set_current_thread(struct thread *th);
/* The function in the trap vector for the trap, or NIL. */
value vm_trap_handler(unsigned trapno);
/* Reserve a stack of the given bytes, reserve zone, and commit/trim step;
 * return 0, or -1 if there is no address space. */
int stack_init_step(struct stack *s, size_t bytes, size_t reserve, size_t step);
/* Release the memory of s, if it has any, and clear it. */
void stack_free(struct stack *s);
/* DX stack arena management (interp.c). */
void dx_stack_alloc_locked(struct stack *s, size_t step, struct thread *th, struct fiber *f);
void dx_stack_detach_locked(const struct stack *s);
void dx_stack_free_locked(struct stack *s);
void dx_stack_free(struct stack *s);
void dx_arena_recycle(void);
/* Unwind special bindings on th back to to. */
void unbind_to(struct thread *th, value *to);
/* The template or closure that calling f runs, or 0 if f is not callable
 * or names an undefined function. */
value defined_callable(value f);
enum { STACK_OK, STACK_OVERFLOW, STACK_EXHAUSTED, STACK_NO_MEMORY };
/* Make the count words of s from from usable, committing them. Return
 * STACK_OVERFLOW if they pass the limit, which opens the reserve
 * zone, STACK_EXHAUSTED if they cannot be reached at all, or
 * STACK_NO_MEMORY if the system has no memory for them. */
int stack_reach(struct stack *s, value *from, size_t count);
/* Highest word reachable by returning to any caller frame on regs. */
value *stack_high_water(const struct stack *regs, value *fp, value *sp);
/* Return the committed words of s well above top to the system. */
void stack_trim(struct stack *s, value *top);
int float_trap(double result, double x, double y, int division, unsigned mask);

/* fiber.c */
void context_free(struct context *c);
void context_free_locked(struct context *c);
/* Committed off-heap stack bytes to charge against vm.heap.parked_stack_bytes. */
size_t fiber_charge_bytes(const struct fiber *f);
/* Update f->charged_bytes and vm.heap.parked_stack_bytes (0 refunds);
 * caller holds world_lock or STW. */
void fiber_update_charge_locked(struct fiber *f, size_t bytes);
/* Recompute inherited interrupt holds along th's active caller chain. */
void fiber_recompute_holds(struct thread *th);
/* Detach th's fibers under world_lock() before th leaves the STW set;
 * any suspended main stacks are moved to *orphan to free after unlocking. */
void fiber_thread_detach(struct thread *th, struct context *orphan);
void fibers_free(void);
int fiber_prim(struct thread *th, unsigned prim, value *args, value *result);

/* Only these bits may be set in a tagged unsigned byte. Testing the
 * complement checks both the fixnum tag and the range, including sign. */
static inline value unsigned_byte_mask(unsigned class)
{
    switch (class) {
    case MISER_CLASS_U8:  return make_fixnum(UINT8_MAX);
    case MISER_CLASS_U16: return make_fixnum(UINT16_MAX);
    case MISER_CLASS_U32: return make_fixnum(UINT32_MAX);
    default:              return 0;
    }
}

/* A bignum is in signed base 2^64. The upper half of U64 has a second,
 * zero digit to distinguish it from a negative one-digit integer. */
static inline int integer_word(value x, int sign, uint64_t *bits)
{
    if (is_fixnum(x)) {
        *bits = (uint64_t)fixnum_value(x);
        return sign || !(*bits & SIGN_BIT);
    }
    if (is_type(x, MISER_WIDETAG_BIGNUM)) {
        const value *p = obj(x);
        size_t n = header_length(p[0]);

        if (n == 1 || (n == 2 && !sign && !p[2])) {
            *bits = p[1];
            return n == 2 || sign || !(*bits & SIGN_BIT);
        }
    }
    return 0;
}

/* SET-AREF1 leaves its result in ACC. Only omit that result if the
 * following instruction unconditionally replaces it. */
static inline int discards_acc(unsigned op)
{
    return op == MISER_OP_LDA || op == MISER_OP_LDA_CONST || op == MISER_OP_LDA_FIXNUM ||
           op == MISER_OP_LDA_NIL || op == MISER_OP_LDA_T || op == MISER_OP_LD_ADDI ||
           op == MISER_OP_LD_RETURN;
}

static inline unsigned word_operation(unsigned op)
{
    switch (op) {
    case MISER_OP_ADD_WORD: return MISER_OP_ADD;
    case MISER_OP_SUB_WORD: return MISER_OP_SUB;
    case MISER_OP_MUL_WORD: return MISER_OP_MUL;
    case MISER_OP_LOGAND_WORD: return MISER_OP_LOGAND;
    case MISER_OP_LOGIOR_WORD: return MISER_OP_LOGIOR;
    case MISER_OP_LOGXOR_WORD: return MISER_OP_LOGXOR;
    default: return 0;
    }
}

struct word_map {
    unsigned op, tag, right, index, dest, dest_index;
};

/* After the first AREF1: STLD-ARG tmp j; AREF1 b; OP-WORD tmp class;
 * SET-AREF1 dest k. STLD-ARG, unlike STLD, certifies the last use of tmp. */
#define WORD_MAP_BYTES 11
static inline int decode_word_map(const unsigned char *p, struct word_map *map)
{
    if (p[0] != MISER_OP_STLD_ARG || p[3] != MISER_OP_AREF1) {
        return 0;
    }
    map->op = word_operation(p[5]);
    if (!map->op || p[6] != p[1] || (p[7] != MISER_CLASS_S64 && p[7] != MISER_CLASS_U64) ||
        p[8] != MISER_OP_SET_AREF1 || !discards_acc(p[WORD_MAP_BYTES])) {
        return 0;
    }
    map->tag = p[7] == MISER_CLASS_S64 ? MISER_WIDETAG_S64_VECTOR : MISER_WIDETAG_U64_VECTOR;
    map->right = p[4];
    map->index = p[2];
    map->dest = p[9];
    map->dest_index = p[10];
    return p[1] != map->index && p[1] != map->right && p[1] != map->dest && p[1] != map->dest_index;
}

int word_handler(struct thread *th, unsigned op);

/* A step consumes the previous result, unlike a fused load. */
static inline int float_step(unsigned op, int single)
{
    return single ? op >= MISER_OP_ADD_F32 && op <= MISER_OP_MUL_RIGHT_F32
                  : op >= MISER_OP_ADD_F64 && op <= MISER_OP_MUL_RIGHT_F64;
}

static inline int register_on_right(unsigned op)
{
    return (op >= MISER_OP_ADD_RIGHT_F32 && op <= MISER_OP_MUL_RIGHT_F32) ||
           (op >= MISER_OP_ADD_RIGHT_F64 && op <= MISER_OP_MUL_RIGHT_F64);
}

/* Use the ordinary instruction's identity for traps as well as arithmetic. */
static inline unsigned float_operation(unsigned op)
{
    switch (op) {
    case MISER_OP_SUB_F32: case MISER_OP_SUB_RIGHT_F32:
    case MISER_OP_SUB_F64: case MISER_OP_SUB_RIGHT_F64:
        return MISER_OP_SUB;
    case MISER_OP_MUL_F32: case MISER_OP_MUL_RIGHT_F32:
    case MISER_OP_MUL_F64: case MISER_OP_MUL_RIGHT_F64:
        return MISER_OP_MUL;
    case MISER_OP_ADD_F32: case MISER_OP_ADD_RIGHT_F32: case MISER_OP_LD_ADD_F32:
    case MISER_OP_ADD_F64: case MISER_OP_ADD_RIGHT_F64: case MISER_OP_LD_ADD_F64:
        return MISER_OP_ADD;
    default:
        return op;
    }
}

/* prim.c */
#define PRIM_OK (-1)
#define PRIM_EXIT (-2)
/* SWITCH-STACK changed the thread's stacks and registers: the interpreter
 * reloads them instead of taking a return value in *result. */
#define PRIM_SWITCH (-3)
extern const unsigned char prim_arg_counts[];
/* Run primitive prim; return PRIM_OK with the result in *result,
 * PRIM_EXIT, or a trap number with its arguments in th->trap_args. */
int prim_call(struct thread *th, unsigned prim, value *args, value *result);
int prim_type_error(struct thread *th, value datum, unsigned class);
int prim_heap_error(struct thread *th, uint64_t bytes);
/* Trap INDEX-OUT-OF-BOUNDS: index is not an index of object, whose
 * indices are below limit. */
int prim_index_error(struct thread *th, value object, value index, uint64_t limit);
/* Check that start and end are fixnums with 0 <= start <= end <= n, or
 * trap INDEX-OUT-OF-BOUNDS for object. */
int prim_check_range(struct thread *th, value object, value start, value end, size_t n);
int prim_numeric_error(struct thread *th, int trap, unsigned prim, value a, value b);
/* Numeric dispatchers are called through prim_call, which roots their arguments. */
int integer_prim(struct thread *th, unsigned prim, value *args, value *result);
int float_prim(struct thread *th, unsigned prim, value *args, value *result);
/* A float or a fixnum in the exact integer range of a double. */
int comparison_double(value v, double *d);
/* A guarded shortcut for the Lisp handler of GENERIC-ADD, SUB, or MUL
 * when either operand is a real or complex float. Return zero to run the
 * actual handler. This neither collects nor calls Lisp. */
value float_dispatch(struct thread *th, unsigned trap, value a, value b);
/* Make the integer x, a fixnum or a bignum, in *result; return PRIM_OK or
 * a trap. */
int integer_from_s64(struct thread *th, int64_t x, value *result);
int integer_from_u64(struct thread *th, uint64_t x, value *result);
static inline unsigned string_lock_index(value s)
{
    return (unsigned)((((uint64_t)(uintptr_t)object_address(s) >> 3) *
                       UINT64_C(0x9E3779B97F4A7C15)) >>
                      (64 - STRING_LOCK_BITS));
}

static inline void *string_mutex(value s)
{
    return vm.string_locks[string_lock_index(s)];
}

/* A store in a string goes between these, with its mutex held. */
static inline void string_write_begin(value s)
{
    value *version = &vm.string_versions[string_lock_index(s)].number;

    atomic_store_explicit((_Atomic value *)version, word_load(version) + 1, memory_order_relaxed);
    atomic_thread_fence(memory_order_release);
}

static inline void string_write_end(value s)
{
    value *version = &vm.string_versions[string_lock_index(s)].number;

    word_store(version, word_load(version) + 1);
}

/* One or two strings that a thread reads while others may change them, the
 * versions of their mutexes, and how often it has tried. */
struct string_reads {
    value a, b, version_a, version_b;
    unsigned tries;
};

void start_reading(struct string_reads *r);
int finish_reading(struct string_reads *r);

/* Bits 0..29 of a string's layout fixnum count same-width writes; bits 30..60
 * count character-boundary changes. Cached offsets depend only on the latter. */
#define STRING_WRITE_BITS 30
#define STRING_WRITE_MASK ((INT64_C(1) << STRING_WRITE_BITS) - 1)

static inline value string_layout_key(value layout)
{
    if (layout == vm.nil) {
        return make_fixnum(0);
    }
    if (is_fixnum(layout) && fixnum_value(layout) >= 0) {
        return make_fixnum(fixnum_value(layout) >> STRING_WRITE_BITS);
    }
    return layout;
}

/* True if an inline string moved to a string buffer after holder was read. */
static inline int inline_string_moved(value object, value holder)
{
    if (object != holder || !is_type(object, MISER_WIDETAG_STRING)) {
        return 0;
    }
    atomic_thread_fence(memory_order_acquire);
    return (word_load(obj(object)) & HEADER_FLAG(MISER_FLAG_INDIRECT)) != 0;
}

/* A consistent snapshot of a string's backing storage and metadata. */
struct string_view {
    const unsigned char *bytes;
    const value *index_slot;
    size_t length;
    value holder;
    value layout;
    int ascii;
};
void string_snapshot(value s, struct string_view *view);
const unsigned char *held_string_bytes(value s, size_t *bytes, value *holder);
/* The UTF-8 bytes of a string, and their number in *bytes. */
const unsigned char *string_bytes(value s, size_t *bytes);
/* The length of the UTF-8 sequence that starts with byte, and the code of
 * the character it encodes. */
size_t utf8_length(unsigned byte);
uint32_t utf8_decode_bounded(const unsigned char *s, size_t avail);
/* The byte offset and the code of character i of a string, which must
 * exist. */
size_t string_view_offset(struct thread *th, value s, const struct string_view *view, size_t i);
uint32_t string_char(struct thread *th, value s, size_t i);
/* Remember that character i of the string s starts at byte offset, as
 * after a store into s. */
void string_remember_layout(struct thread *th, value s, value layout, size_t i, size_t offset);
/* The layout word of a non-ASCII string identifies the byte offsets of
 * its characters. It holds NIL or a layout number. Changing the offsets
 * invalidates cached positions by storing a new number. */
value string_layout(value s);

/* array.c */
/* A simple or numeric vector with a valid index. As an unsigned word a
 * negative fixnum exceeds every vector length. */
static inline unsigned indexed_widetag(value v, value index)
{
    if (is_headered(v) && is_fixnum(index)) {
        value h = word_load(obj(v));
        unsigned w = header_widetag(h);

        if ((w == MISER_WIDETAG_SIMPLE_VECTOR ||
             (w >= MISER_WIDETAG_U8_VECTOR && w <= MISER_WIDETAG_DOUBLE_FLOAT_VECTOR)) &&
            index < header_info(h) << MISER_FIXNUM_TAG_BITS) {
            return w;
        }
    }
    return 0;
}

/* Numeric vectors and unaligned foreign loads share the same little-endian
 * representation. Use constant-size copies, not casts through typed pointers.
 * On a miss leave *result untouched: it may be a callback argument on
 * the register stack when boxing the element triggers a collection. */
static inline int immediate_element(unsigned w, const unsigned char *data, size_t i, value *result)
{
    value v;

    switch (w) {
#define INTEGER_CASE(tag, type)                                            \
    case MISER_WIDETAG_##tag##_VECTOR: {                                   \
        type x;                                                            \
        memcpy(&x, data + i * sizeof x, sizeof x);                         \
        v = make_fixnum(x);                                                \
        break;                                                             \
    }
    INTEGER_CASE(U8, uint8_t)
    INTEGER_CASE(S8, int8_t)
    INTEGER_CASE(U16, uint16_t)
    INTEGER_CASE(S16, int16_t)
    INTEGER_CASE(U32, uint32_t)
    INTEGER_CASE(S32, int32_t)
#undef INTEGER_CASE
    case MISER_WIDETAG_U64_VECTOR: {
        uint64_t x;

        memcpy(&x, data + i * sizeof x, sizeof x);
        if (x > MISER_MOST_POSITIVE_FIXNUM) {
            return 0;
        }
        v = make_fixnum((int64_t)x);
        break;
    }
    case MISER_WIDETAG_S64_VECTOR: {
        int64_t x;

        memcpy(&x, data + i * sizeof x, sizeof x);
        if (x < MISER_MOST_NEGATIVE_FIXNUM || x > (int64_t)MISER_MOST_POSITIVE_FIXNUM) {
            return 0;
        }
        v = make_fixnum(x);
        break;
    }
    case MISER_WIDETAG_SINGLE_FLOAT_VECTOR: {
        float x;

        memcpy(&x, data + i * sizeof x, sizeof x);
        v = make_single_float(x);
        break;
    }
    case MISER_WIDETAG_DOUBLE_FLOAT_VECTOR: {
        double x;

        memcpy(&x, data + i * sizeof x, sizeof x);
        v = flonum_encode(x);
        if (!v) {
            return 0;
        }
        break;
    }
    default:
        return 0;
    }
    *result = v;
    return 1;
}

/* Numeric element i of b, an 8- to 64-bit integer or float according to
 * widetag w, in *result; return PRIM_OK or a trap. */
int element_load(struct thread *th, unsigned w, const unsigned char *b, size_t i, value *result);
/* Store x at numeric element i of b; return 0 if it does not fit. */
int element_store(unsigned w, unsigned char *b, size_t i, value x);
/* No collection or change to the vector on failure. */
static inline int store_element(value v, value index, value x, int simple_only)
{
    unsigned w = indexed_widetag(v, index);
    size_t i = (size_t)(index >> MISER_FIXNUM_TAG_BITS);

    if (w == MISER_WIDETAG_SIMPLE_VECTOR) {
        store(obj(v), 1 + i, x);
        return 1;
    }
    return w && !simple_only && element_store(w, (unsigned char *)(obj(v) + 1), i, x);
}

/* General AREF1 and SET-AREF1, including displaced vectors. Return
 * PRIM_OK or a trap. */
int vector_ref(struct thread *th, value v, value index, value *result);
int vector_set(struct thread *th, value v, value index, value x);
int change_case(struct thread *th, value *args, value *result);
/* The primitives FILL-VECTOR and REPLACE-VECTOR. */
int fill_vector(struct thread *th, value *args, value *result);
int replace_vector(struct thread *th, value *args, value *result);
int compare_strings(struct thread *th, value *args, value *result);
int search_string(struct thread *th, value *args, value *result);
int encode_string(struct thread *th, value *args, value *result);
int bit_boole(struct thread *th, value *args, value *result);
/* A new string of the n bytes of text from the system, such as a file
 * name: valid UTF-8 is kept, and each other byte b becomes the lone
 * surrogate U+DC00 + b, as Python's surrogateescape does, except that
 * with OS_UTF16 the text is WTF-8, with lone surrogates of its own.
 * Return 0 if memory runs out. */
value make_string(struct thread *th, const char *text, size_t n);
/* The string as new UTF-8, which the caller frees, with each lone
 * surrogate U+DC80 to U+DCFF turned back into the byte it escapes,
 * unless OS_UTF16. Return 0 if it holds a zero character or memory
 * runs out. */
char *c_string(value s);
/* Find bytes start to end of object, a u8-vector, or also a string
 * unless the bytes are to be stored into, and the object they are in,
 * object or the string's buffer, in *holder; return PRIM_OK, or a trap. */
int byte_range(struct thread *th, value object, value start, value end, int into,
               unsigned char **bytes, size_t *length, value *holder);
/* Enter the safe state for a system call that uses bytes of holder,
 * keeping holder live, since meanwhile a store into a string can give it
 * another buffer and a collection can run; return PRIM_OK, or a trap if
 * the thread has no room for the handle. Leave it after the call. */
int enter_safe_holding(struct thread *th, value holder);
void leave_safe_holding(struct thread *th);
#define SAFE_BYTES_LOCAL 4096
/* Like byte_range, for a call that enters the safe state: copy the
 * bytes of a string into local or *copied first, since other threads can
 * store into it meanwhile. */
int prepare_safe_bytes(struct thread *th, value object, value start, value end, int into,
                       size_t max_length, unsigned char local[SAFE_BYTES_LOCAL],
                       unsigned char **bytes, size_t *length, value *holder,
                       unsigned char **copied);

/* thread.c */
static inline int thread_interrupted(const struct thread *th)
{
    return !interrupts_deferred(th) && (atomic_load(&th->pending) & PENDING_INTERRUPT) != 0;
}

/* Compute the next interruptible wait slice (at most 20 ms) before deadline
 * when has_deadline is nonzero. Return > 0 for the slice in microseconds,
 * 0 if the deadline has already passed, or os_interrupted_error() (< 0) if
 * the thread has a pending interrupt it can take. */
static inline int64_t interruptible_slice(const struct thread *th, int has_deadline,
                                          int64_t deadline)
{
    int64_t slice = 20000;

    if (thread_interrupted(th)) {
        return os_interrupted_error();
    }
    if (has_deadline) {
        int64_t rem = deadline - os_real_time();

        if (rem <= 0) {
            return 0;
        }
        if (rem < slice) {
            slice = rem;
        }
    }
    return slice;
}

int threads_init(void);
void threads_free(void);
void world_lock(void);
void world_unlock(void);
/* With the world lock held: wait while another thread stops the world;
 * stop the other threads, optionally sampling their saved functions and
 * timing their stops; and let them run again. */
void world_yield(struct thread *th);
void stop_world(struct thread *th);
void sample_world(struct thread *th);
void start_world(void);
/* Around a call that can block, after which the thread runs Lisp again
 * once the world is not stopped. */
void enter_safe(struct thread *th);
void leave_safe(struct thread *th);
/* At a safepoint with PENDING_STOP, having saved its registers. */
void safepoint_stop(struct thread *th);
/* OS-SLEEP: wait in the safe state for microseconds, or until the thread
 * has an interrupt that it can take, which wakes it as it wakes PARK. */
void thread_sleep(struct thread *th, int64_t microseconds);
int thread_prim(struct thread *th, unsigned prim, value *args, value *result);
/* Make a thread for the system thread that calls this, which C made, in
 * the safe state, and have it freed when that ends; return 0 if memory
 * runs out. */
struct thread *thread_attach(void);

/* ffi.c */
/* Run one of the primitives for foreign libraries, memory, and functions,
 * as prim_call. */
int ffi_prim(struct thread *th, unsigned prim, value *args, value *result);
/* Free the callbacks, as the VM is freed. */
void ffi_free(void);

/* sys.c */
/* Run one of the primitives for the operating system, as prim_call. */
int sys_prim(struct thread *th, unsigned prim, value *args, value *result);
#ifdef MISER_WORKER
/* Call the function of JavaScript's registry with this UTF-8 name, passing it
 * the UTF-8 argument. Return what it returned as new UTF-8, which the caller
 * frees, and its size in *bytes; or with *failed set, why there is none.
 * Return 0 if memory runs out. src/worker/library.js defines it. */
char *host_call(const unsigned char *name, size_t name_bytes, const unsigned char *argument,
                size_t argument_bytes, size_t *bytes, int *failed);
#endif

/* image.c */
/* Return the world file name as a new string, or 0 if memory runs out.
 * Try adding .mir only if name has no extension and names no file. */
char *image_world_name(const char *name);
/* Whether the program file open on fd holds an image in its container's
 * section or before a trailer at its end. If so, store the image's offset
 * in the file in *start. */
int image_embedded(long fd, uint64_t *start);
/* Whether the file open on fd holds, at offset start, an image that this
 * VM can load, checking its header and sections and the structure of its
 * objects in a mapping of its own; if not, store why not in why, of size
 * bytes. */
int image_check(long fd, uint64_t start, char *why, size_t bytes);
/* Relocate the image in the word-aligned buffer data, of size bytes, in
 * place to preferred base new_base, checking its header and objects; if
 * it cannot be rebased, store why not in why, of size bytes, and return
 * 0. */
int image_rebase(unsigned char *data, size_t size, uint64_t new_base, char *why, size_t bytes);
/* Load the image at offset start of the file open on fd, taking ownership
 * of fd even on failure. Return 0, or print why not, naming the file path,
 * and return -1. */
int image_load(long fd, const char *path, uint64_t start);
void image_unload(void);
/* Write the objects reachable from the roots to an image file at path
 * whose initial function is function, with the MISER_IMAGE_ flags, and
 * whose main thread gets control_stack_mb megabytes of control stack, or
 * the default if it is 0. Return 0, or a negative error code if the file
 * cannot be written; the heap does not change. */
long image_save(const char *path, value function, unsigned flags,
                uint64_t control_stack_mb);
/* Read a profile of the loaded image, which a VM built with
 * MISER_PROFILE_IMAGE wrote, so that saving lays out first the objects
 * that its session wrote, then those it read. Return 0, or print why
 * not and return -1. */
int image_read_profile(const char *path);
/* Changes on save and relocation so address-based hash tables can rehash. */
int64_t relocation_counter(void);

/* sha256.c */
/* Store the SHA-256 digest of bytes of data in digest. */
void sha256(const unsigned char *data, size_t bytes, unsigned char digest[32]);

/* The world that RUN-WORLD replaces the running one with, after vm_call
 * returns VM_RUN_WORLD: its file, open on fd, which RUN-WORLD checked,
 * its command line, whose program arguments start at index 2, and the
 * main thread's control stack, or 0 for the world's own. */
struct next_world {
    char *path;
    long fd;
    char **argv;
    int argc;
    size_t control_stack_bytes;
};
extern struct next_world next_world;

/* The VM as a whole. */
void vm_init(void);
void vm_free(void);

#endif
