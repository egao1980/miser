/* fiber.c -- Fibers: first-class VM stacks and the primitives that switch,
 * inspect, migrate, and release them.
 *
 * A MISER_WIDETAG_STACK object points to a struct fiber on vm.fibers.
 * A running fiber lends its three stacks and registers to its thread;
 * a suspended fiber holds them in its struct context. Owning thread id and
 * lifecycle state are packed into one atomic word (meta) so switches and
 * migrations take a single CAS. GC marks reachable parked stacks through
 * scan_special() and reclaims unreachable or dead struct fibers under
 * stop-the-world in sweep_fibers().
 */

#include <stdlib.h>
#include <string.h>

#include "miser.h"

#if defined(__EMSCRIPTEN__) || UINTPTR_MAX <= UINT32_MAX
#define FIBER_STACK ((size_t)256 * 1024)
#define FIBER_SMALL_STACK ((size_t)64 * 1024)
#else
#define FIBER_STACK ((size_t)8 * 1024 * 1024)
#define FIBER_SMALL_STACK ((size_t)256 * 1024)
#endif
#define FIBER_MAX_SMALL_STACK ((size_t)16 * 1024 * 1024)

/* Fiber metadata layout: owner_id in bits 8..39, active-on-call-chain flag in
 * bit 7, and MISER_STACK_STATE_* in bits 0..6 (FIBER_META_STATE_MASK). */
#define FIBER_META_ACTIVE 0x80u

static inline uint64_t fiber_meta_pack(int owner_id, int state, int active)
{
    return ((uint64_t)(uint32_t)owner_id << 8) |
           ((uint64_t)(unsigned)state & FIBER_META_STATE_MASK) |
           (active ? (uint64_t)FIBER_META_ACTIVE : 0u);
}

static inline int fiber_meta_owner(uint64_t meta)
{
    return (int)(uint32_t)(meta >> 8);
}

static inline int fiber_meta_active(uint64_t meta)
{
    return (meta & FIBER_META_ACTIVE) != 0;
}

static void fiber_link(struct fiber *f)
{
    world_lock();
    f->prev = 0;
    f->next = vm.fibers;
    if (vm.fibers) {
        vm.fibers->prev = f;
    }
    vm.fibers = f;
    world_unlock();
}

size_t fiber_charge_bytes(const struct fiber *f)
{
    size_t floor, committed;

    if (f->main) {
        return 0;
    }
    floor = 3 * os_page_size();
    committed = (size_t)((f->context.regs.committed - f->context.regs.base) +
                         (f->context.binds.committed - f->context.binds.base) +
                         (f->context.ctl.committed - f->context.ctl.base) +
                         (f->context.dx.committed - f->context.dx.base)) *
                WORD_BYTES;
    return committed > floor ? committed : floor;
}

void fiber_update_charge_locked(struct fiber *f, size_t bytes)
{
    size_t old = f->charged_bytes;

    if (bytes == old) {
        return;
    }
    f->charged_bytes = bytes;
    if (bytes > old) {
        vm.heap.parked_stack_bytes += bytes - old;
    } else {
        size_t diff = old - bytes;

        vm.heap.parked_stack_bytes =
            vm.heap.parked_stack_bytes > diff ? vm.heap.parked_stack_bytes - diff : 0;
    }
}

static void fiber_update_charge(struct fiber *f, size_t bytes)
{
    if (f->charged_bytes == bytes) {
        return;
    }
    world_lock();
    fiber_update_charge_locked(f, bytes);
    world_unlock();
}

void context_free(struct context *c)
{
    stack_free(&c->regs);
    stack_free(&c->binds);
    stack_free(&c->ctl);
    dx_stack_free(&c->dx);
    free(c->read_deadlines);
    c->read_deadlines = 0;
    c->nread_deadlines = 0;
}

void context_free_locked(struct context *c)
{
    stack_free(&c->regs);
    stack_free(&c->binds);
    stack_free(&c->ctl);
    dx_stack_free_locked(&c->dx);
    free(c->read_deadlines);
    c->read_deadlines = 0;
    c->nread_deadlines = 0;
}

static inline int effective_hold(int raw_hold, unsigned lifted)
{
    return (raw_hold == 1 && lifted > 0) ? 0 : raw_hold;
}

static void context_save(struct context *c, const struct thread *th)
{
    c->fp = th->fp;
    c->sp = th->sp;
    c->pc = th->pc;
    c->bsp = th->bsp;
    c->csp = th->csp;
    c->dxp = th->dxp;
    c->regs = th->regs;
    c->binds = th->binds;
    c->ctl = th->ctl;
    c->dx = th->dx;
    c->cleanup_depth = th->cleanup_depth;
    c->float_traps = th->float_traps;
    c->foreign_errno = th->foreign_errno;
#ifdef MISER_JIT
    c->jit_inhibited = th->jit_inhibited;
#endif
    c->raw_hold = th->raw_hold;
    c->hold_lifted = th->hold_lifted;
    c->nread_deadlines = th->nread_deadlines;
    if (th->nread_deadlines) {
        memcpy(c->read_deadlines, th->read_deadlines,
               th->nread_deadlines * sizeof th->read_deadlines[0]);
    }
}

static void context_load(struct thread *th, const struct context *c)
{
    th->fp = c->fp;
    th->sp = c->sp;
    th->pc = c->pc;
    th->bsp = c->bsp;
    th->csp = c->csp;
    th->dxp = c->dxp;
    th->regs = c->regs;
    th->binds = c->binds;
    th->ctl = c->ctl;
    th->dx = c->dx;
    th->cleanup_depth = c->cleanup_depth;
    th->float_traps = c->float_traps;
    th->foreign_errno = c->foreign_errno;
#ifdef MISER_JIT
    th->jit_inhibited = c->jit_inhibited;
#endif
    th->raw_hold = c->raw_hold;
    th->hold_lifted = c->hold_lifted;
    th->interrupt_hold = effective_hold(th->raw_hold, th->hold_lifted);
    th->nread_deadlines = c->nread_deadlines;
    if (c->nread_deadlines) {
        memcpy(th->read_deadlines, c->read_deadlines,
               c->nread_deadlines * sizeof th->read_deadlines[0]);
    }
}

/* Recompute raw_hold (and th->interrupt_hold) along th's active caller chain
 * from bottom to top after an intermediate caller was spliced out. */
void fiber_recompute_holds(struct thread *th)
{
    struct fiber *small[64];
    struct fiber **chain = small;
    size_t cap = 64, n = 0;
    struct fiber *u;
    int h = 0;

    if (!th->fiber || th->fiber->main) {
        th->raw_hold = 0;
        th->interrupt_hold = 0;
        return;
    }
    for (u = th->fiber; u && !u->main; u = u->caller) {
        if (n == cap) {
            size_t next_cap = cap * 2;
            struct fiber **grown = chain == small
                                       ? malloc(next_cap * sizeof *grown)
                                       : realloc(chain, next_cap * sizeof *grown);

            if (!grown) {
                if (chain != small) {
                    free(chain);
                }
                return;
            }
            if (chain == small) {
                memcpy(grown, small, n * sizeof *grown);
            }
            chain = grown;
            cap = next_cap;
        }
        chain[n++] = u;
    }
    if (u && u->main) {
        h = u->own_defer;
    }
    while (n > 0) {
        struct fiber *f = chain[--n];

        if (f == th->fiber) {
            th->raw_hold = h;
            th->interrupt_hold = effective_hold(h, th->hold_lifted);
        } else {
            int eff;

            f->context.raw_hold = h;
            eff = effective_hold(h, f->context.hold_lifted);
            h = f->own_defer > eff ? f->own_defer : eff;
        }
    }
    if (chain != small) {
        free(chain);
    }
}

static void unwind_callers(struct fiber *from, const struct fiber *stop)
{
    struct fiber *u;

    for (u = from; u && u != stop && !u->main;) {
        struct fiber *next = u->caller;

        u->caller = 0;
        u->own_defer = 0;
        u->context.raw_hold = 0;
        atomic_fetch_and(&u->meta, ~(uint64_t)FIBER_META_ACTIVE);
        u = next;
    }
}

static void fiber_detach_caller(struct thread *th, struct fiber *target, int same_owner)
{
    int spliced = 0;

    if (same_owner) {
        struct fiber *u;

        for (u = th->fiber; u && !u->main; u = u->caller) {
            if (u->caller == target) {
                u->caller = target->caller;
                spliced = 1;
                break;
            }
        }
    }
    target->caller = 0;
    target->own_defer = 0;
    if (spliced) {
        fiber_recompute_holds(th);
    }
}

/* Called under world_lock() right before th leaves the stop-the-world set.
 * Any suspended main stacks are moved to *orphan so the caller frees them
 * after releasing the world lock without touching struct fiber again. */
void fiber_thread_detach(struct thread *th, struct context *orphan)
{
    struct fiber *f = th->fiber, *main = th->main_fiber;

    memset(orphan, 0, sizeof *orphan);
    th->fiber = 0;
    th->main_fiber = 0;
    th->raw_hold = 0;
    th->hold_lifted = 0;
    th->interrupt_hold = 0;
    if (f) {
        /* Clear ACTIVE on any suspended callers above f on this exiting thread. */
        unwind_callers(f->caller, 0);
        /* th currently holds f's stacks, which thread_release(th) frees. */
        free(f->context.read_deadlines);
        memset(&f->context, 0, sizeof f->context);
        fiber_update_charge_locked(f, 0);
        f->caller = 0;
        f->own_defer = 0;
        f->fn = vm.nil;
        atomic_store(&f->meta, fiber_meta_pack(0, MISER_STACK_STATE_DEAD, 0));
    }
    if (main && main != f) {
        if (fiber_meta_state(atomic_load(&main->meta)) == MISER_STACK_STATE_SUSPENDED) {
            dx_stack_detach_locked(&main->context.dx);
            *orphan = main->context;
        } else {
            free(main->context.read_deadlines);
        }
        memset(&main->context, 0, sizeof main->context);
        main->caller = 0;
        main->own_defer = 0;
        main->fn = vm.nil;
        atomic_store(&main->meta, fiber_meta_pack(0, MISER_STACK_STATE_DEAD, 0));
    }
}

void fibers_free(void)
{
    struct fiber *f = vm.fibers, *next;

    vm.fibers = 0;
    while (f) {
        next = f->next;
        if (fiber_meta_state(atomic_load(&f->meta)) == MISER_STACK_STATE_SUSPENDED) {
            context_free_locked(&f->context);
        } else {
            free(f->context.read_deadlines);
        }
        free(f);
        f = next;
    }
}

/* Allocate a MISER_WIDETAG_STACK wrapper and struct fiber linked on vm.fibers.
 * fn is held across alloc_object when non-NIL. */
static int alloc_fiber(struct thread *th, value fn, int main, size_t stack_bytes,
                       struct fiber **out)
{
    struct fiber *f;
    value v;

    handle_push(th, fn);
    v = alloc_object(th, MISER_WIDETAG_STACK, 0);
    fn = th->handles[th->nhandles - 1];
    handle_pop(th, 1);
    if (!v) {
        return prim_heap_error(th, MISER_STACK_FIXED_WORDS * WORD_BYTES);
    }
    f = calloc(1, sizeof *f);
    if (!f) {
        return prim_heap_error(th, sizeof *f);
    }
    atomic_init(&f->meta,
                fiber_meta_pack(th->id, main ? MISER_STACK_STATE_RUNNING : MISER_STACK_STATE_NEW, 0));
    f->main = main;
    f->stack_bytes = stack_bytes;
    f->fn = fn;
    f->object = v;
    fiber_link(f);
    word_store(&obj(v)[MISER_STACK_CONTEXT], (value)(uintptr_t)f);
    *out = f;
    return PRIM_OK;
}

/* Lazily attach a MISER_WIDETAG_STACK wrapper for th's own main stacks.
 * Returns PRIM_OK on success, or a trap number if allocation fails. */
static int fiber_ensure_main(struct thread *th)
{
    struct fiber *f;
    int status;

    if (th->main_fiber) {
        return PRIM_OK;
    }
    status = alloc_fiber(th, vm.nil, 1, 0, &f);
    if (status != PRIM_OK) {
        return status;
    }
    th->main_fiber = f;
    if (!th->fiber) {
        th->fiber = f;
    }
    return PRIM_OK;
}

/* Allocate OS stacks for a FIBER_NEW fiber (already claimed as RUNNING) and
 * initialize its base frame for calling f->fn with argument. Start at
 * cleanup_depth = 1 so interrupts wait until the Lisp entry wrapper has
 * established its catch/handler/restart contours. */
static int fiber_start(struct thread *th, struct fiber *f, value argument)
{
    struct context *c = &f->context;
    size_t page = os_page_size();
    size_t bytes = f->stack_bytes ? f->stack_bytes : FIBER_STACK;
    size_t small = FIBER_SMALL_STACK;

    if (f->stack_bytes > small) {
        small = f->stack_bytes > FIBER_MAX_SMALL_STACK ? FIBER_MAX_SMALL_STACK : f->stack_bytes;
    }
    memset(c, 0, sizeof *c);
    if (stack_init_step(&c->regs, bytes, REGISTER_RESERVE, page) != 0 ||
        stack_init_step(&c->binds, small, SMALL_RESERVE, page) != 0 ||
        stack_init_step(&c->ctl, small, SMALL_RESERVE, page) != 0 ||
        stack_reach(&c->regs, c->regs.base, MISER_FRAME_HEADER_WORDS + 1) != STACK_OK) {
        context_free(c);
        return -1;
    }
    /* Base frame, as vm_call makes it; the fiber's function must not return. */
    c->regs.base[0] = vm.nil;
    c->regs.base[1] = make_fixnum(0);
    c->regs.base[2] = make_fixnum(0);
    c->fp = c->regs.base + MISER_FRAME_HEADER_WORDS;
    c->fp[0] = argument;
    c->sp = c->fp + 1;
    c->bsp = c->binds.base;
    c->csp = c->ctl.base;
    c->pc = template_code(template_of(f->fn));
    c->cleanup_depth = 1;
    c->float_traps = th->float_traps;
    c->foreign_errno = 0;
#ifdef MISER_JIT
    c->jit_inhibited = th->jit_inhibited;
#endif
    c->raw_hold = 0;
    c->hold_lifted = 0;
    c->nread_deadlines = 0;
    c->read_deadlines = 0;
    world_lock();
    dx_stack_alloc_locked(&c->dx, page, 0, f);
    c->dxp = c->dx.base;
    fiber_update_charge_locked(f, fiber_charge_bytes(f));
    world_unlock();
    return 0;
}

/* Exchange th's TLS value of the special variable at p with its saved value.
 * Running newest-to-oldest removes a fiber's bindings from th; running
 * oldest-to-newest restores them. */
static void exchange_binding(struct thread *th, value *p)
{
    value *slot = &th->tls[tls_index(p[0])], old = *slot;

    *slot = p[1];
    p[1] = old;
}

static struct fiber *stack_fiber(value stack)
{
    return (struct fiber *)(uintptr_t)word_load(&obj(stack)[MISER_STACK_CONTEXT]);
}

/* MAKE-STACK: (function stack-size). */
static int make_stack(struct thread *th, value fn, value size, value *result)
{
    struct fiber *f;
    value callee;
    int status;

    if (fn == vm.nil) {
        status = fiber_ensure_main(th);
        if (status != PRIM_OK) {
            return status;
        }
        *result = th->main_fiber->object;
        return PRIM_OK;
    }
    callee = defined_callable(fn);
    if (!callee) {
        return prim_type_error(th, fn, MISER_CLASS_FUNCTION);
    }
    if (size != vm.nil && (!is_fixnum(size) || fixnum_value(size) <= 0 ||
                           (uint64_t)fixnum_value(size) > SIZE_MAX)) {
        return prim_type_error(th, size, MISER_CLASS_FIXNUM);
    }
    status = alloc_fiber(th, callee, 0, size == vm.nil ? 0 : (size_t)fixnum_value(size), &f);
    if (status != PRIM_OK) {
        return status;
    }
    *result = f->object;
    return PRIM_OK;
}

static value switch_rejection(uint64_t meta, int thread_id)
{
    if (fiber_meta_owner(meta) != thread_id) {
        return make_fixnum(MISER_SWITCH_OTHER_THREAD);
    }
    if (fiber_meta_state(meta) == MISER_STACK_STATE_DEAD) {
        return make_fixnum(MISER_SWITCH_DEAD);
    }
    return make_fixnum(MISER_SWITCH_BUSY);
}

/* SWITCH-STACK: (stack value mode).
 * mode = NIL: suspend (yield).
 * mode = 0 or 1: suspend (resume); 1 means the caller holds WITHOUT-INTERRUPTS.
 * mode = T (any other non-NIL): finish outgoing non-main stack. */
static int switch_stack(struct thread *th, value target, value v, value mode_arg, value *result)
{
    struct fiber *from, *to;
    value *p;
    int resuming = is_fixnum(mode_arg);
    int finish = !resuming && mode_arg != vm.nil;
    int own_defer = 0;
    int fresh, retried = 0;

    if (!is_type(target, MISER_WIDETAG_STACK)) {
        return prim_type_error(th, target, MISER_CLASS_T);
    }
    if (th->callbacks) {
        *result = make_fixnum(MISER_SWITCH_IN_CALLBACK);
        return PRIM_OK;
    }
    if (!th->fiber) {
        int status = fiber_ensure_main(th);

        if (status != PRIM_OK) {
            return status;
        }
    }
    from = th->fiber;
    if (finish && from->main) {
        *result = make_fixnum(MISER_SWITCH_BUSY);
        return PRIM_OK;
    }
    if (!finish && th->nread_deadlines && !from->context.read_deadlines) {
        from->context.read_deadlines =
            malloc(THREAD_READ_DEADLINES * sizeof *from->context.read_deadlines);
        if (!from->context.read_deadlines) {
            *result = make_fixnum(MISER_SWITCH_NO_MEMORY);
            return PRIM_OK;
        }
    }
    if (resuming) {
        /* 2 = WITHOUT-INTERRUPTS hold (stays deferred in debugger like plain
         * threads); 1 = UNWIND-PROTECT cleanup hold (lifted by the debugger). */
        if (mode_arg != make_fixnum(0)) {
            own_defer = 2;
        } else if (th->cleanup_depth > 0) {
            own_defer = 1;
        }
    }

    for (;;) {
        uint64_t meta;
        int st;

        to = stack_fiber(target);
        if (!to) {
            *result = make_fixnum(MISER_SWITCH_DEAD);
            return PRIM_OK;
        }
        if (to == from) {
            *result = make_fixnum(MISER_SWITCH_BUSY);
            return PRIM_OK;
        }
        meta = atomic_load(&to->meta);
        st = fiber_meta_state(meta);
        if (st == MISER_STACK_STATE_NEW && !retried) {
            int due;

            world_lock();
            due = vm.heap.stress ||
                  vm.heap.parked_stack_bytes >= vm.heap.parked_stack_threshold;
            world_unlock();
            if (due) {
                gc_collect_all(th, 0);
                retried = 1;
                continue;
            }
        }
        if (fiber_meta_owner(meta) != th->id ||
            (st != MISER_STACK_STATE_NEW && st != MISER_STACK_STATE_SUSPENDED)) {
            *result = switch_rejection(meta, th->id);
            return PRIM_OK;
        }
        if (!atomic_compare_exchange_strong(
                &to->meta, &meta, fiber_meta_pack(th->id, MISER_STACK_STATE_RUNNING, 0))) {
            *result = switch_rejection(meta, th->id);
            return PRIM_OK;
        }
        fresh = st == MISER_STACK_STATE_NEW;
        if (fresh && fiber_start(th, to, v) != 0) {
            atomic_store(&to->meta, fiber_meta_pack(th->id, MISER_STACK_STATE_NEW, 0));
            if (!retried) {
                gc_collect_all(th, 0);
                retried = 1;
                continue;
            }
            *result = make_fixnum(MISER_SWITCH_NO_MEMORY);
            return PRIM_OK;
        }
        break;
    }

    /* Point of no return: from suspends or finishes, to becomes active. */
    {
        struct fiber *from_caller = from->caller;
        int from_raw_hold = th->raw_hold;
        int from_eff_hold = effective_hold(th->raw_hold, th->hold_lifted);

        if (finish) {
            unbind_to(th, th->binds.base);
            stack_free(&th->regs);
            stack_free(&th->binds);
            stack_free(&th->ctl);
            dx_stack_free(&th->dx);
            free(from->context.read_deadlines);
            memset(&from->context, 0, sizeof from->context);
            fiber_update_charge(from, 0);
            from->caller = 0;
            from->own_defer = 0;
            from->fn = vm.nil;
            word_store(&obj(from->object)[MISER_STACK_CONTEXT], 0);
            atomic_store(&from->meta, fiber_meta_pack(0, MISER_STACK_STATE_DEAD, 0));
        } else {
            if (!from->main) {
                for (p = th->bsp; p > th->binds.base;) {
                    exchange_binding(th, p -= 2);
                }
            }
            context_save(&from->context, th);
            if (from->context.dx.base) {
                struct dx_slot *slot = dx_slot_of(from->context.dx.base);

                slot->thread = 0;
                slot->fiber = from;
            }
            from->fn = atomic_load_explicit(&th->fn, memory_order_relaxed);
            from->settled = 0;
            if (!from->main) {
                fiber_update_charge(from, fiber_charge_bytes(from));
            }
        }
        context_load(th, &to->context);
        if (th->dx.base) {
            struct dx_slot *slot = dx_slot_of(th->dx.base);

            slot->thread = th;
            slot->fiber = 0;
        }
        /* Maintain the acyclic caller chain and per-context holds:
         * real calls record FROM's own_defer and pass max(own_defer, FROM's
         * masked hold) to TO; returns restore TO's saved raw_hold and
         * hold_lifted and clear bypassed callers. */
        if (to->main) {
            unwind_callers(from_caller, 0);
            if (!finish) {
                from->caller = 0;
                from->own_defer = 0;
                from->context.raw_hold = 0;
            }
            to->caller = 0;
            to->own_defer = 0;
            th->raw_hold = 0;
            th->interrupt_hold = 0;
        } else if (resuming) {
            from->own_defer = own_defer;
            to->caller = from;
            th->raw_hold = own_defer > from_eff_hold ? own_defer : from_eff_hold;
            th->interrupt_hold = effective_hold(th->raw_hold, th->hold_lifted);
        } else {
            if (finish && !to->caller) {
                to->caller = from_caller;
                th->raw_hold = from_raw_hold;
                th->interrupt_hold = effective_hold(th->raw_hold, th->hold_lifted);
            } else {
                unwind_callers(from_caller, to);
                to->own_defer = 0;
            }
            if (!finish) {
                from->caller = 0;
                from->own_defer = 0;
                from->context.raw_hold = 0;
            }
        }
    }
    atomic_store_explicit(&th->fn, to->fn, memory_order_relaxed);
    th->acc = fresh ? vm.nil : v;
    th->nargs = fresh ? 1 : 0;
    th->mv_count = 1;
#ifdef MISER_JIT
    jit_forget_returns(th);
#endif
    if (!to->main) {
        for (p = th->binds.base; p < th->bsp; p += 2) {
            exchange_binding(th, p);
        }
    }
    th->fiber = to;
    if (!finish) {
        int active = resuming && !from->main;

        atomic_store(&from->meta, fiber_meta_pack(th->id, MISER_STACK_STATE_SUSPENDED, active));
    }
    return PRIM_SWITCH;
}

/* RELEASE-STACK: (stack). */
static int release_stack(struct thread *th, value stack, value *result)
{
    struct fiber *f;
    uint64_t meta;

    if (!is_type(stack, MISER_WIDETAG_STACK)) {
        return prim_type_error(th, stack, MISER_CLASS_T);
    }
    *result = vm.nil;
    f = stack_fiber(stack);
    if (!f || f->main) {
        return PRIM_OK;
    }
    meta = atomic_load(&f->meta);
    for (;;) {
        int st = fiber_meta_state(meta);
        int owner = fiber_meta_owner(meta);

        if (st != MISER_STACK_STATE_NEW && st != MISER_STACK_STATE_SUSPENDED) {
            return PRIM_OK;
        }
        /* Refuse cross-thread release of a fiber waiting on another thread's
         * active call chain. */
        if (owner != th->id && fiber_meta_active(meta)) {
            return PRIM_OK;
        }
        if (atomic_compare_exchange_weak(&f->meta, &meta,
                                         fiber_meta_pack(0, MISER_STACK_STATE_DEAD, 0))) {
            fiber_detach_caller(th, f, owner == th->id);
            context_free(&f->context);
            fiber_update_charge(f, 0);
            f->fn = vm.nil;
            word_store(&obj(stack)[MISER_STACK_CONTEXT], 0);
            *result = vm.t;
            return PRIM_OK;
        }
    }
}

/* STACK-STATE: (stack). */
static int stack_state(struct thread *th, value stack, value *result)
{
    struct fiber *f;

    if (!is_type(stack, MISER_WIDETAG_STACK)) {
        return prim_type_error(th, stack, MISER_CLASS_T);
    }
    f = stack_fiber(stack);
    *result = make_fixnum(f ? fiber_meta_state(atomic_load(&f->meta)) : MISER_STACK_STATE_DEAD);
    return PRIM_OK;
}

/* MIGRATE-STACK: (stack thread-id). */
static int migrate_stack(struct thread *th, value stack, value thread_id, value *result)
{
    struct fiber *f;
    int64_t id;
    uint64_t meta;

    if (!is_type(stack, MISER_WIDETAG_STACK)) {
        return prim_type_error(th, stack, MISER_CLASS_T);
    }
    if (!is_fixnum(thread_id) || (id = fixnum_value(thread_id)) <= 0 || id > INT32_MAX) {
        return prim_type_error(th, thread_id, MISER_CLASS_FIXNUM);
    }
    *result = vm.nil;
    f = stack_fiber(stack);
    if (!f || f->main) {
        return PRIM_OK;
    }
    meta = atomic_load(&f->meta);
    for (;;) {
        int st = fiber_meta_state(meta);
        int owner = fiber_meta_owner(meta);
        int same_dest = (int)id == owner;
        int active = fiber_meta_active(meta);

        if (st != MISER_STACK_STATE_NEW && st != MISER_STACK_STATE_SUSPENDED) {
            return PRIM_OK;
        }
        /* Refuse cross-thread migration of a fiber waiting on another thread's
         * active call chain. */
        if (owner != th->id && active) {
            return PRIM_OK;
        }
        /* Only the owning thread can reach here with active != 0, and active
         * prevents any other thread from claiming f, so detach before the CAS
         * hands ownership away. Inactive fibers already have these cleared. */
        if (active && !same_dest) {
            fiber_detach_caller(th, f, 1);
            f->context.raw_hold = 0;
        }
        if (atomic_compare_exchange_strong(
                &f->meta, &meta,
                fiber_meta_pack((int)id, st, same_dest ? active : 0))) {
            *result = vm.t;
            return PRIM_OK;
        }
    }
}

/* FIBER-CLEANUP-HOLD: (restore). Track per-fiber debugger lift depth so
 * yielding out of a debugger and returning under a different caller keeps
 * the effective hold exact. */
static int fiber_cleanup_hold(struct thread *th, value restore, value *result)
{
    if (restore != vm.nil) {
        if (th->hold_lifted > 0) {
            th->hold_lifted--;
        }
    } else {
        th->hold_lifted++;
    }
    th->interrupt_hold = effective_hold(th->raw_hold, th->hold_lifted);
    *result = vm.t;
    return PRIM_OK;
}

int fiber_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    switch (prim) {
    case MISER_PRIM_MAKE_STACK:
        return make_stack(th, args[0], args[1], result);
    case MISER_PRIM_SWITCH_STACK:
        return switch_stack(th, args[0], args[1], args[2], result);
    case MISER_PRIM_RELEASE_STACK:
        return release_stack(th, args[0], result);
    case MISER_PRIM_STACK_STATE:
        return stack_state(th, args[0], result);
    case MISER_PRIM_MIGRATE_STACK:
        return migrate_stack(th, args[0], args[1], result);
    case MISER_PRIM_FIBER_CLEANUP_HOLD:
        return fiber_cleanup_hold(th, args[0], result);
    default:
        return prim_type_error(th, make_fixnum(prim), MISER_CLASS_FIXNUM);
    }
}
