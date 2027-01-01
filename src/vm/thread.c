/* thread.c -- Threads: stopping the world, waiting in the system, the
 * primitives that make, join, interrupt, and park threads, and atomic
 * operations.
 *
 * The world lock guards the list of threads, the heap's shared blocks,
 * and stopping the world. A thread that stops the world sets
 * PENDING_STOP in every thread that runs Lisp, and waits until vm.running
 * counts only itself: the others stop at their next safepoint, and safe
 * threads, blocked in the system, already touch no Lisp object.
 */

#include <errno.h>
#include <stdlib.h>

#include "miser.h"

/* A thread parks on a word in the bucket its address chooses, so that no
 * system object belongs to a Lisp object. The buckets are made when a
 * thread first parks. */
#define BUCKETS 64
#define PARK_SLICE 100000

static struct {
    void *mutex;
    void *cond;
} lot[BUCKETS];
static atomic_int lot_ready;

int threads_init(void)
{
    int i;

    vm.world = os_mutex_new();
    vm.world_changed = os_cond_new();
    if (!vm.world || !vm.world_changed) {
        return -1;
    }
    for (i = 0; i < STRING_LOCKS; i++) {
        vm.string_locks[i] = os_mutex_new();
        if (!vm.string_locks[i]) {
            return -1;
        }
    }
    return 0;
}

void threads_free(void)
{
    int i;

    for (i = 0; i < BUCKETS; i++) {
        os_mutex_free(lot[i].mutex);
        os_cond_free(lot[i].cond);
        lot[i].mutex = lot[i].cond = 0;
    }
    for (i = 0; i < STRING_LOCKS; i++) {
        os_mutex_free(vm.string_locks[i]);
        vm.string_locks[i] = 0;
    }
    atomic_store(&lot_ready, 0);
    os_mutex_free(vm.world);
    os_cond_free(vm.world_changed);
    vm.world = vm.world_changed = 0;
}

void world_lock(void)
{
    os_mutex_lock(vm.world);
}

void world_unlock(void)
{
    os_mutex_unlock(vm.world);
}

void world_yield(struct thread *th)
{
    while (vm.stopping) {
        th->state = THREAD_STOPPED;
        vm.running--;
        os_cond_broadcast(vm.world_changed);
        while (vm.stopping) {
            os_cond_wait(vm.world_changed, vm.world, -1);
        }
        th->state = THREAD_RUNNING;
        vm.running++;
    }
}

static int in_heap_or_image(const void *p)
{
    const struct chunk *c;
    const struct large *l;

    if (in_image(p)) {
        return 1;
    }
    for (c = vm.heap.chunks; c; c = c->next) {
        if ((uintptr_t)p - (uintptr_t)c->base < c->bytes) {
            return 1;
        }
    }
    for (l = vm.heap.large; l; l = l->next) {
        if (p == (const void *)(l + 1)) {
            return 1;
        }
    }
    return 0;
}

static void request_stop(struct thread *th, int flags)
{
    struct thread *t;

    world_yield(th);
    vm.stopping = 1;
    for (t = vm.threads; t; t = t->next) {
        if (t != th && t->state == THREAD_RUNNING) {
            if (flags & PENDING_SAMPLE) {
                /* No collection can intervene before start_world. Read only
                 * the saved function, not the stack or the function's slots. */
                t->sampled_fn = atomic_load_explicit(&t->fn, memory_order_relaxed);
                t->sample_us = os_real_time();
            }
            atomic_fetch_or(&t->pending, flags);
        }
    }
    while (vm.running > 1) {
        os_cond_wait(vm.world_changed, vm.world, -1);
    }
}

void stop_world(struct thread *th)
{
    request_stop(th, PENDING_STOP);
}

void sample_world(struct thread *th)
{
    struct thread *t;

    request_stop(th, PENDING_STOP | PENDING_SAMPLE);
    for (t = vm.threads; t; t = t->next) {
        /* A thread can stop in the allocator or enter the system without
         * reaching a poll. In that case there is no measured delay.
         * Also drop DX closures, which may have been popped or freed. */
        if (atomic_load(&t->pending) & PENDING_SAMPLE) {
            atomic_fetch_and(&t->pending, ~PENDING_SAMPLE);
            t->sampled_fn = 0;
        } else if (t->sampled_fn && is_pointer(t->sampled_fn) &&
                   !in_heap_or_image(object_address(t->sampled_fn))) {
            t->sampled_fn = 0;
        }
    }
}

void start_world(void)
{
    vm.stopping = 0;
    os_cond_broadcast(vm.world_changed);
}

void enter_safe(struct thread *th)
{
    world_lock();
    th->state = THREAD_SAFE;
    vm.running--;
    if (vm.stopping) {
        os_cond_broadcast(vm.world_changed);
    }
    world_unlock();
}

void leave_safe(struct thread *th)
{
    world_lock();
    while (vm.stopping) {
        os_cond_wait(vm.world_changed, vm.world, -1);
    }
    th->state = THREAD_RUNNING;
    vm.running++;
    world_unlock();
}

void safepoint_stop(struct thread *th)
{
    /* Measure before contending with other threads for the world lock.
     * The pending word publishes the sampler's starting time. */
    if (atomic_fetch_and(&th->pending, ~(PENDING_STOP | PENDING_SAMPLE)) & PENDING_SAMPLE) {
        th->sample_us = os_real_time() - th->sample_us;
    }
    world_lock();
    world_yield(th);
    world_unlock();
}

/* The listed thread with the id, or 0; the caller holds the world lock. */
static struct thread *find_thread(value id)
{
    struct thread *t;

    for (t = vm.threads; t && make_fixnum(t->id) != id; t = t->next) {
    }
    return t;
}

/* What a thread that MAKE-THREAD started runs. */
static void thread_main(void *arg)
{
    struct thread *th = arg;
    struct context orphan;
    int status;

    leave_safe(th);
    status = vm_call(th, th->handles[0], 0, 0);
    if (status != VM_RETURNED) {
        /* EXIT, or a trap with no handler, ends the program. */
        os_exit(status);
    }
    world_lock();
    fiber_thread_detach(th, &orphan);
    dx_stack_detach_locked(&th->dx);
    th->state = THREAD_EXITED;
    vm.running--;
    os_cond_broadcast(vm.world_changed);
    world_unlock();
    context_free(&orphan);
    thread_release(th);
    /* A joiner can free th now. A callback from C's thread-specific data
     * finds a thread that Lisp no longer knows. */
    vm_set_current_thread(0);
}

/* Threads that C makes. Their first callback attaches them, and they stay
 * attached, in the safe state while outside Lisp, until they end. */

/* Detach the thread, which is ending. Its handler of FOREIGN-THREAD hears
 * of it as a call with NIL for the function. */
static void thread_detach(void *arg)
{
    struct thread *th = arg;
    value handler;

    leave_safe(th);
    handler = vm_trap_handler(MISER_TRAP_FOREIGN_THREAD);
    if (handler != vm.nil) {
        int status = vm_call(th, handler, 1, &vm.nil);

        if (status != VM_RETURNED) {
            os_exit(status);
        }
    }
    enter_safe(th);
    vm_set_current_thread(0);
    thread_free(th);
    free(th);
}

struct thread *thread_attach(void)
{
    struct thread *th = calloc(1, sizeof *th);

    if (!th || thread_setup(th, vm.stack_bytes, THREAD_SAFE) != 0) {
        free(th);
        return 0;
    }
    th->foreign = 1;
    if (os_thread_at_exit(thread_detach, th) != 0) {
        thread_free(th);
        free(th);
        return 0;
    }
    vm_set_current_thread(th);
    return th;
}

/* MAKE-THREAD: (function). */
static int make_thread(struct thread *th, value function, value *result)
{
    struct thread *t;
    /* The capacity the thread started with, whatever fiber it runs. */
    size_t stack_bytes = th->stack_bytes;
    void *handle = 0;
    long code;
    int64_t id;

    if (!is_function(function) && !is_type(function, MISER_WIDETAG_SYMBOL)) {
        return prim_type_error(th, function, MISER_CLASS_FUNCTION);
    }
#if defined(__EMSCRIPTEN__) && !defined(__EMSCRIPTEN_PTHREADS__)
    /* The thread could not start. Its stacks would be paid for at once, and
     * linear memory never shrinks. */
    *result = make_fixnum(-EAGAIN);
    return PRIM_OK;
#endif
    if (make_safepoint(th) != 0) {
        return prim_heap_error(th, 64 * WORD_BYTES);
    }
    t = calloc(1, sizeof *t);
    if (!t || thread_setup(t, stack_bytes, THREAD_SAFE) != 0) {
        free(t);
        return prim_heap_error(th, sizeof *t);
    }
    t->handles[0] = function;
    t->nhandles = 1;
    /* Once it starts, the thread can end, and a joiner, who needs its
     * handle, can then free it: its id is read first, and its handle is
     * published under the world lock, under which joiners read it. */
    id = t->id;
    code = os_thread_start(thread_main, t, &handle);
    if (code < 0) {
        thread_free(t);
        free(t);
        *result = make_fixnum(code);
        return PRIM_OK;
    }
    world_lock();
    t->os_thread = handle;
    world_unlock();
    *result = make_fixnum(id);
    return PRIM_OK;
}

/* JOIN-THREAD: (id). */
static int join_thread(struct thread *th, value id, value *result)
{
    struct thread *t, **link;

    world_lock();
    t = find_thread(id);
    if (t && (t == th || t->joining || !t->os_thread)) {
        t = 0;
    }
    if (t) {
        t->joining = 1;
    }
    world_unlock();
    *result = vm.nil;
    if (!t) {
        return PRIM_OK;
    }
    enter_safe(th);
    os_thread_join(t->os_thread);
    leave_safe(th);
    world_lock();
    for (link = &vm.threads; *link != t; link = &(*link)->next) {
    }
    *link = t->next;
    world_unlock();
    free(t);
    *result = vm.t;
    return PRIM_OK;
}

/* Make the buckets if they are not made; return 0 if memory runs out. */
static int make_lot(void)
{
    int i, ok = 1;

    if (atomic_load_explicit(&lot_ready, memory_order_acquire)) {
        return 1;
    }
    world_lock();
    for (i = 0; i < BUCKETS && ok && !atomic_load(&lot_ready); i++) {
        lot[i].mutex = lot[i].mutex ? lot[i].mutex : os_mutex_new();
        lot[i].cond = lot[i].cond ? lot[i].cond : os_cond_new();
        ok = lot[i].mutex && lot[i].cond;
    }
    if (ok) {
        atomic_store_explicit(&lot_ready, 1, memory_order_release);
    }
    world_unlock();
    return ok;
}

/* Wake every parked thread, which then sees whether it was interrupted. */
static void unpark_all(void)
{
    int i;

    if (!atomic_load_explicit(&lot_ready, memory_order_acquire)) {
        return;
    }
    for (i = 0; i < BUCKETS; i++) {
        os_mutex_lock(lot[i].mutex);
        os_cond_broadcast(lot[i].cond);
        os_mutex_unlock(lot[i].mutex);
    }
}

/* INTERRUPT-THREAD: (id). A thread that interrupts itself is not parked,
 * and wakes no one. */
static int interrupt_thread(struct thread *th, value id, value *result)
{
    struct thread *t;

    if (id == vm.nil) {
        atomic_fetch_or_explicit(&th->pending, PENDING_FINALIZERS, memory_order_relaxed);
        *result = vm.t;
        return PRIM_OK;
    }
    world_lock();
    t = find_thread(id);
    if (t && t->state == THREAD_EXITED) {
        t = 0;
    }
    if (t) {
        atomic_fetch_or(&t->pending, PENDING_INTERRUPT);
    }
    world_unlock();
    if (t && t != th) {
        unpark_all();
    }
    *result = t ? vm.t : vm.nil;
    return PRIM_OK;
}

/* Whether COMPARE-AND-SWAP and ATOMIC-ADD may change word i of the
 * headered object at p, of shape s: a word whose value the collector
 * traces, and none that the VM relies on for the object's size or to run
 * code, which are the words of strings, string buffers, templates, and
 * exit points, and a closure's template. */
static int changeable_word(const value *p, const struct shape *s, size_t i)
{
    unsigned w = header_widetag(p[0]);

    return strong_word(s, i) && w != MISER_WIDETAG_STRING &&
           w != MISER_WIDETAG_STRING_BUFFER && w != MISER_WIDETAG_TEMPLATE &&
           w != MISER_WIDETAG_EXIT_POINT &&
           !(w == MISER_WIDETAG_CLOSURE && i == MISER_CLOSURE_TEMPLATE);
}

/* Find word index of object, as OBJECT-REF numbers them, or trap; if
 * changing, a word that changeable_word allows, or trap with limit 0. */
static int find_word(struct thread *th, value object, value index, int changing, value **word)
{
    struct shape s = {0};
    size_t words = 2, first = 0;

    if (!is_cons(object) && !is_headered(object)) {
        return prim_type_error(th, object, MISER_CLASS_T);
    }
    if (!is_cons(object)) {
        object_shape(obj(object), &s);
        words = s.words;
        first = 1;
    }
    if (!is_fixnum(index) || fixnum_value(index) < (int64_t)first ||
        fixnum_value(index) >= (int64_t)words) {
        return prim_index_error(th, object, index, words);
    }
    if (changing && !is_cons(object) &&
        !changeable_word(obj(object), &s, (size_t)fixnum_value(index))) {
        return prim_index_error(th, object, index, 0);
    }
    *word = obj(object) + fixnum_value(index);
    return PRIM_OK;
}

static void *bucket_mutex(const value *word)
{
    return lot[(uintptr_t)word / WORD_BYTES % BUCKETS].mutex;
}

static void *bucket_cond(const value *word)
{
    return lot[(uintptr_t)word / WORD_BYTES % BUCKETS].cond;
}

/* PARK: (object index expected timeout). Wait in slices so that even
 * Ctrl-C can interrupt a wait outside a cleanup. A slice can time out
 * just as UNPARK broadcasts, so check the word under the bucket lock
 * before every wait, not just the first. */
static int park(struct thread *th, value *args, value *result, int precise)
{
    value *word, timeout = args[3];
    void *mutex, *cond;
    int64_t left;
    long timed_out;
    int status = find_word(th, args[0], args[1], 0, &word);

    if (status != PRIM_OK) {
        return status;
    }
    if (timeout != vm.nil && (!is_fixnum(timeout) || fixnum_value(timeout) < 0)) {
        return prim_type_error(th, timeout, MISER_CLASS_FIXNUM);
    }
    left = timeout == vm.nil ? -1 : fixnum_value(timeout);
    if (!make_lot()) {
        return prim_heap_error(th, BUCKETS * WORD_BYTES);
    }
    mutex = bucket_mutex(word);
    cond = bucket_cond(word);
    for (;;) {
        int64_t slice = left < 0 || left > PARK_SLICE ? PARK_SLICE : left;

        os_mutex_lock(mutex);
        if (word_load(word) != args[2]) {
            os_mutex_unlock(mutex);
            timed_out = 0;
            break;
        }
        enter_safe(th);
        timed_out = precise && left > 0 ? os_cond_wait_precise(cond, mutex, slice)
                                       : os_cond_wait(cond, mutex, slice);
        os_mutex_unlock(mutex);
        leave_safe(th);
        if (timed_out <= 0) {
            break;
        }
        if (thread_interrupted(th)) {
            timed_out = 0;
            break;
        }
        if (left >= 0 && (left -= slice) <= 0) {
            break;
        }
    }
    *result = timed_out < 0 ? make_fixnum(timed_out) : timed_out ? vm.nil : vm.t;
    return PRIM_OK;
}

void thread_sleep(struct thread *th, int64_t microseconds)
{
    int64_t end = os_real_time() + microseconds, left;
    void *mutex, *cond;

    if (!make_lot()) {
        enter_safe(th);
        os_sleep(microseconds);
        leave_safe(th);
        return;
    }
    /* A thread sleeps in a bucket of its own choosing, which interrupts
     * wake as they wake parked threads, and checks for an interrupt with
     * the bucket locked, so that none is missed. */
    mutex = lot[(unsigned)th->id % BUCKETS].mutex;
    cond = lot[(unsigned)th->id % BUCKETS].cond;
    os_mutex_lock(mutex);
    enter_safe(th);
    while ((left = end - os_real_time()) > 0 && !thread_interrupted(th)) {
        os_cond_wait(cond, mutex, left > PARK_SLICE ? PARK_SLICE : left);
    }
    os_mutex_unlock(mutex);
    leave_safe(th);
}

/* UNPARK: (object index). */
static int unpark(struct thread *th, value *args, value *result)
{
    value *word;
    int ready, status = find_word(th, args[0], args[1], 0, &word);

    if (status != PRIM_OK) {
        return status;
    }
    /* Before the first PARK, no thread waits. The world lock, under which
     * make_lot marks the buckets made, orders a change of the word before
     * this with a PARK that is making them, which then sees the change. */
    ready = atomic_load_explicit(&lot_ready, memory_order_acquire);
    if (!ready) {
        world_lock();
        ready = atomic_load(&lot_ready);
        world_unlock();
    }
    if (ready) {
        os_mutex_lock(bucket_mutex(word));
        os_cond_broadcast(bucket_cond(word));
        os_mutex_unlock(bucket_mutex(word));
    }
    *result = vm.nil;
    return PRIM_OK;
}

/* COMPARE-AND-SWAP: (object index old new), CAS-SYMBOL-VALUE: (symbol
 * old new), and ATOMIC-ADD: (object index delta). */
static int atomic_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    value *word, old;
    int status = PRIM_OK;

    if (prim == MISER_PRIM_CAS_SYMBOL_VALUE) {
        if (!is_type(args[0], MISER_WIDETAG_SYMBOL)) {
            return prim_type_error(th, args[0], MISER_CLASS_SYMBOL);
        }
        word = special_cell(th, args[0]);
    } else {
        status = find_word(th, args[0], args[1], 1, &word);
    }
    if (status != PRIM_OK) {
        return status;
    }
    if (prim == MISER_PRIM_ATOMIC_ADD) {
        if (!is_fixnum(args[2])) {
            return prim_type_error(th, args[2], MISER_CLASS_FIXNUM);
        }
        old = word_load(word);
        do {
            if (!is_fixnum(old)) {
                return prim_type_error(th, old, MISER_CLASS_FIXNUM);
            }
        } while (!word_cas(word, &old, old + args[2]));
        *result = old + args[2];
        return PRIM_OK;
    }
    old = prim == MISER_PRIM_CAS_SYMBOL_VALUE ? args[1] : args[2];
    if (word_cas(word, &old, prim == MISER_PRIM_CAS_SYMBOL_VALUE ? args[2] : args[3])) {
        if (is_cons(args[0])) {
            remember_cons(word);
        } else if (prim != MISER_PRIM_CAS_SYMBOL_VALUE ||
                   word == &obj(args[0])[MISER_SYMBOL_VALUE]) {
            /* Not a thread-local cell, which is a root. */
            remember(obj(args[0]), word);
        }
    }
    *result = old;
    return PRIM_OK;
}

int thread_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    switch (prim) {
    case MISER_PRIM_MAKE_THREAD:
        return make_thread(th, args[0], result);
    case MISER_PRIM_JOIN_THREAD:
        return join_thread(th, args[0], result);
    case MISER_PRIM_CURRENT_THREAD:
        *result = make_fixnum(th->id);
        return PRIM_OK;
    case MISER_PRIM_THREAD_YIELD:
        os_thread_yield();
        *result = vm.nil;
        return PRIM_OK;
    case MISER_PRIM_INTERRUPT_THREAD:
        return interrupt_thread(th, args[0], result);
    case MISER_PRIM_PARK:
    case MISER_PRIM_PARK_PRECISE:
        return park(th, args, result, prim == MISER_PRIM_PARK_PRECISE);
    case MISER_PRIM_COMPARE_AND_SWAP:
    case MISER_PRIM_CAS_SYMBOL_VALUE:
    case MISER_PRIM_ATOMIC_ADD:
        return atomic_prim(th, prim, args, result);
    case MISER_PRIM_MEMORY_BARRIER:
        atomic_thread_fence(memory_order_seq_cst);
        *result = vm.nil;
        return PRIM_OK;
    default:
        return unpark(th, args, result);
    }
}
