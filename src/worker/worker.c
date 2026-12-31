/* worker.c -- Entry points of the VM in a web worker, in place of main.c.
 *
 * main.c loads a world, runs its program once, and exits. In a worker the
 * world stays loaded: miser_boot loads it and sets up its process, and then
 * miser_call calls one of its functions, by name, as often as wanted, with
 * the same heap. src/worker/api.js makes them the methods boot and call of
 * the module, and sees that they are called in order.
 *
 * All calls come on the thread that loaded the world, Lisp's main thread.
 * The threads that Lisp made go on between the calls.
 */

#include <stdio.h>
#include <stdlib.h>

#include "miser.h"

/* WebAssembly pays for the whole stack at once, so the default is smaller
 * than main.c's. A world can ask for another size when it is saved. */
#define DEFAULT_STACK_BYTES ((size_t)4 * 1024 * 1024)

/* What miser_call returns. */
enum {
    CALL_ANSWERED,      /* the result is the function's */
    CALL_FAILED,        /* the result says why; the world can go on */
    CALL_ENDED          /* the program ended in the call: the world is unusable */
};

int miser_boot(const char *world);
int miser_call(const char *name, size_t name_bytes, const char *argument, size_t argument_bytes);
const char *miser_result(void);
size_t miser_result_bytes(void);

static struct thread main_thread;
static char program[] = "miser";
static char *arguments[] = {program, 0};

/* The text that the last call left, which is valid until the next one: in
 * the Lisp heap or static, or with threads, which can collect after the call,
 * a copy. */
static const char *result_text = "";
static size_t result_bytes;

static void set_result(value v)
{
    result_text = "";
    result_bytes = 0;
    if (is_type(v, MISER_WIDETAG_STRING)) {
        result_text = (const char *)string_bytes(v, &result_bytes);
    }
}

/* Call the initial function, which answers with a string, or with a cons of
 * an exit status and a string or NIL. No Lisp frame is below the call, which
 * is no callback, so a fiber can stay suspended from one call to a later. */
static int serve(unsigned nargs, const value *args)
{
    static char ended[64];
    value answer;
    int status = vm_call(&main_thread, vm.roots[MISER_ROOT_INITIAL_FUNCTION], nargs, args);

    if (status != VM_RETURNED) {
        result_bytes = (size_t)snprintf(ended, sizeof ended,
                                        "the program ended with status %d", status);
        result_text = ended;
        return CALL_ENDED;
    }
    answer = main_thread.acc;
    if (!is_cons(answer)) {
        set_result(answer);
        return CALL_ANSWERED;
    }
    set_result(cdr(answer));
    if (!result_bytes) {
        result_bytes = (size_t)snprintf(ended, sizeof ended, "EXIT was called with code %d",
                                        (int)fixnum_value(car(answer)));
        result_text = ended;
    }
    return CALL_FAILED;
}

/* Return status, having made the main thread safe until wake, so that the
 * others need not wait for it to collect. */
static int rest(int status)
{
#ifdef __EMSCRIPTEN_PTHREADS__
    static char *copy;

    free(copy);
    copy = malloc(result_bytes + 1);
    if (copy) {
        memcpy(copy, result_text, result_bytes);
        result_text = copy;
    } else {
        result_text = "there is no memory for the result";
        result_bytes = strlen(result_text);
        status = status == CALL_ENDED ? CALL_ENDED : CALL_FAILED;
    }
    enter_safe(&main_thread);
#endif
    return status;
}

static void wake(void)
{
#ifdef __EMSCRIPTEN_PTHREADS__
    leave_safe(&main_thread);
#endif
}

/* Load the world in the file named world and set up its process. Return a
 * CALL_ code, CALL_ENDED if the world cannot be loaded, having said why on
 * the standard error stream. */
int miser_boot(const char *world)
{
    const char *problem = os_check_platform();
    size_t stack_bytes;
    long file;

    result_text = "the world cannot be loaded";
    result_bytes = strlen(result_text);
    if (problem) {
        fprintf(stderr, "miser: %s\n", problem);
        return CALL_ENDED;
    }
    file = os_open(world, MISER_OPEN_INPUT);
    if (file < 0) {
        char why[256];

        os_error_message(file, why, sizeof why);
        fprintf(stderr, "miser: %s: %s\n", world, why);
        return CALL_ENDED;
    }
    vm_init();
    vm.argc = 1;
    vm.argv = arguments;
    vm.first_argument = 1;
    if (image_load(file, world, 0) != 0) {
        return CALL_ENDED;
    }
    stack_bytes = vm.image.control_stack_bytes ? vm.image.control_stack_bytes
                                               : DEFAULT_STACK_BYTES;
    if (thread_init(&main_thread, stack_bytes) != 0) {
        fputs("miser: cannot reserve the stacks\n", stderr);
        return CALL_ENDED;
    }
    return rest(serve(1, &vm.nil));
}

/* Call the function that the UTF-8 name names with the UTF-8 argument, and
 * leave its string, or why there is none, for miser_result. */
int miser_call(const char *name, size_t name_bytes, const char *argument, size_t argument_bytes)
{
    struct thread *th = &main_thread;
    value args[2];

    wake();
    args[0] = make_string(th, name, name_bytes);
    if (args[0]) {
        handle_push(th, args[0]);
        args[1] = make_string(th, argument, argument_bytes);
        args[0] = th->handles[th->nhandles - 1]; /* it may have moved */
        handle_pop(th, 1);
        if (args[1]) {
            return rest(serve(2, args));
        }
    }
    result_text = "the heap has no room for the argument";
    result_bytes = strlen(result_text);
    return rest(CALL_FAILED);
}

const char *miser_result(void)
{
    return result_text;
}

size_t miser_result_bytes(void)
{
    return result_bytes;
}
