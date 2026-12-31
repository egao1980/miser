/* sys.c -- The primitives for the operating system.
 *
 * Each wraps functions of os.h: it checks its arguments, converts
 * strings between Lisp and UTF-8, and returns the result, or the
 * negative error code of the function that failed, as a fixnum.
 */

#include <stdlib.h>
#include <string.h>

#ifdef __EMSCRIPTEN_PTHREADS__
#include <emscripten/threading.h>
#endif

#include "miser.h"

/* Seconds from 1900, where universal time starts, to 1970. */
#define UNIX_EPOCH INT64_C(2208988800)

/* The types of a primitive's arguments, a character each: s for a
 * string, n for a string or NIL, f for a fixnum, a for a socket address
 * (a u8-vector of 4 or 16 bytes), and . for anything, which the
 * primitive checks itself; 0 if it is not one of these primitives. */
static const char *signature(unsigned prim)
{
    switch (prim) {
    case MISER_PRIM_OS_OPEN:
        return "sf";
    case MISER_PRIM_OS_SEEK:
        return "fff";
    case MISER_PRIM_OS_WAIT:
    case MISER_PRIM_OS_SOCKET:
    case MISER_PRIM_OS_SOCKET_ADDRESS:
        return "f.";
    case MISER_PRIM_OS_KILL:
    case MISER_PRIM_OS_LISTEN:
    case MISER_PRIM_OS_SHUTDOWN:
    case MISER_PRIM_OS_GET_SOCKET_OPTION:
        return "ff";
    case MISER_PRIM_OS_BIND:
        return "faf";
    case MISER_PRIM_OS_CONNECT_TIMEOUT:
        return "f...";
    case MISER_PRIM_OS_SEND_TO:
        return "f.....";
    case MISER_PRIM_OS_RECEIVE_FROM:
        return "f...";
    case MISER_PRIM_OS_REVERSE_LOOKUP:
        return "a";
    case MISER_PRIM_OS_SOCKET_OPTION:
        return "ff.";
    case MISER_PRIM_OS_POLL:
        return "..";
    case MISER_PRIM_OS_RANDOM_BYTES:
        return "...";
    case MISER_PRIM_OS_TERM_READ:
        return "....";
    case MISER_PRIM_OS_RENAME_FILE:
    case MISER_PRIM_OS_REPLACE_FILE:
    case MISER_PRIM_OS_INSTALL_FILE:
        return "ss";
    case MISER_PRIM_OS_SETENV:
        return "sn";
    case MISER_PRIM_OS_STAT:
    case MISER_PRIM_OS_DELETE_FILE:
    case MISER_PRIM_OS_MAKE_DIRECTORY:
    case MISER_PRIM_OS_DELETE_DIRECTORY:
    case MISER_PRIM_OS_DELETE_TREE:
    case MISER_PRIM_OS_MAKE_EXECUTABLE:
    case MISER_PRIM_OS_LIST_DIRECTORY:
    case MISER_PRIM_OS_TRUENAME:
    case MISER_PRIM_OS_GETENV:
    case MISER_PRIM_OS_LOOKUP:
        return "s";
    case MISER_PRIM_OS_CURRENT_DIRECTORY:
        return "n";
    case MISER_PRIM_OS_CLOSE:
    case MISER_PRIM_OS_ACCEPT_NONBLOCKING:
    case MISER_PRIM_OS_FILE_SIZE:
    case MISER_PRIM_OS_TERMINAL_P:
    case MISER_PRIM_OS_SLEEP:
    case MISER_PRIM_OS_ERROR_MESSAGE:
    case MISER_PRIM_OS_SOCKET_ERROR_KIND:
    case MISER_PRIM_OS_LOCAL_TIME_ZONE:
    case MISER_PRIM_OS_SOCKET_DESCRIPTOR:
    case MISER_PRIM_OS_DETACH_SOCKET:
        return "f";
    case MISER_PRIM_OS_UNIVERSAL_TIME:
    case MISER_PRIM_OS_UNIX_TIME_MICROSECONDS:
    case MISER_PRIM_OS_REAL_TIME:
    case MISER_PRIM_OS_RUN_TIME:
    case MISER_PRIM_OS_OPEN_TEMPORARY_FILE:
    case MISER_PRIM_OS_COMMAND_LINE:
    case MISER_PRIM_OS_ENVIRON:
    case MISER_PRIM_OS_MACHINE_INFO:
    case MISER_PRIM_OS_SPAWN:
    case MISER_PRIM_OS_EXECUTABLE_PATH:
    case MISER_PRIM_OS_PROCESS_ID:
    case MISER_PRIM_IMAGE_ARGUMENTS:
    case MISER_PRIM_OS_TERM_ENABLE_RAW:
    case MISER_PRIM_OS_TERM_DISABLE_RAW:
    case MISER_PRIM_OS_TERM_SIZE:
        return "";
    default:
        return 0;
    }
}

static int check(struct thread *th, const value *args, const char *types)
{
    unsigned i;

    for (i = 0; types[i]; i++) {
        if (types[i] == '.') {
            continue;
        }
        if (types[i] == 'a') {
            if (!is_type(args[i], MISER_WIDETAG_U8_VECTOR) ||
                (header_info(obj(args[i])[0]) != 4 && header_info(obj(args[i])[0]) != 16)) {
                return prim_type_error(th, args[i], MISER_CLASS_U8_VECTOR);
            }
            continue;
        }
        if (types[i] == 'f' ? !is_fixnum(args[i])
                            : !is_type(args[i], MISER_WIDETAG_STRING) &&
                                  !(types[i] == 'n' && args[i] == vm.nil)) {
            return prim_type_error(th, args[i], types[i] == 'f' ? MISER_CLASS_FIXNUM
                                                                : MISER_CLASS_SIMPLE_STRING);
        }
    }
    return PRIM_OK;
}

/* v, a descriptor or process id, or -1 if it is not a fixnum from 0 to
 * INT32_MAX. */
static long small(value v)
{
    return is_fixnum(v) && v >= make_fixnum(0) && v <= make_fixnum(INT32_MAX)
               ? (long)fixnum_value(v) : -1;
}

/* Forget the deadlines of reads from fd that the thread would resume: fd is
 * closed or detached, or its receive timeout changes. */
static void forget_read_deadlines(struct thread *th, long fd)
{
    unsigned kept = 0, i;

    for (i = 0; i < th->nread_deadlines; i++) {
        if (th->read_deadlines[i].fd != fd) {
            th->read_deadlines[kept++] = th->read_deadlines[i];
        }
    }
    th->nread_deadlines = kept;
}

/* The result is a new string of s. */
static int string_result(struct thread *th, const char *s, value *result)
{
    size_t n = strlen(s);

    *result = make_string(th, s, n);
    return *result ? PRIM_OK : prim_heap_error(th, 3 * n + 32);
}

/* The result is a new simple vector of new strings of the n strings. */
static int strings_result(struct thread *th, char **strings, size_t n, value *result)
{
    value v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, n);
    size_t i;

    if (!v) {
        return prim_heap_error(th, (n + 1) * WORD_BYTES);
    }
    handle_push(th, v);
    for (i = 0; i < n; i++) {
        const char *s = strings[i] ? strings[i] : "";
        value string = make_string(th, s, strlen(s));

        if (!string) {
            handle_pop(th, 1);
            return prim_heap_error(th, 3 * strlen(s) + 32);
        }
        store(obj(v), 1 + i, string);
    }
    handle_pop(th, 1);
    *result = v;
    return PRIM_OK;
}

/* A new array of the c_strings of the n strings of the simple vector v,
 * ending with 0, or 0 if memory runs out or a string holds a zero. */
static char **c_strings(value v, size_t n)
{
    char **strings = calloc(n + 1, sizeof *strings);
    size_t i;

    for (i = 0; strings && i < n; i++) {
        strings[i] = c_string(obj(v)[1 + i]);
        if (!strings[i]) {
            os_free_strings(strings, i);
            return 0;
        }
    }
    return strings;
}

/* The type error of the first element of the simple vector v, with n
 * elements, that is not a string, or PRIM_OK. */
static int check_strings(struct thread *th, value v, size_t n)
{
    size_t i;

    for (i = 0; i < n; i++) {
        if (!is_type(obj(v)[1 + i], MISER_WIDETAG_STRING)) {
            return prim_type_error(th, obj(v)[1 + i], MISER_CLASS_SIMPLE_STRING);
        }
    }
    return PRIM_OK;
}

/* OS-SPAWN: (program environment directory search input output error group).
 * The result vector is made first, so that a process is never started
 * and lost for want of memory. */
static int spawn(struct thread *th, value *args, value *result)
{
    value program = args[0], environment = args[1], v;
    int shell = is_type(program, MISER_WIDETAG_STRING), status;
    size_t n = 1, count = 0, i;
    char **argv = 0, **env = 0, *directory;
    long streams[3], pid;

    if (!shell) {
        if (!is_type(program, MISER_WIDETAG_SIMPLE_VECTOR) || !header_info(obj(program)[0])) {
            return prim_type_error(th, program, MISER_CLASS_SIMPLE_VECTOR);
        }
        n = header_length(obj(program)[0]);
        status = check_strings(th, program, n);
        if (status != PRIM_OK) {
            return status;
        }
    }
    if (environment != vm.nil) {
        if (!is_type(environment, MISER_WIDETAG_SIMPLE_VECTOR)) {
            return prim_type_error(th, environment, MISER_CLASS_SIMPLE_VECTOR);
        }
        count = header_length(obj(environment)[0]);
        status = check_strings(th, environment, count);
        if (status != PRIM_OK) {
            return status;
        }
    }
    if (args[2] != vm.nil && !is_type(args[2], MISER_WIDETAG_STRING)) {
        return prim_type_error(th, args[2], MISER_CLASS_SIMPLE_STRING);
    }
    for (i = 0; i < 3; i++) {
        value s = args[4 + i];

        if (s == vm.nil) {
            streams[i] = OS_STREAM_INHERIT;
        } else if (s == vm.t) {
            streams[i] = OS_STREAM_PIPE;
        } else if (s == make_fixnum(MISER_SPAWN_NULL)) {
            streams[i] = OS_STREAM_NULL;
        } else if (s == make_fixnum(MISER_SPAWN_OUTPUT) && i == 2) {
            streams[i] = OS_STREAM_OUTPUT;
        } else if (small(s) >= 0) {
            streams[i] = small(s);
        } else {
            return prim_type_error(th, s, MISER_CLASS_FIXNUM);
        }
    }
    v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 4);
    if (!v) {
        return prim_heap_error(th, 5 * WORD_BYTES);
    }
    program = args[0];
    environment = args[1];
    if (shell) {
        argv = calloc(2, sizeof *argv);
        if (argv) {
            argv[0] = c_string(program);
            if (!argv[0]) {
                free(argv);
                argv = 0;
            }
        }
    } else {
        argv = c_strings(program, n);
    }
    env = environment == vm.nil ? 0 : c_strings(environment, count);
    directory = args[2] == vm.nil ? 0 : c_string(args[2]);
    pid = argv && (environment == vm.nil || env) && (args[2] == vm.nil || directory)
              ? os_spawn(argv, env, shell, args[3] != vm.nil, directory, args[7] != vm.nil, streams)
              : os_invalid();
    if (argv) {
        os_free_strings(argv, shell ? 1 : n);
    }
    if (env) {
        os_free_strings(env, count);
    }
    free(directory);
    if (pid < 0) {
        *result = os_error_kind(pid) == OS_ERROR_MISSING ? vm.nil : make_fixnum(pid);
        return PRIM_OK;
    }
    obj(v)[1] = make_fixnum(pid);
    for (i = 0; i < 3; i++) {
        obj(v)[2 + i] = streams[i] >= 0 ? make_fixnum(streams[i]) : vm.nil;
    }
    *result = v;
    return PRIM_OK;
}
/* The address in v, which check has found to be 4 or 16 bytes long,
 * and the port; return 0 if the port is out of range. */
static int address_of(value v, value port, struct os_address *a)
{
    a->length = header_length(obj(v)[0]);
    memcpy(a->bytes, obj(v) + 1, a->length);
    a->port = (int)(fixnum_value(port) & 0xFFFF);
    return fixnum_value(port) >= 0 && fixnum_value(port) <= 0xFFFF;
}

/* The result is a new #(address port), or #(count address port) unless
 * count is negative. */
static int address_result(struct thread *th, const struct os_address *a, long count,
                          value *result)
{
    value bytes = alloc_object(th, MISER_WIDETAG_U8_VECTOR, a->length), v;
    int i = 1;

    if (!bytes) {
        return prim_heap_error(th, 4 * WORD_BYTES);
    }
    memcpy(obj(bytes) + 1, a->bytes, a->length);
    handle_push(th, bytes);
    v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, count < 0 ? 2 : 3);
    handle_pop(th, 1);
    if (!v) {
        return prim_heap_error(th, 4 * WORD_BYTES);
    }
    if (count >= 0) {
        obj(v)[i++] = make_fixnum(count);
    }
    obj(v)[i++] = bytes;
    obj(v)[i] = make_fixnum(a->port);
    *result = v;
    return PRIM_OK;
}

/* Validate addr (4- or 16-byte u8-vector) and port (fixnum in 0..65535)
 * into *a. Return a trap status on type error, or PRIM_OK with *ok = 1 on
 * success, or PRIM_OK with *ok = 0 and *result = os_invalid() if the port
 * is out of range. */
static int parse_address(struct thread *th, value addr, value port, struct os_address *a,
                         int *ok, value *result)
{
    *ok = 0;
    if (!is_type(addr, MISER_WIDETAG_U8_VECTOR) ||
        (header_info(obj(addr)[0]) != 4 && header_info(obj(addr)[0]) != 16)) {
        return prim_type_error(th, addr, MISER_CLASS_U8_VECTOR);
    }
    if (!is_fixnum(port)) {
        return prim_type_error(th, port, MISER_CLASS_FIXNUM);
    }
    if (!address_of(addr, port, a)) {
        *result = make_fixnum(os_invalid());
        return PRIM_OK;
    }
    *ok = 1;
    return PRIM_OK;
}

/* OS-SEND-TO: (fd object start end address port), and OS-RECEIVE-FROM:
 * (fd object start end). */
static int datagram(struct thread *th, unsigned prim, value *args, value *result)
{
    int sending = prim == MISER_PRIM_OS_SEND_TO;
    int has_dest = 0;
    struct os_address a;
    unsigned char local[SAFE_BYTES_LOCAL], *bytes, *copied = 0;
    size_t length;
    value holder;
    int status = prepare_safe_bytes(th, args[1], args[2], args[3], !sending, SIZE_MAX, local,
                                    &bytes, &length, &holder, &copied);
    long n;

    if (status != PRIM_OK) {
        return status;
    }
    if (sending && (args[4] != vm.nil || args[5] != vm.nil)) {
        status = parse_address(th, args[4], args[5], &a, &has_dest, result);
        if (status != PRIM_OK || !has_dest) {
            free(copied);
            return status;
        }
    }
    status = enter_safe_holding(th, holder);
    if (status != PRIM_OK) {
        free(copied);
        return status;
    }
    n = sending ? os_send_to(small(args[0]), bytes, length, has_dest ? &a : 0)
                : os_receive_from(small(args[0]), bytes, length, &a);
    leave_safe_holding(th);
    free(copied);
    if (sending || n < 0) {
        *result = n < 0 && os_error_kind(n) == OS_ERROR_INTERRUPTED ? vm.nil : make_fixnum(n);
        return PRIM_OK;
    }
    return address_result(th, &a, n, result);
}

/* OS-LOOKUP: (host), with the host's name as UTF-8. */
static int lookup(struct thread *th, const char *host, value *result)
{
    struct os_address *list;
    size_t count, i;
    long code;
    value v;
    int status = PRIM_OK;

    enter_safe(th);
    code = os_lookup(host, &list, &count);
    leave_safe(th);
    v = code < 0 || !count ? 0 : alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, count);

    *result = code < 0 ? make_fixnum(code) : vm.nil;
    if (v) {
        handle_push(th, v);
        for (i = 0; i < count && status == PRIM_OK; i++) {
            value bytes = alloc_object(th, MISER_WIDETAG_U8_VECTOR, list[i].length);

            if (bytes) {
                memcpy(obj(bytes) + 1, list[i].bytes, list[i].length);
                store(obj(v), 1 + i, bytes);
            } else {
                status = prim_heap_error(th, 4 * WORD_BYTES);
            }
        }
        handle_pop(th, 1);
        *result = v;
    } else if (code >= 0 && count) {
        status = prim_heap_error(th, (count + 1) * WORD_BYTES);
    }
    free(list);
    return status;
}

/* OS-POLL: (fds timeout). */
static int wait_for_input(struct thread *th, value *args, value *result)
{
    value fds = args[0], timeout = args[1], v;
    size_t n, i;
    long *list, count;
    unsigned char *ready;

    if (!is_type(fds, MISER_WIDETAG_SIMPLE_VECTOR)) {
        return prim_type_error(th, fds, MISER_CLASS_SIMPLE_VECTOR);
    }
    n = header_length(obj(fds)[0]);
    for (i = 0; i < n; i++) {
        if (small(obj(fds)[1 + i]) < 0) {
            return prim_type_error(th, obj(fds)[1 + i], MISER_CLASS_FIXNUM);
        }
    }
    if (timeout != vm.nil && (!is_fixnum(timeout) || fixnum_value(timeout) < 0)) {
        return prim_type_error(th, timeout, MISER_CLASS_FIXNUM);
    }
    list = malloc(n * sizeof *list + 1);
    ready = malloc(n + 1);
    if (!list || !ready) {
        free(list);
        free(ready);
        return prim_heap_error(th, (n + 1) * WORD_BYTES);
    }
    for (i = 0; i < n; i++) {
        list[i] = small(obj(fds)[1 + i]);
    }
    enter_safe(th);
    {
        int64_t timeout_us = timeout == vm.nil ? -1 : fixnum_value(timeout);

        if (timeout_us == 0) {
            count = os_poll(list, n, 0, ready);
        } else {
            int64_t deadline = timeout_us < 0 ? 0 : os_real_time() + timeout_us;

            for (;;) {
                int64_t slice = interruptible_slice(th, timeout_us >= 0, deadline);

                if (slice <= 0) {
                    count = (long)slice;
                    break;
                }
                count = os_poll(list, n, slice, ready);
                if (count != 0 || (timeout_us >= 0 && os_real_time() >= deadline)) {
                    break;
                }
            }
        }
    }
    leave_safe(th);
    /* Made after the wait, during which a collection may run. */
    v = count < 0 ? 0 : alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, n);
    for (i = 0; v && i < n; i++) {
        obj(v)[1 + i] = count > 0 && ready[i] ? vm.t : vm.nil;
    }
    free(list);
    free(ready);
    if (count >= 0 && !v) {
        return prim_heap_error(th, (n + 1) * WORD_BYTES);
    }
    *result = count >= 0 ? v : os_error_kind(count) == OS_ERROR_INTERRUPTED ? vm.nil
                                                                         : make_fixnum(count);
    return PRIM_OK;
}

/* The primitives that take a path, or two, and return the code of a
 * function of it. */
static long by_path(unsigned prim, const char *path, const char *other)
{
    switch (prim) {
    case MISER_PRIM_OS_DELETE_FILE:
        return os_delete_file(path);
    case MISER_PRIM_OS_RENAME_FILE:
        return os_rename_file(path, other);
    case MISER_PRIM_OS_REPLACE_FILE:
        return os_replace_file(path, other);
    case MISER_PRIM_OS_INSTALL_FILE:
        return os_install_file(path, other);
    case MISER_PRIM_OS_MAKE_DIRECTORY:
        return os_make_directory(path);
    case MISER_PRIM_OS_MAKE_EXECUTABLE:
        return os_make_executable(path);
    case MISER_PRIM_OS_DELETE_TREE:
        return os_delete_tree(path);
    case MISER_PRIM_OS_SETENV:
        return os_setenv(path, other);
    default:
        return os_delete_directory(path);
    }
}

struct next_world next_world;

/* A new copy of the string s, or 0. */
static char *copy(const char *s)
{
    size_t n = strlen(s) + 1;
    char *t = malloc(n);

    return t ? memcpy(t, s, n) : 0;
}

/* Check the world on descriptor, opening path ourselves if it is NIL.
 * The caller frees *file and closes any file we opened. */
static const char *world_problem(value path, value descriptor, char **file, long *fd,
                                 char *why, size_t bytes)
{
    char *name = c_string(path);
    int64_t position = -1;
    int ok;

    *fd = -1;
    if (descriptor == vm.nil) {
        *file = name ? image_world_name(name) : 0;
        free(name);
    } else {
        *file = name;
    }
    if (!*file) {
        return "the name is not a file name";
    }
    if (descriptor == vm.nil) {
        *fd = os_open(*file, MISER_OPEN_INPUT);
        if (*fd < 0) {
            os_error_message(*fd, why, bytes);
            return why;
        }
    } else {
        *fd = small(descriptor);
        if (*fd <= 2 || (position = os_seek(*fd, 0, 1)) < 0) {
            return "the stream must be a seekable file other than a standard stream";
        }
    }
    ok = image_check(*fd, 0, why, bytes);
    /* os_read_file can move the file pointer on Windows. */
    if (position >= 0 && os_seek(*fd, position, 0) < 0) {
        return "cannot restore the file position";
    }
    return ok ? 0 : why;
}

/* RUN-WORLD: (path fd arguments control-stack-size start). Borrow the
 * stream's descriptor until committing to the new world. The loader
 * then owns the open file, however it was opened. */
static int run_world(struct thread *th, value *args, value *result)
{
    value descriptor = args[1], arguments = args[2], stack = args[3];
    const char *problem;
    char why[256], *file = 0, **argv = 0;
    size_t n, i;
    long fd;
    int alone, status;

    if (!is_type(args[0], MISER_WIDETAG_STRING)) {
        return prim_type_error(th, args[0], MISER_CLASS_SIMPLE_STRING);
    }
    if (descriptor != vm.nil && !is_fixnum(descriptor)) {
        return prim_type_error(th, descriptor, MISER_CLASS_FIXNUM);
    }
    if (!is_type(arguments, MISER_WIDETAG_SIMPLE_VECTOR)) {
        return prim_type_error(th, arguments, MISER_CLASS_SIMPLE_VECTOR);
    }
    n = header_length(obj(arguments)[0]);
    status = check_strings(th, arguments, n);
    if (status != PRIM_OK) {
        return status;
    }
    if (stack != vm.nil && (!is_fixnum(stack) || fixnum_value(stack) <= 0 ||
                            !valid_stack_size((uint64_t)fixnum_value(stack)))) {
        return prim_type_error(th, stack, MISER_CLASS_FIXNUM);
    }
    world_lock();
    alone = vm.threads == th && !th->next;
    world_unlock();
    if (!alone) {
        return string_result(th, "other threads run", result);
    }
    if (th->callbacks > 0) {
        return string_result(th, "a foreign function that called Lisp has not returned", result);
    }
#ifdef MISER_WORKER
    return string_result(th, "a web worker keeps the world it has", result);
#endif
    problem = world_problem(args[0], descriptor, &file, &fd, why, sizeof why);
    if (problem) {
        goto cleanup;
    }
    argv = calloc(n + 3, sizeof *argv);
    for (i = 0; argv && i < n + 2; i++) {
        argv[i] = i == 0 ? copy(vm.argc > 0 && vm.argv[0] ? vm.argv[0] : "miser")
                  : i == 1 ? copy(file)
                  : c_string(obj(arguments)[1 + (i - 2)]);
        if (!argv[i]) {
            break;
        }
    }
    if (!argv || i < n + 2) {
        problem = "the arguments cannot be passed on";
        goto cleanup;
    }
    if (args[4] == vm.nil) {
        *result = vm.nil;
        status = PRIM_OK;
        goto cleanup;
    }
    next_world.path = file;
    next_world.fd = fd;
    next_world.argv = argv;
    next_world.argc = (int)(n + 2);
    next_world.control_stack_bytes =
        stack == vm.nil ? 0 : (size_t)fixnum_value(stack) * 1024 * 1024;
    th->exit_code = VM_RUN_WORLD;
    return PRIM_EXIT;

cleanup:
    if (argv) {
        os_free_strings(argv, n + 2);
    }
    free(file);
    if (descriptor == vm.nil && fd >= 0) {
        os_close(fd);
    }
    return problem ? string_result(th, problem, result) : status;
}

#ifdef __EMSCRIPTEN_PTHREADS__
/* host_call on a thread other than the VM's worker, which runs the function
 * when it next waits or is in its event loop. The thread is safe until then,
 * so that others can collect, and JavaScript reads copies of the strings. */
static char *host_call_from_thread(struct thread *th, const unsigned char *name, size_t name_bytes,
                                   const unsigned char *argument, size_t argument_bytes,
                                   size_t *bytes, int *failed)
{
    unsigned char *copy = malloc(name_bytes + argument_bytes + 1);
    char *answer;

    if (!copy) {
        return 0;
    }
    memcpy(copy, name, name_bytes);
    memcpy(copy + name_bytes, argument, argument_bytes);
    enter_safe(th);
    answer = host_call(copy, name_bytes, copy + name_bytes, argument_bytes, bytes, failed);
    leave_safe(th);
    free(copy);
    return answer;
}
#endif

/* HOST-CALL: (name argument). JavaScript reads the strings where they lie: it
 * cannot call Lisp back, so nothing moves meanwhile. */
static int call_host(struct thread *th, value *args, value *result)
{
    int status = check(th, args, "ss");
#ifdef MISER_WORKER
    const unsigned char *name, *argument;
    size_t name_bytes, argument_bytes, bytes = 0;
    int failed = 0;
    char *answer;
    value v;

    if (status != PRIM_OK) {
        return status;
    }
    name = string_bytes(args[0], &name_bytes);
    argument = string_bytes(args[1], &argument_bytes);
#ifdef __EMSCRIPTEN_PTHREADS__
    if (!emscripten_is_main_runtime_thread()) {
        answer = host_call_from_thread(th, name, name_bytes, argument, argument_bytes, &bytes,
                                       &failed);
    } else
#endif
    {
        answer = host_call(name, name_bytes, argument, argument_bytes, &bytes, &failed);
    }
    v = answer ? make_string(th, answer, bytes) : 0;
    free(answer);
    if (v && failed) {
        handle_push(th, v);
        v = make_cons(th, v, vm.nil);
        handle_pop(th, 1);
    }
    if (!v) {
        return prim_heap_error(th, 3 * bytes + 32);
    }
    *result = v;
#else
    *result = vm.nil;
#endif
    return status;
}

int sys_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    const char *types = signature(prim);
    char *path = 0, *other = 0, *text = 0, **names = 0;
    char machine[3][256];
    struct os_address address;
    struct os_stat st;
    size_t count = 0;
    int64_t n;
    long code;
    int status;

    if (prim == MISER_PRIM_RUN_WORLD) {
        return run_world(th, args, result);
    }
    if (prim == MISER_PRIM_HOST_CALL) {
        return call_host(th, args, result);
    }
    if (!types) {
        return prim_type_error(th, make_fixnum(prim), MISER_CLASS_FIXNUM);
    }
    status = check(th, args, types);
    if (status != PRIM_OK) {
        return status;
    }
    if (types[0] == 's' || (types[0] == 'n' && args[0] != vm.nil)) {
        int second = types[1] == 's' || (types[1] == 'n' && args[1] != vm.nil);

        path = c_string(args[0]);
        other = path && second ? c_string(args[1]) : 0;
        if (!path || (second && !other)) {
            free(path);
            free(other);
            *result = make_fixnum(os_invalid());
            return PRIM_OK;
        }
    }
    switch (prim) {
    case MISER_PRIM_OS_OPEN_TEMPORARY_FILE:
        enter_safe(th);
        code = os_open_temporary_file();
        leave_safe(th);
        *result = make_fixnum(code);
        break;
    case MISER_PRIM_OS_OPEN:
        n = fixnum_value(args[1]);
        enter_safe(th);
        code = os_open(path, (unsigned)n);
        leave_safe(th);
        *result = make_fixnum(code);
        if (code < 0 && ((os_error_kind(code) == OS_ERROR_MISSING &&
                          (n & MISER_OPEN_NIL_IF_MISSING)) ||
                         (os_error_kind(code) == OS_ERROR_EXISTS && (n & MISER_OPEN_NIL_IF_EXISTS)))) {
            *result = vm.nil;
        }
        break;
    case MISER_PRIM_OS_CLOSE: {
        long fd = small(args[0]);

        forget_read_deadlines(th, fd);
        *result = make_fixnum(os_close(fd));
        break;
    }
    case MISER_PRIM_OS_SEEK:
        n = fixnum_value(args[2]);
        *result = make_fixnum(n < 0 || n > 2 ? os_invalid()
                              : os_seek(small(args[0]), fixnum_value(args[1]), (int)n));
        break;
    case MISER_PRIM_OS_FILE_SIZE:
        *result = make_fixnum(os_file_size(small(args[0])));
        break;
    case MISER_PRIM_OS_TERMINAL_P:
        *result = os_terminal(small(args[0])) ? vm.t : vm.nil;
        break;
    case MISER_PRIM_OS_STAT:
        code = os_stat(path, &st);
        if (code < 0) {
            *result = os_error_kind(code) == OS_ERROR_MISSING ? vm.nil : make_fixnum(code);
            break;
        }
        *result = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 3);
        if (!*result) {
            status = prim_heap_error(th, 4 * WORD_BYTES);
            break;
        }
        obj(*result)[1] = make_fixnum(st.kind);
        obj(*result)[2] = make_fixnum(st.size);
        obj(*result)[3] = make_fixnum(st.modified + UNIX_EPOCH);
        break;
    case MISER_PRIM_OS_DELETE_FILE:
    case MISER_PRIM_OS_RENAME_FILE:
    case MISER_PRIM_OS_REPLACE_FILE:
    case MISER_PRIM_OS_INSTALL_FILE:
    case MISER_PRIM_OS_MAKE_DIRECTORY:
    case MISER_PRIM_OS_DELETE_DIRECTORY:
    case MISER_PRIM_OS_DELETE_TREE:
    case MISER_PRIM_OS_SETENV:
    case MISER_PRIM_OS_MAKE_EXECUTABLE:
        *result = make_fixnum(by_path(prim, path, other));
        break;
    case MISER_PRIM_OS_LIST_DIRECTORY:
        code = os_list_directory(path, &names, &count);
        if (code < 0) {
            *result = os_error_kind(code) == OS_ERROR_MISSING ? vm.nil : make_fixnum(code);
        } else {
            status = strings_result(th, names, count, result);
            os_free_strings(names, count);
        }
        break;
    case MISER_PRIM_OS_CURRENT_DIRECTORY:
    case MISER_PRIM_OS_TRUENAME:
        if (path && prim == MISER_PRIM_OS_CURRENT_DIRECTORY) {
            *result = make_fixnum(os_set_current_directory(path));
            break;
        }
        code = path ? os_truename(path, &text) : os_current_directory(&text);
        if (code < 0) {
            *result = make_fixnum(code);
        } else {
            status = string_result(th, text, result);
        }
        break;
    case MISER_PRIM_OS_UNIVERSAL_TIME:
        *result = make_fixnum(os_unix_time() + UNIX_EPOCH);
        break;
    case MISER_PRIM_OS_UNIX_TIME_MICROSECONDS:
        *result = make_fixnum(os_unix_time_microseconds());
        break;
    case MISER_PRIM_OS_REAL_TIME:
        *result = make_fixnum(os_real_time());
        break;
    case MISER_PRIM_OS_RUN_TIME:
        *result = make_fixnum(os_run_time());
        break;
    case MISER_PRIM_OS_SLEEP:
        if (fixnum_value(args[0]) > 0) {
            thread_sleep(th, fixnum_value(args[0]));
        }
        *result = make_fixnum(0);
        break;
    case MISER_PRIM_OS_GETENV:
        text = os_getenv(path);
        *result = vm.nil;
        if (text) {
            status = string_result(th, text, result);
        }
        break;
    case MISER_PRIM_OS_ENVIRON:
        code = os_environ(&names, &count);
        if (code < 0) {
            *result = make_fixnum(code);
        } else {
            status = strings_result(th, names, count, result);
            os_free_strings(names, count);
        }
        break;
    case MISER_PRIM_OS_COMMAND_LINE:
    case MISER_PRIM_IMAGE_ARGUMENTS: {
        int argc = vm.argc, first = 0;
        char **argv = vm.argv;

        if (prim == MISER_PRIM_IMAGE_ARGUMENTS) {
            first = vm.first_argument < argc ? vm.first_argument : argc;
        }
        status = strings_result(th, argv ? argv + first : 0, argv ? (size_t)(argc - first) : 0,
                                result);
        break;
    }
    case MISER_PRIM_OS_PROCESS_ID:
        *result = make_fixnum(os_process_id());
        break;
    case MISER_PRIM_OS_RANDOM_BYTES: {
        unsigned char *bytes;
        size_t length;
        value holder;

        status = byte_range(th, args[0], args[1], args[2], 1, &bytes, &length, &holder);
        if (status == PRIM_OK) {
            status = enter_safe_holding(th, holder);
        }
        if (status != PRIM_OK) {
            break;
        }
        code = os_random_bytes(bytes, length);
        leave_safe_holding(th);
        *result = make_fixnum(code);
        break;
    }
    case MISER_PRIM_OS_EXECUTABLE_PATH:
        code = os_executable_path(&text);
        *result = make_fixnum(code);
        if (code == 0) {
            status = string_result(th, text, result);
        }
        break;
    case MISER_PRIM_OS_MACHINE_INFO: {
        char *parts[3];

        os_machine(machine[0], machine[1], machine[2], sizeof machine[0]);
        parts[0] = machine[0];
        parts[1] = machine[1];
        parts[2] = machine[2];
        status = strings_result(th, parts, 3, result);
        break;
    }
    case MISER_PRIM_OS_SPAWN:
        return spawn(th, args, result);
    case MISER_PRIM_OS_WAIT: {
        int64_t exit_status = 0;

        code = small(args[0]);
        if (code > 0) {
            enter_safe(th);
            code = os_wait(code, args[1] != vm.nil, &exit_status);
            leave_safe(th);
        } else {
            code = os_invalid();
        }
        *result = code < 0 ? make_fixnum(code) : code ? make_fixnum(exit_status) : vm.nil;
        break;
    }
    case MISER_PRIM_OS_KILL:
        n = fixnum_value(args[1]);
        code = small(args[0]);
        *result = make_fixnum(code > 0 && n >= 0 && n < 128 ? os_kill(code, (int)n) : os_invalid());
        break;
    case MISER_PRIM_OS_SOCKET:
        n = fixnum_value(args[0]);
        *result = make_fixnum(n == 4 || n == 6 ? os_socket(n == 6, args[1] != vm.nil)
                                               : os_invalid());
        break;
    case MISER_PRIM_OS_BIND:
        code = address_of(args[1], args[2], &address) ? os_bind(small(args[0]), &address)
                                                      : os_invalid();
        *result = make_fixnum(code);
        break;
    case MISER_PRIM_OS_CONNECT_TIMEOUT: {
        int resume = args[1] == vm.nil;

        if (args[3] != vm.nil && (!is_fixnum(args[3]) || fixnum_value(args[3]) < 0)) {
            status = prim_type_error(th, args[3], MISER_CLASS_FIXNUM);
            break;
        }
        if (!resume) {
            int ok;

            status = parse_address(th, args[1], args[2], &address, &ok, result);
            if (status != PRIM_OK || !ok) {
                break;
            }
        }
        enter_safe(th);
        code = os_connect_timeout(small(args[0]), resume ? 0 : &address,
                                  args[3] == vm.nil ? -1 : fixnum_value(args[3]));
        leave_safe(th);
        *result = code < 0 && os_error_kind(code) == OS_ERROR_INTERRUPTED ? vm.nil
                                                                          : make_fixnum(code);
        break;
    }
    case MISER_PRIM_OS_LISTEN:
        n = fixnum_value(args[1]);
        *result = make_fixnum(os_listen(small(args[0]), n < 0 ? 0 : n > 4096 ? 4096 : (int)n));
        break;
    case MISER_PRIM_OS_ACCEPT_NONBLOCKING:
        enter_safe(th);
        code = os_accept_nonblocking(small(args[0]));
        leave_safe(th);
        *result = code < 0 && os_error_kind(code) == OS_ERROR_INTERRUPTED ? vm.nil
                                                                          : make_fixnum(code);
        break;
    case MISER_PRIM_OS_SOCKET_ADDRESS:
        code = os_socket_address(small(args[0]), args[1] != vm.nil, &address);
        *result = make_fixnum(code);
        if (code == 0) {
            status = address_result(th, &address, -1, result);
        }
        break;
    case MISER_PRIM_OS_SEND_TO:
    case MISER_PRIM_OS_RECEIVE_FROM:
        status = datagram(th, prim, args, result);
        break;
    case MISER_PRIM_OS_LOOKUP:
        status = lookup(th, path, result);
        break;
    case MISER_PRIM_OS_REVERSE_LOOKUP:
        address_of(args[0], make_fixnum(0), &address);
        enter_safe(th);
        code = os_reverse_lookup(&address, &text);
        leave_safe(th);
        if (code < 0) {
            *result = make_fixnum(code);
        } else {
            status = string_result(th, text, result);
        }
        break;
    case MISER_PRIM_OS_POLL:
        status = wait_for_input(th, args, result);
        break;
    case MISER_PRIM_OS_SOCKET_OPTION:
        n = fixnum_value(args[1]);
        if ((n >= MISER_SOCKET_REUSE_ADDRESS && n <= MISER_SOCKET_IPV6_ONLY) ||
            n == MISER_SOCKET_EXCLUSIVE_ADDRESS) {
            *result = make_fixnum(os_socket_option(small(args[0]), (int)n, args[2] != vm.nil));
        } else if (n >= MISER_SOCKET_RECEIVE_TIMEOUT && n <= MISER_SOCKET_SEND_BUFFER) {
            if (n == MISER_SOCKET_RECEIVE_TIMEOUT) {
                forget_read_deadlines(th, small(args[0]));
            }
            if (args[2] == vm.nil &&
                (n == MISER_SOCKET_RECEIVE_TIMEOUT || n == MISER_SOCKET_SEND_TIMEOUT)) {
                *result = make_fixnum(os_socket_option(small(args[0]), (int)n, 0));
            } else if (!is_fixnum(args[2]) || fixnum_value(args[2]) < 0) {
                status = prim_type_error(th, args[2], MISER_CLASS_FIXNUM);
            } else {
                *result = make_fixnum(os_socket_option(small(args[0]), (int)n, fixnum_value(args[2])));
            }
        } else {
            *result = make_fixnum(os_invalid());
        }
        break;
    case MISER_PRIM_OS_GET_SOCKET_OPTION: {
        int64_t val = 0;

        n = fixnum_value(args[1]);
        if (n >= MISER_SOCKET_REUSE_ADDRESS && n <= MISER_SOCKET_EXCLUSIVE_ADDRESS) {
            code = os_get_socket_option(small(args[0]), (int)n, &val);
            *result = make_fixnum(code < 0 ? code : val);
        } else {
            *result = make_fixnum(os_invalid());
        }
        break;
    }
    case MISER_PRIM_OS_SHUTDOWN:
        n = fixnum_value(args[1]);
        *result = make_fixnum(n >= 0 && n <= 2 ? os_shutdown(small(args[0]), (int)n) : os_invalid());
        break;
    case MISER_PRIM_OS_SOCKET_ERROR_KIND:
        *result = make_fixnum(os_socket_error_kind((long)fixnum_value(args[0])));
        break;
    case MISER_PRIM_OS_SOCKET_DESCRIPTOR:
    case MISER_PRIM_OS_DETACH_SOCKET: {
        long fd = small(args[0]);
        uintptr_t native = 0;

        code = os_socket_descriptor(fd, &native);

        /* Make the integer first, so that nothing can fail once the VM
         * has given the descriptor up. */
        if (code == 0) {
            status = integer_from_u64(th, native, result);
            if (status != PRIM_OK) {
                break;
            }
            if (prim == MISER_PRIM_OS_DETACH_SOCKET) {
                code = os_socket_detach(fd, native);
                if (code == 0) {
                    forget_read_deadlines(th, fd);
                }
            }
        }
        if (code < 0) {
            *result = make_fixnum(code);
        }
        break;
    }
    case MISER_PRIM_OS_LOCAL_TIME_ZONE: {
        int64_t west = 0;
        int dst = 0;

        code = os_time_zone(fixnum_value(args[0]) - UNIX_EPOCH, &west, &dst);
        *result = make_fixnum(code);
        if (code == 0) {
            *result = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 2);
            if (!*result) {
                status = prim_heap_error(th, 3 * WORD_BYTES);
                break;
            }
            obj(*result)[1] = make_fixnum(west);
            obj(*result)[2] = dst ? vm.t : vm.nil;
        }
        break;
    }
    case MISER_PRIM_OS_ERROR_MESSAGE:
        os_error_message((long)fixnum_value(args[0]), machine[0], sizeof machine[0]);
        status = string_result(th, machine[0], result);
        break;
    case MISER_PRIM_OS_TERM_ENABLE_RAW:
        *result = make_fixnum(os_term_enable_raw());
        break;
    case MISER_PRIM_OS_TERM_DISABLE_RAW:
        *result = make_fixnum(os_term_disable_raw());
        break;
    case MISER_PRIM_OS_TERM_SIZE: {
        int rows = 0, cols = 0;

        code = os_term_size(&rows, &cols);
        if (code < 0) {
            *result = vm.nil;
        } else {
            *result = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 2);
            if (!*result) {
                status = prim_heap_error(th, 3 * WORD_BYTES);
                break;
            }
            obj(*result)[1] = make_fixnum(rows);
            obj(*result)[2] = make_fixnum(cols);
        }
        break;
    }
    case MISER_PRIM_OS_TERM_READ: {
        unsigned char *bytes;
        size_t length;
        value holder;
        int64_t timeout_us = -1;
        int event = OS_TERM_TIMEOUT;

        if (args[3] != vm.nil) {
            if (!is_fixnum(args[3]) || fixnum_value(args[3]) < 0) {
                status = prim_type_error(th, args[3], MISER_CLASS_FIXNUM);
                break;
            }
            timeout_us = fixnum_value(args[3]);
        }
        status = byte_range(th, args[0], args[1], args[2], 1, &bytes, &length, &holder);
        if (status == PRIM_OK) {
            status = enter_safe_holding(th, holder);
        }
        if (status != PRIM_OK) {
            break;
        }
        if (timeout_us == 0) {
            code = os_term_read(bytes, length, 0, &event);
        } else {
            int64_t deadline = timeout_us < 0 ? 0 : os_real_time() + timeout_us;

            for (;;) {
                int64_t slice = interruptible_slice(th, timeout_us > 0, deadline);

                if (slice <= 0) {
                    code = (long)slice;
                    event = OS_TERM_TIMEOUT;
                    break;
                }
                code = os_term_read(bytes, length, slice, &event);
                if (code != 0 || event != OS_TERM_TIMEOUT ||
                    (timeout_us > 0 && os_real_time() >= deadline)) {
                    break;
                }
            }
        }
        leave_safe_holding(th);
        if (code < 0) {
            if (os_error_kind(code) == OS_ERROR_INTERRUPTED) {
                *result = make_cons(th, vm.nil, vm.nil);
                if (!*result) {
                    status = prim_heap_error(th, 2 * WORD_BYTES);
                }
            } else {
                *result = make_fixnum(code);
            }
        } else if (event == OS_TERM_DATA) {
            *result = make_fixnum(code);
        } else if (event == OS_TERM_EOF) {
            *result = make_fixnum(0);
        } else if (event == OS_TERM_RESIZE) {
            *result = vm.t;
        } else {
            *result = vm.nil;
        }
        break;
    }
    }
    free(path);
    free(other);
    free(text);
    return status;
}
