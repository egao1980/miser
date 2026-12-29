/* test_os.c -- The primitives for files, time, the environment,
 * processes, and sockets. */

/* Under -std=c11, glibc and musl declare symlink and realpath only for this. */
#define _GNU_SOURCE

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <winsock2.h>
#include <shellapi.h>
#else
#include <fcntl.h>
#include <netinet/in.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

#include "test.h"
#include "../../src/vm/miser.h"

#define FIX(n) make_fixnum(n)
#define DIRECTORY "miser-test-dir"
#define SCRIPT "miser-test-script"

static struct thread th;

/* The trap that the last call of P took, or 0. */
static int trap;

/* Call primitive prim on the n arguments; return its result, or 0 if it
 * trapped. */
static value P(unsigned prim, int n, ...)
{
    value args[8], result;
    va_list ap;
    int i, status;

    va_start(ap, n);
    for (i = 0; i < n; i++) {
        args[i] = va_arg(ap, value);
        handle_push(&th, args[i]);
    }
    va_end(ap);
    status = prim_call(&th, prim, args, &result);
    handle_pop(&th, (unsigned)n);
    trap = status == PRIM_OK ? 0 : status;
    return status == PRIM_OK ? result : 0;
}

/* A string, kept alive until end. */
static value S(const char *s)
{
    value v = make_string(&th, s, strlen(s));

    handle_push(&th, v);
    return v;
}

static int text_is(value v, const char *text)
{
    size_t n;
    const unsigned char *bytes;

    if (!v || !is_type(v, MISER_WIDETAG_STRING)) {
        return 0;
    }
    bytes = string_bytes(v, &n);
    return n == strlen(text) && memcmp(bytes, text, n) == 0;
}

static int ends_with(value v, const char *text)
{
    size_t n, k = strlen(text);
    const unsigned char *bytes;

    if (!v || !is_type(v, MISER_WIDETAG_STRING)) {
        return 0;
    }
    bytes = string_bytes(v, &n);
    return n > k && memcmp(bytes + n - k, text, k) == 0;
}

static int is_code(value v)
{
    return v && is_fixnum(v) && fixnum_value(v) < 0;
}

/* Links, other names of a linked file, and a missing one, as realpath()
 * has them. */
static int check_truenames(void)
{
#ifndef _WIN32
    static const char *const names[] = {
        DIRECTORY, DIRECTORY "/one", DIRECTORY "/two", DIRECTORY "/alone", DIRECTORY "/link/one",
        DIRECTORY "/link/", DIRECTORY "/link/../miser-test-dir/./alone", ".", "/",
    };
    FILE *file;
    size_t i;

    CHECK((file = fopen(DIRECTORY "/one", "w")) && fclose(file) == 0);
    CHECK((file = fopen(DIRECTORY "/alone", "w")) && fclose(file) == 0);
    CHECK(link(DIRECTORY "/one", DIRECTORY "/two") == 0);
    CHECK(symlink(".", DIRECTORY "/link") == 0 && symlink("nowhere", DIRECTORY "/dead") == 0);
    for (i = 0; i < sizeof names / sizeof *names; i++) {
        char *expected = realpath(names[i], 0);

        CHECK(expected && text_is(P(MISER_PRIM_OS_TRUENAME, 1, S(names[i])), expected));
        free(expected);
    }
    CHECK(is_code(P(MISER_PRIM_OS_TRUENAME, 1, S(DIRECTORY "/dead"))));
    CHECK(unlink(DIRECTORY "/one") == 0 && unlink(DIRECTORY "/two") == 0);
    CHECK(unlink(DIRECTORY "/alone") == 0);
    CHECK(unlink(DIRECTORY "/link") == 0 && unlink(DIRECTORY "/dead") == 0);
#endif
    return 0;
}

/* Make a file, write it, append to it, read it back, find it in a
 * listing, give it a non-ASCII name, and delete it and its directory;
 * the answers for names that do not exist are NIL. */
int test_os_files(void)
{
    static const char *const names[] = {DIRECTORY "/a.txt", DIRECTORY "/\xc3\xa9.txt"};
    value fd, v, buffer, code;
    int i;

    test_vm_init(&th, 1 << 20);
    for (i = 0; i < 2; i++) {
        P(MISER_PRIM_OS_DELETE_FILE, 1, S(names[i]));
    }
    P(MISER_PRIM_OS_DELETE_DIRECTORY, 1, S(DIRECTORY));
    CHECK(P(MISER_PRIM_OS_MAKE_DIRECTORY, 1, S(DIRECTORY)) == FIX(0));
    v = P(MISER_PRIM_OS_STAT, 1, S(DIRECTORY));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == FIX(1));
    fd = P(MISER_PRIM_OS_OPEN, 2, S(names[0]),
           FIX(MISER_OPEN_OUTPUT | MISER_OPEN_CREATE | MISER_OPEN_EXCLUSIVE));
    CHECK(fd && fd >= FIX(3));
    CHECK(P(MISER_PRIM_WRITE_BYTES, 4, fd, S("hello, world"), FIX(0), FIX(12)) == FIX(12));
    CHECK(P(MISER_PRIM_OS_SEEK, 3, fd, FIX(0), FIX(1)) == FIX(12));
    CHECK(P(MISER_PRIM_OS_FILE_SIZE, 1, fd) == FIX(12));
    CHECK(P(MISER_PRIM_OS_TERMINAL_P, 1, fd) == vm.nil);
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, fd) == FIX(0));
    CHECK(P(MISER_PRIM_OS_OPEN, 2, S(names[0]),
            FIX(MISER_OPEN_OUTPUT | MISER_OPEN_CREATE | MISER_OPEN_EXCLUSIVE |
                MISER_OPEN_NIL_IF_EXISTS)) == vm.nil);
    fd = P(MISER_PRIM_OS_OPEN, 2, S(names[0]), FIX(MISER_OPEN_OUTPUT | MISER_OPEN_APPEND));
    CHECK(P(MISER_PRIM_OS_SEEK, 3, fd, FIX(0), FIX(1)) == FIX(12));
    CHECK(P(MISER_PRIM_WRITE_BYTES, 4, fd, S("!"), FIX(0), FIX(1)) == FIX(1));
    CHECK(P(MISER_PRIM_OS_FILE_SIZE, 1, fd) == FIX(13));
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, fd) == FIX(0));
    /* A file is not given a standard descriptor that was closed. */
    P(MISER_PRIM_OS_CLOSE, 1, FIX(0));
    fd = P(MISER_PRIM_OS_OPEN, 2, S(names[0]), FIX(MISER_OPEN_INPUT));
    CHECK(is_fixnum(fd) && fixnum_value(fd) > 2);
    buffer = alloc_object(&th, MISER_WIDETAG_U8_VECTOR, 16);
    handle_push(&th, buffer);
    CHECK(P(MISER_PRIM_OS_SEEK, 3, fd, FIX(7), FIX(0)) == FIX(7));
    CHECK(P(MISER_PRIM_READ_BYTES, 4, fd, buffer, FIX(0), FIX(16)) == FIX(6));
    CHECK(memcmp(obj(buffer) + 1, "world!", 6) == 0);
    CHECK(P(MISER_PRIM_READ_BYTES, 4, fd, buffer, FIX(0), FIX(16)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, fd) == FIX(0));
    CHECK(is_code(P(MISER_PRIM_OS_CLOSE, 1, fd)));
    v = P(MISER_PRIM_OS_STAT, 1, S(names[0]));
    CHECK(v && obj(v)[1] == FIX(0) && obj(v)[2] == FIX(13));
    CHECK(abs((int)(fixnum_value(obj(v)[3]) -
                    fixnum_value(P(MISER_PRIM_OS_UNIVERSAL_TIME, 0)))) < 86400);
    CHECK(P(MISER_PRIM_OS_RENAME_FILE, 2, S(names[0]), S(names[1])) == FIX(0));
    /* Replacing a file keeps its permissions. */
    fd = P(MISER_PRIM_OS_OPEN, 2, S(names[0]),
           FIX(MISER_OPEN_OUTPUT | MISER_OPEN_CREATE | MISER_OPEN_EXCLUSIVE));
    CHECK(P(MISER_PRIM_WRITE_BYTES, 4, fd, S("new"), FIX(0), FIX(3)) == FIX(3));
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, fd) == FIX(0));
    /* A missing target directory must be reported as such, leaving the
     * source available for the subsequent replacement. */
    code = P(MISER_PRIM_OS_REPLACE_FILE, 2, S(names[0]), S(DIRECTORY "/missing/target"));
    CHECK(is_code(code) && os_error_kind((long)fixnum_value(code)) == OS_ERROR_MISSING);
#ifndef _WIN32
    CHECK(chmod(names[1], 0640) == 0);
#endif
    CHECK(P(MISER_PRIM_OS_REPLACE_FILE, 2, S(names[0]), S(names[1])) == FIX(0));
    CHECK(P(MISER_PRIM_OS_STAT, 1, S(names[0])) == vm.nil);
    v = P(MISER_PRIM_OS_STAT, 1, S(names[1]));
    CHECK(v && obj(v)[2] == FIX(3));
#ifndef _WIN32
    {
        struct stat s;

        CHECK(stat(names[1], &s) == 0 && (s.st_mode & 07777) == 0640);
    }
#endif
    v = P(MISER_PRIM_OS_LIST_DIRECTORY, 1, S(DIRECTORY));
    CHECK(v && header_info(obj(v)[0]) == 1 && text_is(obj(v)[1], "\xc3\xa9.txt"));
    v = P(MISER_PRIM_OS_LIST_DIRECTORY, 1, S(DIRECTORY "/"));
    CHECK(v && header_info(obj(v)[0]) == 1 && text_is(obj(v)[1], "\xc3\xa9.txt"));
    CHECK(ends_with(P(MISER_PRIM_OS_TRUENAME, 1, S(names[1])), "\xc3\xa9.txt"));
    CHECK(P(MISER_PRIM_OS_DELETE_FILE, 1, S(names[1])) == FIX(0));
    /* A name that is not Unicode, holding the lone surrogate U+D800,
     * round trips where the file system allows it. */
    fd = P(MISER_PRIM_OS_OPEN, 2, S(DIRECTORY "/\xed\xa0\x80"),
           FIX(MISER_OPEN_OUTPUT | MISER_OPEN_CREATE));
    if (is_fixnum(fd) && fixnum_value(fd) > 2) {
        char path[64], *name;

        CHECK(P(MISER_PRIM_OS_CLOSE, 1, fd) == FIX(0));
        v = P(MISER_PRIM_OS_LIST_DIRECTORY, 1, S(DIRECTORY));
        CHECK(v && header_info(obj(v)[0]) == 1);
        CHECK(!OS_UTF16 || text_is(obj(v)[1], "\xed\xa0\x80"));
        name = c_string(obj(v)[1]);
        snprintf(path, sizeof path, DIRECTORY "/%s", name ? name : "");
        free(name);
        CHECK(P(MISER_PRIM_OS_DELETE_FILE, 1, S(path)) == FIX(0));
    }
    CHECK(check_truenames() == 0);
    CHECK(P(MISER_PRIM_OS_DELETE_DIRECTORY, 1, S(DIRECTORY)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_STAT, 1, S(DIRECTORY)) == vm.nil);
    CHECK(P(MISER_PRIM_OS_LIST_DIRECTORY, 1, S(DIRECTORY)) == vm.nil);
    CHECK(P(MISER_PRIM_OS_OPEN, 2, S(names[0]),
            FIX(MISER_OPEN_INPUT | MISER_OPEN_NIL_IF_MISSING)) == vm.nil);
    code = P(MISER_PRIM_OS_OPEN, 2, S(names[0]), FIX(MISER_OPEN_INPUT));
    CHECK(is_code(code) && is_code(P(MISER_PRIM_OS_TRUENAME, 1, S(names[0]))));
    v = P(MISER_PRIM_OS_ERROR_MESSAGE, 1, code);
    CHECK(v && is_type(v, MISER_WIDETAG_STRING) && header_info(obj(v)[0]) > 0);
    test_vm_free(&th);
    return 0;
}

/* Time, the environment, the command line, and the machine. */
int test_os_environment(void)
{
    value v, start;
    uint64_t n;
    int i;

    test_vm_init(&th, 1 << 20);
    CHECK(fixnum_value(P(MISER_PRIM_OS_UNIVERSAL_TIME, 0)) > INT64_C(3913056000));
    /* The time zone now and in the middle of 2000. */
    for (i = 0; i < 2; i++) {
        v = P(MISER_PRIM_OS_LOCAL_TIME_ZONE, 1,
              i ? FIX(INT64_C(3171312000)) : P(MISER_PRIM_OS_UNIVERSAL_TIME, 0));
        CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && header_info(obj(v)[0]) == 2);
        CHECK(is_fixnum(obj(v)[1]) && fixnum_value(obj(v)[1]) >= -14 * 3600 &&
              fixnum_value(obj(v)[1]) <= 14 * 3600);
        CHECK(obj(v)[2] == vm.t || obj(v)[2] == vm.nil);
    }
    start = P(MISER_PRIM_OS_REAL_TIME, 0);
    CHECK(P(MISER_PRIM_OS_SLEEP, 1, FIX(20000)) == FIX(0));
    CHECK(fixnum_value(P(MISER_PRIM_OS_REAL_TIME, 0)) - fixnum_value(start) >= 15000);
    CHECK(fixnum_value(P(MISER_PRIM_OS_RUN_TIME, 0)) >= 0);
    CHECK(is_type(P(MISER_PRIM_OS_GETENV, 1, S("PATH")), MISER_WIDETAG_STRING));
    CHECK(P(MISER_PRIM_OS_GETENV, 1, S("MISER_NO_SUCH_VARIABLE")) == vm.nil);
    /* Setting and removing a variable, and names that cannot be set. */
    CHECK(P(MISER_PRIM_OS_SETENV, 2, S("MISER_TEST_VARIABLE"), S("a \xc3\xa9")) == FIX(0));
    CHECK(text_is(P(MISER_PRIM_OS_GETENV, 1, S("MISER_TEST_VARIABLE")), "a \xc3\xa9"));
    v = P(MISER_PRIM_OS_ENVIRON, 0);
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && header_info(obj(v)[0]) >= 1);
    {
        size_t j, found = 0;

        for (j = 1; j <= header_info(obj(v)[0]); j++) {
            CHECK(is_type(obj(v)[j], MISER_WIDETAG_STRING));
            if (text_is(obj(v)[j], "MISER_TEST_VARIABLE=a \xc3\xa9")) {
                found = 1;
            }
        }
        CHECK(found);
    }
    CHECK(fixnum_value(P(MISER_PRIM_OS_UNIX_TIME_MICROSECONDS, 0)) > INT64_C(1700000000000000));
    CHECK(P(MISER_PRIM_OS_SETENV, 2, S("MISER_TEST_VARIABLE"), vm.nil) == FIX(0));
    CHECK(P(MISER_PRIM_OS_GETENV, 1, S("MISER_TEST_VARIABLE")) == vm.nil);
    CHECK(P(MISER_PRIM_OS_SETENV, 2, S("MISER_TEST_VARIABLE"), vm.nil) == FIX(0));
    CHECK(is_code(P(MISER_PRIM_OS_SETENV, 2, S("A=B"), S("c"))));
    CHECK(is_code(P(MISER_PRIM_OS_SETENV, 2, S(""), S("c"))));
    CHECK(fixnum_value(P(MISER_PRIM_OS_PROCESS_ID, 0)) > 0);
    v = P(MISER_PRIM_OS_COMMAND_LINE, 0);
    CHECK(v && header_info(obj(v)[0]) >= 1 && is_type(obj(v)[1], MISER_WIDETAG_STRING));
    n = header_info(obj(v)[0]);
    v = P(MISER_PRIM_IMAGE_ARGUMENTS, 0);
    CHECK(v && header_info(obj(v)[0]) == n - 1);
    v = P(MISER_PRIM_OS_STAT, 1, P(MISER_PRIM_OS_EXECUTABLE_PATH, 0));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == FIX(0));
    v = P(MISER_PRIM_OS_MACHINE_INFO, 0);
    CHECK(v && header_info(obj(v)[0]) == 3);
    for (i = 1; i <= 3; i++) {
        CHECK(is_type(obj(v)[i], MISER_WIDETAG_STRING));
    }
    CHECK(header_info(obj(obj(v)[1])[0]) > 0);
    CHECK(text_is(obj(v)[2], "x86-64") || text_is(obj(v)[2], "arm64") ||
          text_is(obj(v)[2], "x86") || text_is(obj(v)[2], "arm"));
    CHECK(is_type(P(MISER_PRIM_OS_CURRENT_DIRECTORY, 1, vm.nil), MISER_WIDETAG_STRING));
    CHECK(P(MISER_PRIM_OS_TERMINAL_P, 1, FIX(1000)) == vm.nil);
    /* A name with a zero in it cannot be a path. */
    v = make_string(&th, "a\0b", 3);
    handle_push(&th, v);
    CHECK(is_code(P(MISER_PRIM_OS_OPEN, 2, v, FIX(MISER_OPEN_INPUT))));
    test_vm_free(&th);
    return 0;
}

#ifdef _WIN32
#define PWD "cd"
#define ECHO_VARIABLE "echo %MISER_TEST_VARIABLE%"
#else
#define PWD "pwd"
#define ECHO_VARIABLE "echo $MISER_TEST_VARIABLE"
#endif

/* Run as a child by test_os_processes: write the arguments after the
 * first two to the output, a line each, copy the input to the output,
 * write ! to the error stream, and exit with status 7. */
int os_test_child(int argc, char **argv)
{
    char buf[256];
    long n;
    int i;

    for (i = 2; i < argc; i++) {
        os_write(1, argv[i], strlen(argv[i]));
        os_write(1, "\n", 1);
    }
    for (n = os_read(0, buf, sizeof buf); n > 0; n = os_read(0, buf, sizeof buf)) {
        os_write(1, buf, (size_t)n);
    }
    os_write(2, "!", 1);
    return 7;
}

/* Read descriptor fd to its end, close it, and return what it held. */
static const char *drain(value fd)
{
    static char text[256];
    value buffer = alloc_object(&th, MISER_WIDETAG_U8_VECTOR, sizeof text - 1);
    size_t n = 0;
    value got;

    handle_push(&th, buffer);
    for (;;) {
        got = P(MISER_PRIM_READ_BYTES, 4, fd, buffer, FIX((int64_t)n), FIX(sizeof text - 1));
        if (!got || !is_fixnum(got) || fixnum_value(got) <= 0) {
            break;
        }
        n += (size_t)fixnum_value(got);
    }
    memcpy(text, obj(buffer) + 1, n);
    text[n] = 0;
    handle_pop(&th, 1);
    P(MISER_PRIM_OS_CLOSE, 1, fd);
    return text;
}

/* Run this program as a child through pipes, commands through the
 * shell, a program that does not exist, and on POSIX, a script once it
 * is made executable; wait for processes, and kill one. */
int test_os_processes(void)
{
    int argc;
    char **argv = os_arguments(&argc, 0);
    value self, v, fd, env, null = FIX(MISER_SPAWN_NULL);

    test_vm_init(&th, 1 << 20);
    self = alloc_object(&th, MISER_WIDETAG_SIMPLE_VECTOR, 6);
    handle_push(&th, self);
    obj(self)[1] = S(argv[0]);
    obj(self)[2] = S("child");
    obj(self)[3] = S("a \xc3\xa9");
    obj(self)[4] = S("q\"u");
    obj(self)[5] = S("s\\");
    obj(self)[6] = S("");
    v = P(MISER_PRIM_OS_SPAWN, 7, self, vm.nil, vm.nil, vm.t, vm.t, vm.t,
          FIX(MISER_SPAWN_OUTPUT));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[4] == vm.nil);
    handle_push(&th, v);
    CHECK(P(MISER_PRIM_WRITE_BYTES, 4, obj(v)[2], S("ping"), FIX(0), FIX(4)) == FIX(4));
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, obj(v)[2]) == FIX(0));
    CHECK(strcmp(drain(obj(v)[3]), "a \xc3\xa9\nq\"u\ns\\\n\nping!") == 0);
    CHECK(P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.t) == FIX(7));
    CHECK(is_code(P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.t)));
    /* A child that waits for its input until it is killed. */
    v = P(MISER_PRIM_OS_SPAWN, 7, self, vm.nil, vm.nil, vm.t, vm.t, null, null);
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR));
    handle_push(&th, v);
    CHECK(P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.nil) == vm.nil);
    CHECK(P(MISER_PRIM_OS_KILL, 2, obj(v)[1], FIX(9)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.t) == FIX(256 + 9));
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, obj(v)[2]) == FIX(0));
    /* The shell, in another directory. */
    v = P(MISER_PRIM_OS_SPAWN, 7, S("exit 3"), vm.nil, vm.nil, vm.t, null, null, null);
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR));
    CHECK(P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.t) == FIX(3));
    P(MISER_PRIM_OS_MAKE_DIRECTORY, 1, S(DIRECTORY));
    v = P(MISER_PRIM_OS_SPAWN, 7, S(PWD), vm.nil, S(DIRECTORY), vm.t, null, vm.t, null);
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR));
    handle_push(&th, v);
    CHECK(strstr(drain(obj(v)[3]), DIRECTORY) != 0);
    CHECK(P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.t) == FIX(0));
    CHECK(P(MISER_PRIM_OS_DELETE_DIRECTORY, 1, S(DIRECTORY)) == FIX(0));
    obj(self)[1] = S("miser-no-such-program");
    v = P(MISER_PRIM_OS_SPAWN, 7, self, vm.nil, vm.nil, vm.t, vm.nil, vm.nil, vm.nil);
    CHECK(v == vm.nil);
    v = P(MISER_PRIM_OS_SPAWN, 7, self, vm.nil, vm.nil, vm.nil, vm.nil, vm.nil, vm.nil);
    CHECK(v == vm.nil);
    /* A shell in an environment of one variable. */
    env = alloc_object(&th, MISER_WIDETAG_SIMPLE_VECTOR, 1);
    handle_push(&th, env);
    obj(env)[1] = S("MISER_TEST_VARIABLE=bonjour");
    v = P(MISER_PRIM_OS_SPAWN, 7, S(ECHO_VARIABLE), env, vm.nil, vm.t, null, vm.t, null);
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR));
    handle_push(&th, v);
    CHECK(strncmp(drain(obj(v)[3]), "bonjour", 7) == 0);
    CHECK(P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.t) == FIX(0));
    /* A new script. Some file systems, such as WSL's view of Windows
     * drives, make every file executable, so it may run already. */
    P(MISER_PRIM_OS_DELETE_FILE, 1, S(SCRIPT));
    fd = P(MISER_PRIM_OS_OPEN, 2, S(SCRIPT),
           FIX(MISER_OPEN_OUTPUT | MISER_OPEN_CREATE | MISER_OPEN_EXCLUSIVE));
    CHECK(P(MISER_PRIM_WRITE_BYTES, 4, fd, S("#!/bin/sh\nexit 5\n"), FIX(0), FIX(17)) == FIX(17));
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, fd) == FIX(0));
    obj(self)[1] = S("./" SCRIPT);
#ifndef _WIN32
    v = P(MISER_PRIM_OS_SPAWN, 7, self, vm.nil, vm.nil, vm.t, null, null, null);
    CHECK(is_code(v) || (is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) &&
                         P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.t) == FIX(5)));
#endif
    CHECK(P(MISER_PRIM_OS_MAKE_EXECUTABLE, 1, S(SCRIPT)) == FIX(0));
#ifndef _WIN32
    v = P(MISER_PRIM_OS_SPAWN, 7, self, vm.nil, vm.nil, vm.t, null, null, null);
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR));
    handle_push(&th, v);
    CHECK(P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.t) == FIX(5));
#endif
    CHECK(P(MISER_PRIM_OS_DELETE_FILE, 1, S(SCRIPT)) == FIX(0));
    CHECK(is_code(P(MISER_PRIM_OS_MAKE_EXECUTABLE, 1, S(SCRIPT))));
    test_vm_free(&th);
    return 0;
}

#ifdef _WIN32
#define COMPARE_ARGUMENTS "MISER_TEST_COMPARE_ARGUMENTS"

/* Run as a child by test_os_command_lines, which sets COMPARE_ARGUMENTS:
 * return 0 if the arguments are those that CommandLineToArgvW finds in
 * the command line. */
int os_test_arguments(int argc, char **argv)
{
    int n, i;
    wchar_t **w = CommandLineToArgvW(GetCommandLineW(), &n);

    CHECK(w && n == argc);
    for (i = 0; i < n; i++) {
        char utf8[128];

        CHECK(WideCharToMultiByte(CP_UTF8, 0, w[i], -1, utf8, sizeof utf8, 0, 0) > 0);
        CHECK(strcmp(utf8, argv[i]) == 0);
    }
    return 0;
}

/* The VM splits its command line itself, so as not to load shell32.dll,
 * and must find the arguments that CommandLineToArgvW finds. Run this
 * program with awkward command lines, which need not begin with its
 * name, for each child to compare the two. */
int test_os_command_lines(void)
{
    static const wchar_t *const lines[] = {
        L"miser-test",
        /* The name: quoted, with an argument right after the quote, with
         * no closing quote, with quotes inside, empty, and ended by a
         * control character, which separates no other arguments. */
        L"\"C:\\Program Files\\miser test\" a b",
        L"\"C:\\Program Files\\miser\"test a",
        L"\"miser test a",
        L"mi\"ser te\"st a",
        L"  a",
        L"miser\na\nb c",
        /* Spaces, tabs, empty arguments, and quoted parts. */
        L"miser\ta\t \tb  ",
        L"miser \"\" a \"\"",
        L"miser \"a b\" c\"d e\"f \"g h",
        /* Backslashes: alone, and 1, 2, 3, and 4 before a quote. */
        L"miser a\\b c:\\d\\ \\\\ \"e\\\\f\" \\",
        L"miser \"a b\\\" c",
        L"miser \"a b\\\\\" c",
        L"miser a\\\\\\\"b c",
        L"miser a\\\\\\\\\"b c\" d",
        L"miser \"c:\\a b\\\" d",
        /* Two quotes in a quoted part give one and end the part. */
        L"miser \"a\"\"b\" c",
        L"miser \"\"\"a b\"\"\" c",
        L"miser \"\"\"\" a",
        L"miser \"\"\"\"\" a \"\"\"\"\"\"",
        L"miser caf\u00e9 \"\u00e9 \U0001F600\"",
    };
    static wchar_t self[32768], line[64];
    int differ = 0;
    size_t i;

    CHECK(GetModuleFileNameW(0, self, sizeof self / sizeof self[0]) > 0);
    CHECK(os_setenv(COMPARE_ARGUMENTS, "1") == 0);
    for (i = 0; i < sizeof lines / sizeof lines[0]; i++) {
        STARTUPINFOW si;
        PROCESS_INFORMATION pi;
        DWORD code = 1;

        memset(&si, 0, sizeof si);
        si.cb = sizeof si;
        wcscpy_s(line, sizeof line / sizeof line[0], lines[i]);
        if (CreateProcessW(self, line, 0, 0, TRUE, 0, 0, 0, &si, &pi)) {
            WaitForSingleObject(pi.hProcess, INFINITE);
            GetExitCodeProcess(pi.hProcess, &code);
            CloseHandle(pi.hThread);
            CloseHandle(pi.hProcess);
        }
        if (code != 0) {
            fprintf(stderr, "command line %u differs\n", (unsigned)i);
            differ = 1;
        }
    }
    CHECK(os_setenv(COMPARE_ARGUMENTS, 0) == 0);
    CHECK(!differ);
    return 0;
}
#endif

#define TREE "miser-test-tree"
#define OUTSIDE "miser-test-outside"
#define LINK "miser-test-link"
#ifdef _WIN32
#define LINK_INSIDE "mklink /J " TREE "\\sub\\link " OUTSIDE " >NUL"
#define LINK_TOP "mklink /J " LINK " " OUTSIDE " >NUL"
#else
#define LINK_INSIDE "ln -s ../../" OUTSIDE " " TREE "/sub/link"
#define LINK_TOP "ln -s " OUTSIDE " " LINK
#endif

/* Make the empty file name, and return whether it was made. */
static int touch(const char *name)
{
    value fd = P(MISER_PRIM_OS_OPEN, 2, S(name), FIX(MISER_OPEN_OUTPUT | MISER_OPEN_CREATE));

    return is_fixnum(fd) && fixnum_value(fd) > 2 && P(MISER_PRIM_OS_CLOSE, 1, fd) == FIX(0);
}

/* Return the exit status of the shell running command. */
static value shell(const char *command)
{
    value null = FIX(MISER_SPAWN_NULL);
    value v = P(MISER_PRIM_OS_SPAWN, 7, S(command), vm.nil, vm.nil, vm.t, null, null, null);

    return is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) ? P(MISER_PRIM_OS_WAIT, 2, obj(v)[1], vm.t)
                                                   : FIX(-1);
}

/* Delete a tree that holds a link to a directory outside it, which keeps
 * its file; a link cannot be deleted as a tree. On Windows the links are
 * junctions, which anyone may make, and a read-only file is deleted. */
int test_os_delete_tree(void)
{
    int linked;

    test_vm_init(&th, 1 << 20);
    P(MISER_PRIM_OS_DELETE_TREE, 1, S(TREE));
    P(MISER_PRIM_OS_DELETE_TREE, 1, S(OUTSIDE));
    CHECK(P(MISER_PRIM_OS_MAKE_DIRECTORY, 1, S(OUTSIDE)) == FIX(0));
    CHECK(touch(OUTSIDE "/keep"));
    CHECK(P(MISER_PRIM_OS_MAKE_DIRECTORY, 1, S(TREE)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_MAKE_DIRECTORY, 1, S(TREE "/sub")) == FIX(0));
    CHECK(P(MISER_PRIM_OS_MAKE_DIRECTORY, 1, S(TREE "/sub/deeper")) == FIX(0));
    CHECK(touch(TREE "/top"));
    CHECK(touch(TREE "/sub/deeper/file"));
#ifdef _WIN32
    CHECK(shell("attrib +R " TREE "\\top") == FIX(0));
#endif
    linked = shell(LINK_INSIDE) == FIX(0);
    CHECK(is_code(P(MISER_PRIM_OS_DELETE_TREE, 1, S(TREE "/top"))));
    CHECK(P(MISER_PRIM_OS_DELETE_TREE, 1, S(TREE)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_STAT, 1, S(TREE)) == vm.nil);
    CHECK(is_type(P(MISER_PRIM_OS_STAT, 1, S(OUTSIDE "/keep")), MISER_WIDETAG_SIMPLE_VECTOR));
    if (linked && shell(LINK_TOP) == FIX(0)) {
        CHECK(is_code(P(MISER_PRIM_OS_DELETE_TREE, 1, S(LINK))));
        CHECK(is_type(P(MISER_PRIM_OS_STAT, 1, S(OUTSIDE "/keep")),
                      MISER_WIDETAG_SIMPLE_VECTOR));
        CHECK(P(OS_UTF16 ? MISER_PRIM_OS_DELETE_DIRECTORY : MISER_PRIM_OS_DELETE_FILE, 1, S(LINK)) ==
              FIX(0));
    }
    CHECK(P(MISER_PRIM_OS_DELETE_TREE, 1, S(OUTSIDE)) == FIX(0));
    CHECK(is_code(P(MISER_PRIM_OS_DELETE_TREE, 1, S(OUTSIDE))));
    test_vm_free(&th);
    return 0;
}

/* A relative path longer than MAX_PATH, with ordinary-sized components. */
#define LONG_ROOT "miser-test-long"
#define SEGMENT "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" \
                "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
#define LONG_DIRECTORY LONG_ROOT "/" SEGMENT "/" SEGMENT

/* The selected directory must be used even when its path is long. A
 * missing directory must not silently send the file to the default. */
static int temporary_file_checks(void)
{
#ifdef _WIN32
    const char *key = "TMP";
#else
    const char *key = "TMPDIR";
    struct stat st;
#endif
    char *saved = os_getenv(key);
    long missing, file;
    value entries;

    CHECK(os_setenv(key, LONG_DIRECTORY "/missing") == 0);
    missing = os_open_temporary_file();
    CHECK(os_setenv(key, LONG_DIRECTORY) == 0);
    file = os_open_temporary_file();
    CHECK(os_setenv(key, saved) == 0);
    free(saved);
    CHECK(missing < 0 && file > 2);
#ifdef _WIN32
    entries = P(MISER_PRIM_OS_LIST_DIRECTORY, 1, S(LONG_DIRECTORY));
    CHECK(is_type(entries, MISER_WIDETAG_SIMPLE_VECTOR) && header_info(obj(entries)[0]) == 1);
#else
    CHECK(fstat((int)file, &st) == 0 && st.st_nlink == 0);
#endif
    CHECK(os_close(file) == 0);
    entries = P(MISER_PRIM_OS_LIST_DIRECTORY, 1, S(LONG_DIRECTORY));
    CHECK(is_type(entries, MISER_WIDETAG_SIMPLE_VECTOR) && header_info(obj(entries)[0]) == 0);
    return 0;
}

int test_os_long_paths(void)
{
    value fd, v;

    test_vm_init(&th, 1 << 20);
    P(MISER_PRIM_OS_DELETE_TREE, 1, S(LONG_ROOT));
    CHECK(P(MISER_PRIM_OS_MAKE_DIRECTORY, 1, S(LONG_ROOT)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_MAKE_DIRECTORY, 1, S(LONG_ROOT "/" SEGMENT)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_MAKE_DIRECTORY, 1, S(LONG_DIRECTORY)) == FIX(0));
    CHECK(temporary_file_checks() == 0);
    fd = P(MISER_PRIM_OS_OPEN, 2, S(LONG_DIRECTORY "/a.txt"),
           FIX(MISER_OPEN_OUTPUT | MISER_OPEN_CREATE | MISER_OPEN_EXCLUSIVE));
    CHECK(is_fixnum(fd) && fixnum_value(fd) > 2);
    CHECK(P(MISER_PRIM_WRITE_BYTES, 4, fd, S("long"), FIX(0), FIX(4)) == FIX(4));
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, fd) == FIX(0));
    CHECK(P(MISER_PRIM_OS_RENAME_FILE, 2, S(LONG_DIRECTORY "/a.txt"),
            S(LONG_DIRECTORY "/b.txt")) == FIX(0));
    CHECK(P(MISER_PRIM_OS_INSTALL_FILE, 2, S(LONG_DIRECTORY "/b.txt"),
            S(LONG_DIRECTORY "/c.txt")) == FIX(0));
    CHECK(touch(LONG_DIRECTORY "/b.txt"));
    CHECK(P(MISER_PRIM_OS_REPLACE_FILE, 2, S(LONG_DIRECTORY "/c.txt"),
            S(LONG_DIRECTORY "/b.txt")) == FIX(0));
    v = P(MISER_PRIM_OS_LIST_DIRECTORY, 1, S(LONG_DIRECTORY));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && header_info(obj(v)[0]) == 1 &&
          text_is(obj(v)[1], "b.txt"));
    v = P(MISER_PRIM_OS_TRUENAME, 1, S(LONG_DIRECTORY "/./b.txt"));
    CHECK(ends_with(v, "b.txt"));
    v = P(MISER_PRIM_OS_STAT, 1, v);
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == FIX(0) && obj(v)[2] == FIX(4));
#ifdef _WIN32
    {
        /* A full-length NTFS component leaves no room for a backup suffix. */
        char target[sizeof(LONG_DIRECTORY "/") + 255] = LONG_DIRECTORY "/";

        memset(target + strlen(target), 'x', 255);
        CHECK(touch(target));
        CHECK(P(MISER_PRIM_OS_REPLACE_FILE, 2, S(LONG_DIRECTORY "/b.txt"), S(target)) == FIX(0));
        v = P(MISER_PRIM_OS_STAT, 1, S(target));
        CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[2] == FIX(4));
    }
#endif
    CHECK(P(MISER_PRIM_OS_DELETE_TREE, 1, S(LONG_DIRECTORY)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_DELETE_TREE, 1, S(LONG_ROOT)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_STAT, 1, S(LONG_ROOT)) == vm.nil);
    test_vm_free(&th);
    return 0;
}

void test_start_sockets(void)
{
#ifdef _WIN32
    WSADATA data;

    WSAStartup(MAKEWORD(2, 2), &data);
#endif
}

/* The port of the socket fd. */
static value port_of(value fd)
{
    value v = P(MISER_PRIM_OS_SOCKET_ADDRESS, 2, fd, vm.nil);

    return is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) ? obj(v)[2] : FIX(0);
}

/* A TCP connection and a UDP datagram through the loopback interface,
 * polling, and looking up names. */
int test_os_sockets(void)
{
    value here, fds, server, client, peer, v, buffer;

    test_vm_init(&th, 1 << 20);
    here = alloc_object(&th, MISER_WIDETAG_U8_VECTOR, 4);
    handle_push(&th, here);
    memcpy(obj(here) + 1, "\x7f\0\0\x01", 4);
    fds = alloc_object(&th, MISER_WIDETAG_SIMPLE_VECTOR, 1);
    handle_push(&th, fds);
    buffer = alloc_object(&th, MISER_WIDETAG_U8_VECTOR, 16);
    handle_push(&th, buffer);
    test_start_sockets();
    v = P(MISER_PRIM_OS_LOOKUP, 1, S("127.0.0.1"));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && header_info(obj(v)[0]) == 1);
    CHECK(memcmp(obj(obj(v)[1]) + 1, obj(here) + 1, 4) == 0);
    CHECK(is_type(P(MISER_PRIM_OS_LOOKUP, 1, S("localhost")), MISER_WIDETAG_SIMPLE_VECTOR));
    v = P(MISER_PRIM_OS_LOOKUP, 1, S("miser-no-such-host.invalid"));
    CHECK(is_code(v));
    v = P(MISER_PRIM_OS_SOCKET_ERROR_KIND, 1, v);
    CHECK(v == FIX(MISER_SOCKET_ERROR_HOST_NOT_FOUND) ||
          v == FIX(MISER_SOCKET_ERROR_TRY_AGAIN));
    v = P(MISER_PRIM_OS_REVERSE_LOOKUP, 1, here);
    CHECK(is_type(v, MISER_WIDETAG_STRING) || is_code(v));

    /* Polling an empty descriptor vector succeeds without error. */
    v = P(MISER_PRIM_OS_POLL, 2, alloc_object(&th, MISER_WIDETAG_SIMPLE_VECTOR, 0), FIX(0));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && header_info(obj(v)[0]) == 0);

    server = P(MISER_PRIM_OS_SOCKET, 2, FIX(4), vm.nil);
    CHECK(P(MISER_PRIM_OS_SOCKET_OPTION, 3, server, FIX(MISER_SOCKET_REUSE_ADDRESS), vm.t) == FIX(0));
    CHECK(P(MISER_PRIM_OS_GET_SOCKET_OPTION, 2, server, FIX(MISER_SOCKET_REUSE_ADDRESS)) == FIX(1));
    CHECK(P(MISER_PRIM_OS_BIND, 3, server, here, FIX(0)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_LISTEN, 2, server, FIX(4)) == FIX(0));
    /* Non-blocking accept with no pending client returns WOULD_BLOCK. */
    v = P(MISER_PRIM_OS_ACCEPT_NONBLOCKING, 1, server);
    CHECK(is_code(v));
    CHECK(P(MISER_PRIM_OS_SOCKET_ERROR_KIND, 1, v) == FIX(MISER_SOCKET_ERROR_WOULD_BLOCK));
    client = P(MISER_PRIM_OS_SOCKET, 2, FIX(4), vm.nil);
    CHECK(P(MISER_PRIM_OS_CONNECT_TIMEOUT, 4, client, here, port_of(server), FIX(5000000)) == FIX(0));
    CHECK(P(MISER_PRIM_OS_SOCKET_OPTION, 3, client, FIX(MISER_SOCKET_NODELAY), vm.t) == FIX(0));
    CHECK(P(MISER_PRIM_OS_GET_SOCKET_OPTION, 2, client, FIX(MISER_SOCKET_NODELAY)) == FIX(1));
    CHECK(P(MISER_PRIM_OS_SOCKET_OPTION, 3, client, FIX(MISER_SOCKET_RECEIVE_TIMEOUT), FIX(250000)) ==
          FIX(0));
    v = P(MISER_PRIM_OS_GET_SOCKET_OPTION, 2, client, FIX(MISER_SOCKET_RECEIVE_TIMEOUT));
    CHECK(is_fixnum(v) && fixnum_value(v) >= 250000);
#ifdef _WIN32
    /* 30 days in microseconds exceeds signed INT_MAX ms, but fits unsigned DWORD ms. */
    CHECK(P(MISER_PRIM_OS_SOCKET_OPTION, 3, client, FIX(MISER_SOCKET_RECEIVE_TIMEOUT),
            FIX(INT64_C(2592000000000))) == FIX(0));
    v = P(MISER_PRIM_OS_GET_SOCKET_OPTION, 2, client, FIX(MISER_SOCKET_RECEIVE_TIMEOUT));
    CHECK(is_fixnum(v) && fixnum_value(v) == INT64_C(2592000000000));
    /* Exceeding UINT32_MAX ms is rejected rather than silently shortened. */
    v = P(MISER_PRIM_OS_SOCKET_OPTION, 3, client, FIX(MISER_SOCKET_RECEIVE_TIMEOUT),
          FIX(INT64_C(5000000000000)));
    CHECK(is_code(v));
    CHECK(P(MISER_PRIM_OS_SOCKET_ERROR_KIND, 1, v) == FIX(MISER_SOCKET_ERROR_INVALID_ARGUMENT));
#endif
    CHECK(P(MISER_PRIM_OS_SOCKET_OPTION, 3, client, FIX(MISER_SOCKET_RECEIVE_TIMEOUT), vm.nil) ==
          FIX(0));
    CHECK(P(MISER_PRIM_OS_GET_SOCKET_OPTION, 2, client, FIX(MISER_SOCKET_RECEIVE_TIMEOUT)) ==
          FIX(0));
    obj(fds)[1] = server;
    v = P(MISER_PRIM_OS_POLL, 2, fds, FIX(5000000));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == vm.t);
    peer = P(MISER_PRIM_OS_ACCEPT_NONBLOCKING, 1, server);
    CHECK(is_fixnum(peer) && fixnum_value(peer) > 2);
    v = P(MISER_PRIM_OS_SOCKET_ADDRESS, 2, peer, vm.t);
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[2] == port_of(client));
    CHECK(P(MISER_PRIM_WRITE_BYTES, 4, client, S("hi"), FIX(0), FIX(2)) == FIX(2));
    CHECK(P(MISER_PRIM_OS_SHUTDOWN, 2, client, FIX(1)) == FIX(0));
    CHECK(strcmp(drain(peer), "hi") == 0);
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, client) == FIX(0));
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, server) == FIX(0));
    /* Closed descriptor classifies as bad-file-descriptor. */
    v = P(MISER_PRIM_OS_GET_SOCKET_OPTION, 2, client, FIX(MISER_SOCKET_NODELAY));
    CHECK(is_code(v));
    CHECK(P(MISER_PRIM_OS_SOCKET_ERROR_KIND, 1, v) ==
          FIX(MISER_SOCKET_ERROR_BAD_FILE_DESCRIPTOR));

    server = P(MISER_PRIM_OS_SOCKET, 2, FIX(4), vm.t);
    CHECK(P(MISER_PRIM_OS_BIND, 3, server, here, FIX(0)) == FIX(0));
    obj(fds)[1] = server;
    v = P(MISER_PRIM_OS_POLL, 2, fds, FIX(0));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == vm.nil);
    client = P(MISER_PRIM_OS_SOCKET, 2, FIX(4), vm.t);
    CHECK(P(MISER_PRIM_OS_SEND_TO, 6, client, S("yo"), FIX(0), FIX(2), here, port_of(server)) ==
          FIX(2));
    v = P(MISER_PRIM_OS_RECEIVE_FROM, 4, server, buffer, FIX(0), FIX(16));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == FIX(2));
    CHECK(memcmp(obj(buffer) + 1, "yo", 2) == 0 && obj(v)[3] == port_of(client));
    /* Connected UDP send with NIL destination. */
    CHECK(P(MISER_PRIM_OS_CONNECT_TIMEOUT, 4, client, here, port_of(server), vm.nil) == FIX(0));
    CHECK(P(MISER_PRIM_OS_SEND_TO, 6, client, S("ok"), FIX(0), FIX(2), vm.nil, vm.nil) == FIX(2));
    v = P(MISER_PRIM_OS_RECEIVE_FROM, 4, server, buffer, FIX(0), FIX(16));
    CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == FIX(2));
    CHECK(memcmp(obj(buffer) + 1, "ok", 2) == 0);
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, client) == FIX(0));
    CHECK(P(MISER_PRIM_OS_CLOSE, 1, server) == FIX(0));
    test_vm_free(&th);
    return 0;
}

/* The port that the operating system reports for its own descriptor of a
 * socket, or -1. */
static int native_port(uintptr_t native)
{
    struct sockaddr_in a;
#ifdef _WIN32
    int n = sizeof a;

    if (getsockname((SOCKET)native, (struct sockaddr *)&a, &n) != 0) {
        return -1;
    }
#else
    socklen_t n = sizeof a;

    if (getsockname((int)native, (struct sockaddr *)&a, &n) != 0) {
        return -1;
    }
#endif
    return ntohs(a.sin_port);
}

static int native_close(uintptr_t native)
{
#ifdef _WIN32
    return closesocket((SOCKET)native);
#else
    return close((int)native);
#endif
}

int test_os_socket_descriptors(void)
{
    value here, server, v;
    uintptr_t native = 0, other = 0;
    uint64_t gen;
    long fd, file;
    int port;

    test_vm_init(&th, 1 << 20);
    here = alloc_object(&th, MISER_WIDETAG_U8_VECTOR, 4);
    handle_push(&th, here);
    memcpy(obj(here) + 1, "\x7f\0\0\x01", 4);
    test_start_sockets();
    server = P(MISER_PRIM_OS_SOCKET, 2, FIX(4), vm.nil);
    CHECK(P(MISER_PRIM_OS_BIND, 3, server, here, FIX(0)) == FIX(0));
    fd = (long)fixnum_value(server);
    port = (int)fixnum_value(port_of(server));

    /* The descriptor is the one by which the operating system knows the
     * socket. */
    CHECK(os_socket_descriptor(fd, &native) == 0 && native_port(native) == port);
    v = P(MISER_PRIM_OS_SOCKET_DESCRIPTOR, 1, server);
    CHECK(is_fixnum(v) && (uintptr_t)fixnum_value(v) == native);
#ifndef _WIN32
    CHECK(native == (uintptr_t)fd);
#endif

    /* Only an open socket has one, and only it is detached. */
    file = os_open_temporary_file();
    CHECK(file > 2);
    CHECK(os_socket_descriptor(file, &other) < 0);
    CHECK(is_code(P(MISER_PRIM_OS_DETACH_SOCKET, 1, FIX(file))));
    CHECK(os_file_size(file) == 0);
    CHECK(os_close(file) == 0);
    CHECK(os_socket_descriptor(file, &other) < 0);
    CHECK(is_code(P(MISER_PRIM_OS_SOCKET_DESCRIPTOR, 1, FIX(-1))));
    CHECK(is_code(P(MISER_PRIM_OS_DETACH_SOCKET, 1, FIX(-1))));

    /* A detachment that names another descriptor changes nothing. */
    gen = os_fd_generation(fd);
    CHECK(os_socket_detach(fd, native + 1) < 0);
    CHECK(os_fd_generation(fd) == gen && port_of(server) == FIX(port));

    /* A detached socket stays open, and the VM has forgotten it. */
    v = P(MISER_PRIM_OS_DETACH_SOCKET, 1, server);
    CHECK(is_fixnum(v) && (uintptr_t)fixnum_value(v) == native);
    CHECK(os_fd_generation(fd) != gen);
    CHECK(native_port(native) == port);
#ifdef _WIN32
    CHECK(is_code(P(MISER_PRIM_OS_SOCKET_DESCRIPTOR, 1, server)));
    CHECK(is_code(P(MISER_PRIM_OS_DETACH_SOCKET, 1, server)));
    CHECK(is_code(P(MISER_PRIM_OS_CLOSE, 1, server)));
    CHECK(native_port(native) == port);
#endif

    /* Its owner closes it. What gets its number next is what it is, and not
     * what the VM last saw there. */
    CHECK(native_close(native) == 0);
#ifdef _WIN32
    file = os_open_temporary_file();
    CHECK(file == fd && os_fd_kind(file) == OS_FD_OTHER);
    CHECK(os_socket_descriptor(file, &other) < 0);
    CHECK(os_close(file) == 0);
#else
    CHECK(os_fd_kind(fd) == OS_FD_OTHER && os_socket_descriptor(fd, &other) < 0);
    file = socket(AF_INET, SOCK_DGRAM, 0);
    CHECK(file == fd && os_fd_kind(file) == OS_FD_SOCKET);
    CHECK(os_socket_detach(file, (uintptr_t)file) == 0 && close((int)file) == 0);
    file = open("/dev/null", O_RDONLY);
    CHECK(file == fd && os_fd_kind(file) == OS_FD_OTHER);
    CHECK(os_socket_descriptor(file, &other) < 0);
    CHECK(close((int)file) == 0);
#endif
    test_vm_free(&th);
    return 0;
}

/* Shared by the threads of test_os_threads. */
static struct {
    void *mutex, *cond, *ready;
    long count;
    int waiting, go;
} shared;

static void count_up(void *precise)
{
    int i;

    os_mutex_lock(shared.mutex);
    shared.waiting++;
    os_cond_broadcast(shared.ready);
    while (!shared.go) {
        if (!precise) {
            os_cond_wait(shared.cond, shared.mutex, -1);
        } else if (os_cond_wait_precise(shared.cond, shared.mutex, 5000000) != 0) {
            os_mutex_unlock(shared.mutex);
            return;
        }
    }
    os_mutex_unlock(shared.mutex);
    for (i = 0; i < 10000; i++) {
        os_mutex_lock(shared.mutex);
        shared.count++;
        os_mutex_unlock(shared.mutex);
        if (i % 1000 == 0) {
            os_thread_yield();
        }
    }
}

/* A broadcast wakes both ordinary and precise waiters on the same
 * condition. Only threads that got the signal count up. */
int test_os_threads(void)
{
    void *threads[4];
    int i;

    shared.mutex = os_mutex_new();
    shared.cond = os_cond_new();
    shared.ready = os_cond_new();
    CHECK(shared.mutex && shared.cond && shared.ready);
    for (i = 0; i < 4; i++) {
        CHECK(os_thread_start(count_up, i % 2 ? &shared : 0, &threads[i]) == 0);
    }
    os_mutex_lock(shared.mutex);
    while (shared.waiting < 4) {
        os_cond_wait(shared.ready, shared.mutex, -1);
    }
    for (i = 0; i < 100 && !os_cond_wait(shared.cond, shared.mutex, 1000); i++) {
    }
    CHECK(i < 100);
    CHECK(os_cond_wait_precise(shared.cond, shared.mutex, 1000) == 1);
    shared.go = 1;
    os_cond_broadcast(shared.cond);
    os_mutex_unlock(shared.mutex);
    for (i = 0; i < 4; i++) {
        os_thread_join(threads[i]);
    }
    CHECK(shared.count == 40000);
    os_cond_free(shared.ready);
    os_cond_free(shared.cond);
    os_mutex_free(shared.mutex);
    return 0;
}

/* Foreign libraries, memory, and functions. */

#ifdef _WIN32
/* Name the UCRT explicitly on Windows, even in a statically linked VM. */
#define C_LIBRARY S("ucrtbase.dll")

/* SetLastError itself uses __stdcall on x86. Call through the C ABI. */
static void test_set_last_error(uint32_t code)
{
    os_set_last_error(code);
}
#else
#define C_LIBRARY vm.nil
#endif

#define F(type) FIX(MISER_FOREIGN_TYPE_##type)
#define F_SIZE (sizeof(size_t) == 4 ? F(U32) : F(U64))

/* A new u8-vector or simple vector of the n arguments, kept alive until
 * end. */
static value vector_of(unsigned widetag, int n, ...)
{
    value v = alloc_object(&th, widetag, (uint64_t)n);
    va_list ap;
    int i;

    va_start(ap, n);
    for (i = 0; i < n; i++) {
        value x = va_arg(ap, value);

        if (widetag == MISER_WIDETAG_U8_VECTOR) {
            ((unsigned char *)(obj(v) + 1))[i] = (unsigned char)fixnum_value(x);
        } else {
            obj(v)[1 + i] = x;
        }
    }
    va_end(ap);
    handle_push(&th, v);
    return v;
}

#define TYPES(...) vector_of(MISER_WIDETAG_U8_VECTOR, __VA_ARGS__)
#define VALUES(...) vector_of(MISER_WIDETAG_SIMPLE_VECTOR, __VA_ARGS__)

static double number(value v)
{
    return is_flonum(v) ? flonum_value(v)
           : is_type(v, MISER_WIDETAG_DOUBLE_FLOAT) ? bits_double(obj(v)[MISER_DOUBLE_FLOAT_BITS])
                                                    : -1;
}

/* A foreign pointer, kept alive until end. */
static value kept(value p)
{
    handle_push(&th, p);
    return p;
}

struct test_tiny {
    uint8_t a, b;
};

struct test_pair {
    int32_t x;
    double y;
};

struct test_rect {
    struct test_pair a, b;
};

static struct test_tiny test_tiny_swap(struct test_tiny t)
{
    struct test_tiny out;

    out.a = t.b;
    out.b = t.a;
    return out;
}

static struct test_pair test_pair_add(struct test_pair a, struct test_pair b, int32_t scale)
{
    struct test_pair out;

    out.x = (a.x + b.x) * scale;
    out.y = (a.y + b.y) * (double)scale;
    return out;
}

static double test_rect_sum(struct test_rect r)
{
    return (double)(r.a.x + r.b.x) + r.a.y + r.b.y;
}

#ifndef MISER_NO_FFI
static int test_variadic_sum(struct test_tiny initial, int count, ...)
{
    int sum = initial.a + initial.b;
    va_list ap;

    va_start(ap, count);
    while (count-- > 0) {
        sum += va_arg(ap, int);
    }
    va_end(ap);
    return sum;
}
#endif

static value fn_pointer(void (*f)(void))
{
    uintptr_t addr;
    value n;

    memcpy(&addr, &f, sizeof addr);
    if (integer_from_u64(&th, addr, &n) != PRIM_OK) {
        return vm.nil;
    }
    return kept(P(MISER_PRIM_MAKE_FOREIGN_POINTER, 1, n));
}

#ifdef MISER_NO_FFI
/* Whether every signature of five or six integer arguments with doubles
 * among them, which the table does not have, traps instead of calling f
 * through another signature. */
static int no_late_doubles(value f)
{
    unsigned n, mask, i;

    for (n = 5; n <= 6; n++) {
        for (mask = 1; mask < 1u << n; mask++) {
            value types = kept(alloc_object(&th, MISER_WIDETAG_U8_VECTOR, 1 + n));
            value values = kept(alloc_object(&th, MISER_WIDETAG_SIMPLE_VECTOR, n));
            unsigned char *t = (unsigned char *)(obj(types) + 1);

            t[0] = MISER_FOREIGN_TYPE_S32;
            for (i = 0; i < n; i++) {
                t[1 + i] = mask >> i & 1 ? MISER_FOREIGN_TYPE_DOUBLE : MISER_FOREIGN_TYPE_S32;
                obj(values)[1 + i] = mask >> i & 1 ? make_double(&th, 1.0) : FIX(1);
            }
            if (P(MISER_PRIM_FOREIGN_CALL, 3, f, types, values) ||
                trap != MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE) {
                return 0;
            }
        }
    }
    return 1;
}
#endif

/* Call C library functions through a fixed signature or libffi: integers
 * and pointers, narrow results, doubles, and a double with an integer.
 * Read and write foreign memory, but not through a null pointer. */
int test_foreign(void)
{
    value lib, p, q, s, buffer;

    test_vm_init(&th, 1 << 20);
#ifdef MISER_NO_FFI
    p = fn_pointer((void (*)(void))abs);
    CHECK(no_late_doubles(p));
#if UINTPTR_MAX == UINT32_MAX
    CHECK(!P(MISER_PRIM_FOREIGN_CALL, 3, p, TYPES(2, F(S32), F(U64)), VALUES(1, FIX(1))) &&
          trap == MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE);
    CHECK(!P(MISER_PRIM_FOREIGN_CALL, 3, p, TYPES(2, F(S64), F(S32)), VALUES(1, FIX(1))) &&
          trap == MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE);
#endif
#endif
#ifdef _WIN32
    {
        /* Look up both kinds of process symbol before opening any DLL. */
        value self = kept(P(MISER_PRIM_FOREIGN_LIBRARY_OPEN, 1, vm.nil));

        CHECK(is_type(self, MISER_WIDETAG_FOREIGN_POINTER));
        CHECK(is_type(P(MISER_PRIM_FOREIGN_LIBRARY_SYMBOL, 2, self, S("strlen")),
                      MISER_WIDETAG_FOREIGN_POINTER));
        p = kept(P(MISER_PRIM_FOREIGN_LIBRARY_SYMBOL, 2, self, S("GetCurrentProcessId")));
        CHECK(is_type(p, MISER_WIDETAG_FOREIGN_POINTER));
#ifdef _WIN64
        CHECK(P(MISER_PRIM_FOREIGN_CALL, 3, p, TYPES(1, F(U32)), VALUES(0)) == FIX(os_process_id()));
#endif
        CHECK(P(MISER_PRIM_FOREIGN_LIBRARY_SYMBOL, 2, self, S("miser_no_such_symbol")) == vm.nil);
        CHECK(P(MISER_PRIM_FOREIGN_LIBRARY_CLOSE, 1, self) == vm.t);
    }
#endif
    /* Resolve the VM's own memset even when a loader could supply it. */
    buffer = kept(alloc_object(&th, MISER_WIDETAG_U8_VECTOR, 8));
    p = kept(P(MISER_PRIM_VECTOR_DATA_POINTER, 1, buffer));
    q = kept(P(MISER_PRIM_FOREIGN_LIBRARY_SYMBOL, 2, vm.nil, S("memset")));
    q = P(MISER_PRIM_FOREIGN_CALL, 3, q, TYPES(4, F(POINTER), F(POINTER), F(S32), F_SIZE),
          VALUES(3, p, FIX('A'), FIX(4)));
    CHECK(q && P(MISER_PRIM_FOREIGN_POINTER_ADDRESS, 1, q) ==
                   P(MISER_PRIM_FOREIGN_POINTER_ADDRESS, 1, p));
    CHECK(memcmp(obj(buffer) + 1, "AAAA\0\0\0\0", 8) == 0);
    lib = kept(P(MISER_PRIM_FOREIGN_LIBRARY_OPEN, 1, C_LIBRARY));
    CHECK(is_type(P(MISER_PRIM_FOREIGN_LIBRARY_OPEN, 1, S("miser-no-such-library")),
                  MISER_WIDETAG_STRING));
#if defined(__GLIBC__) || defined(__APPLE__) || defined(_WIN32)
    CHECK(is_type(lib, MISER_WIDETAG_FOREIGN_POINTER));
#endif
    /* A fully static build loads no libraries. */
    if (is_type(lib, MISER_WIDETAG_FOREIGN_POINTER)) {
#define FUNCTION(name) kept(P(MISER_PRIM_FOREIGN_LIBRARY_SYMBOL, 2, lib, S(name)))
        CHECK(FUNCTION("miser_no_such_symbol") == vm.nil);
        s = S("h\xc3\xa9llo");
        p = kept(P(MISER_PRIM_VECTOR_DATA_POINTER, 1, s));
        CHECK(P(MISER_PRIM_FOREIGN_CALL, 3, FUNCTION("strlen"), TYPES(2, F_SIZE, F(POINTER)),
                VALUES(1, p)) == FIX(6));
        p = kept(P(MISER_PRIM_VECTOR_DATA_POINTER, 1, S("-42")));
        CHECK(P(MISER_PRIM_FOREIGN_CALL, 3, FUNCTION("atoi"), TYPES(2, F(S32), F(POINTER)),
                VALUES(1, p)) == FIX(-42));
        CHECK(number(P(MISER_PRIM_FOREIGN_CALL, 3, FUNCTION("pow"),
                       TYPES(3, F(DOUBLE), F(DOUBLE), F(DOUBLE)),
                       VALUES(2, make_double(&th, 2.0), make_double(&th, 10.0)))) == 1024.0);
        CHECK(number(P(MISER_PRIM_FOREIGN_CALL, 3, FUNCTION("ldexp"),
                       TYPES(3, F(DOUBLE), F(DOUBLE), F(S32)),
                       VALUES(2, make_double(&th, 3.0), FIX(-1)))) == 1.5);
        /* The 32-bit UCRT exports truncf, but defines sqrtf in a header. */
        q = P(MISER_PRIM_FOREIGN_CALL, 3, FUNCTION("truncf"), TYPES(2, F(FLOAT), F(FLOAT)),
              VALUES(1, make_single_float(2.5f)));
#ifdef MISER_NO_FFI
        CHECK(!q && trap == MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE);
#else
        CHECK(q == make_single_float(2.0f));
#endif
        {
            value fmt = kept(P(MISER_PRIM_VECTOR_DATA_POINTER, 1, S("%s:%d")));
            value word = kept(P(MISER_PRIM_VECTOR_DATA_POINTER, 1, S("hi")));
            value out = alloc_object(&th, MISER_WIDETAG_U8_VECTOR, 32);
#ifdef _WIN32
            value varlib = kept(P(MISER_PRIM_FOREIGN_LIBRARY_OPEN, 1, S("msvcrt.dll")));
            value fn_sn = is_type(varlib, MISER_WIDETAG_FOREIGN_POINTER)
                              ? kept(P(MISER_PRIM_FOREIGN_LIBRARY_SYMBOL, 2, varlib, S("_snprintf")))
                              : vm.nil;
#else
            value fn_sn = FUNCTION("snprintf");
#endif

            handle_push(&th, out);
            p = kept(P(MISER_PRIM_VECTOR_DATA_POINTER, 1, out));
            CHECK(is_type(fn_sn, MISER_WIDETAG_FOREIGN_POINTER));
            q = P(MISER_PRIM_FOREIGN_CALL_VAR, 4, fn_sn,
                  TYPES(6, F(S32), F(POINTER), F_SIZE, F(POINTER), F(POINTER), F(S32)), FIX(3),
                  VALUES(5, p, FIX(32), fmt, word, FIX(7)));
#ifdef MISER_NO_FFI
            CHECK(!q && trap == MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE);
#else
            CHECK(q == FIX(4));
            CHECK(memcmp(obj(out) + 1, "hi:7\0", 5) == 0);
            CHECK(!P(MISER_PRIM_FOREIGN_CALL_VAR, 4, fn_sn,
                     TYPES(6, F(S32), F(POINTER), F_SIZE, F(POINTER), F(POINTER), F(S32)), FIX(0),
                     VALUES(5, p, FIX(32), fmt, word, FIX(7))) &&
                  trap == MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE);
            CHECK(!P(MISER_PRIM_FOREIGN_CALL_VAR, 4, fn_sn,
                     TYPES(6, F(S32), F(POINTER), F_SIZE, F(POINTER), F(POINTER), F(S32)), FIX(6),
                     VALUES(5, p, FIX(32), fmt, word, FIX(7))) &&
                  trap == MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE);
#endif
#ifdef _WIN32
            if (is_type(varlib, MISER_WIDETAG_FOREIGN_POINTER)) {
                CHECK(P(MISER_PRIM_FOREIGN_LIBRARY_CLOSE, 1, varlib) == vm.t);
            }
#endif
        }
#ifdef _WIN32
        p = fn_pointer((void (*)(void))test_set_last_error);
        CHECK(P(MISER_PRIM_FOREIGN_LAST_ERROR, 1, FIX(0)) == FIX(0));
        CHECK(P(MISER_PRIM_FOREIGN_CALL, 3, p, TYPES(2, F(VOID), F(U32)),
                VALUES(1, FIX(12345))) == vm.nil);
        CHECK(P(MISER_PRIM_FOREIGN_LAST_ERROR, 1, vm.nil) == FIX(12345));
#else
        {
            value fn_close = FUNCTION("close");

            if (is_type(fn_close, MISER_WIDETAG_FOREIGN_POINTER)) {
                CHECK(P(MISER_PRIM_FOREIGN_LAST_ERROR, 1, FIX(0)) == FIX(0));
                CHECK(P(MISER_PRIM_FOREIGN_CALL, 3, fn_close, TYPES(2, F(S32), F(S32)),
                        VALUES(1, FIX(-1))) == FIX(-1));
                CHECK(P(MISER_PRIM_FOREIGN_LAST_ERROR, 1, vm.nil) != FIX(0));
            }
        }
#endif
#undef FUNCTION
        CHECK(P(MISER_PRIM_FOREIGN_LIBRARY_CLOSE, 1, lib) == vm.t);
    }
    q = kept(P(MISER_PRIM_FFI_INFO, 0));
    CHECK(is_type(q, MISER_WIDETAG_SIMPLE_VECTOR) && header_info(obj(q)[0]) == 4);
#ifdef MISER_NO_FFI
    CHECK((fixnum_value(obj(q)[1]) & MISER_FFI_CAP_LIBFFI) == 0);
#else
    CHECK((fixnum_value(obj(q)[1]) & MISER_FFI_CAP_LIBFFI) != 0);
#endif
#if defined(__GLIBC__) || defined(__APPLE__) || defined(_WIN32)
    CHECK((fixnum_value(obj(q)[1]) & MISER_FFI_CAP_DYNAMIC_LOADING) != 0);
#endif
    CHECK(obj(q)[2] == FIX((int64_t)sizeof(long)));
    CHECK(obj(q)[3] == FIX((int64_t)sizeof(wchar_t)));
    CHECK(obj(q)[4] == FIX(CHAR_MIN < 0 ? 1 : 0));
    CHECK(P(MISER_PRIM_FOREIGN_LAST_ERROR, 1, FIX(42)) == FIX(42));
    CHECK(P(MISER_PRIM_FOREIGN_LAST_ERROR, 1, vm.nil) == FIX(42));
    CHECK(!P(MISER_PRIM_FOREIGN_LAST_ERROR, 1, S("bad")) && trap == MISER_TRAP_TYPE_ERROR);
    {
        value tiny_t = VALUES(2, F(U8), F(U8));
        value pair_t = VALUES(2, F(S32), F(DOUBLE));
        value rect_t = VALUES(2, pair_t, pair_t);
        value tiny_in = kept(P(MISER_PRIM_FOREIGN_ALLOC, 1, FIX(2)));
        value tiny_out = kept(P(MISER_PRIM_FOREIGN_ALLOC, 1, FIX(2)));
        value fn_tiny = fn_pointer((void (*)(void))test_tiny_swap);
        value sig_tiny = VALUES(2, tiny_t, tiny_t);

        CHECK(P(MISER_PRIM_FOREIGN_SET, 4, tiny_in, FIX(0), F(U8), FIX(0x12)) == FIX(0x12));
        CHECK(P(MISER_PRIM_FOREIGN_SET, 4, tiny_in, FIX(1), F(U8), FIX(0x34)) == FIX(0x34));
        q = P(MISER_PRIM_FOREIGN_CALL_STRUCT, 5, fn_tiny, sig_tiny, vm.nil, VALUES(1, tiny_in),
              tiny_out);
#ifdef MISER_NO_FFI
        CHECK(!q && trap == MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE);
        (void)rect_t;
        (void)test_pair_add;
        (void)test_rect_sum;
#else
        CHECK(q == tiny_out);
        CHECK(P(MISER_PRIM_FOREIGN_REF, 3, tiny_out, FIX(0), F(U8)) == FIX(0x34));
        CHECK(P(MISER_PRIM_FOREIGN_REF, 3, tiny_out, FIX(1), F(U8)) == FIX(0x12));
        /* Missing result buffer for struct return traps foreign-value-error. */
        CHECK(!P(MISER_PRIM_FOREIGN_CALL_STRUCT, 5, fn_tiny, sig_tiny, vm.nil, VALUES(1, tiny_in),
                 vm.nil) &&
              trap == MISER_TRAP_FOREIGN_VALUE_ERROR);
        {
            enum { count = 32 };
            value fn = fn_pointer((void (*)(void))test_variadic_sum);
            value sig = kept(alloc_object(&th, MISER_WIDETAG_SIMPLE_VECTOR, 3 + count));
            value args = kept(alloc_object(&th, MISER_WIDETAG_SIMPLE_VECTOR, 2 + count));
            int i;

            obj(sig)[1] = F(S32);
            obj(sig)[2] = tiny_t;
            obj(sig)[3] = F(S32);
            obj(args)[1] = tiny_in;
            obj(args)[2] = FIX(count);
            for (i = 1; i <= count; i++) {
                obj(sig)[3 + i] = F(S32);
                obj(args)[2 + i] = FIX(i);
            }
            CHECK(P(MISER_PRIM_FOREIGN_CALL_STRUCT, 5, fn, sig, FIX(2), args, vm.nil) ==
                  FIX(0x12 + 0x34 + count * (count + 1) / 2));
        }
        {
            value pa = kept(P(MISER_PRIM_FOREIGN_ALLOC, 1, FIX(sizeof(struct test_pair))));
            value pb = kept(P(MISER_PRIM_FOREIGN_ALLOC, 1, FIX(sizeof(struct test_pair))));
            value po = kept(P(MISER_PRIM_FOREIGN_ALLOC, 1, FIX(sizeof(struct test_pair))));
            value rect = kept(P(MISER_PRIM_FOREIGN_ALLOC, 1, FIX(sizeof(struct test_rect))));
            value fn_pair = fn_pointer((void (*)(void))test_pair_add);
            value fn_rect = fn_pointer((void (*)(void))test_rect_sum);
            value sig_pair = VALUES(4, pair_t, pair_t, pair_t, F(S32));
            value sig_rect = VALUES(2, F(DOUBLE), rect_t);
            size_t yoff = offsetof(struct test_pair, y);
            size_t boff = offsetof(struct test_rect, b);

            CHECK(P(MISER_PRIM_FOREIGN_SET, 4, pa, FIX(0), F(S32), FIX(3)) == FIX(3));
            CHECK(P(MISER_PRIM_FOREIGN_SET, 4, pa, FIX((int64_t)yoff), F(DOUBLE),
                    make_double(&th, 1.5)));
            CHECK(P(MISER_PRIM_FOREIGN_SET, 4, pb, FIX(0), F(S32), FIX(4)) == FIX(4));
            CHECK(P(MISER_PRIM_FOREIGN_SET, 4, pb, FIX((int64_t)yoff), F(DOUBLE),
                    make_double(&th, 2.25)));
            CHECK(P(MISER_PRIM_FOREIGN_CALL_STRUCT, 5, fn_pair, sig_pair, vm.nil,
                    VALUES(3, pa, pb, FIX(2)), po) == po);
            CHECK(P(MISER_PRIM_FOREIGN_REF, 3, po, FIX(0), F(S32)) == FIX(14));
            CHECK(number(P(MISER_PRIM_FOREIGN_REF, 3, po, FIX((int64_t)yoff), F(DOUBLE))) == 7.5);

            CHECK(P(MISER_PRIM_FOREIGN_SET, 4, rect, FIX(0), F(S32), FIX(10)) == FIX(10));
            CHECK(P(MISER_PRIM_FOREIGN_SET, 4, rect, FIX((int64_t)yoff), F(DOUBLE),
                    make_double(&th, 0.5)));
            CHECK(P(MISER_PRIM_FOREIGN_SET, 4, rect, FIX((int64_t)boff), F(S32), FIX(20)) ==
                  FIX(20));
            CHECK(P(MISER_PRIM_FOREIGN_SET, 4, rect, FIX((int64_t)(boff + yoff)), F(DOUBLE),
                    make_double(&th, 1.25)));
            q = P(MISER_PRIM_FOREIGN_CALL_STRUCT, 5, fn_rect, sig_rect, vm.nil, VALUES(1, rect),
                  vm.nil);
            CHECK(number(q) == 31.75);
            /* Empty struct descriptor traps unsupported-foreign-type. */
            CHECK(!P(MISER_PRIM_FOREIGN_CALL_STRUCT, 5, fn_rect,
                     VALUES(2, F(DOUBLE), VALUES(0)), vm.nil, VALUES(1, rect), vm.nil) &&
                  trap == MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE);
            CHECK(P(MISER_PRIM_FOREIGN_FREE, 1, pa) == vm.nil);
            CHECK(P(MISER_PRIM_FOREIGN_FREE, 1, pb) == vm.nil);
            CHECK(P(MISER_PRIM_FOREIGN_FREE, 1, po) == vm.nil);
            CHECK(P(MISER_PRIM_FOREIGN_FREE, 1, rect) == vm.nil);
        }
#endif
        CHECK(P(MISER_PRIM_FOREIGN_FREE, 1, tiny_in) == vm.nil);
        CHECK(P(MISER_PRIM_FOREIGN_FREE, 1, tiny_out) == vm.nil);
    }
    p = kept(P(MISER_PRIM_FOREIGN_ALLOC, 1, FIX(16)));
    CHECK(is_type(p, MISER_WIDETAG_FOREIGN_POINTER));
    CHECK(P(MISER_PRIM_FOREIGN_SET, 4, p, FIX(0), F(U32), FIX(0xDEADBEEF)) == FIX(0xDEADBEEF));
    CHECK(P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(0), F(U32)) == FIX(0xDEADBEEF));
    CHECK(P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(0), F(S8)) == FIX(-0x11));
    CHECK(P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(2), F(U16)) == FIX(0xDEAD));
    CHECK(P(MISER_PRIM_FOREIGN_SET, 4, p, FIX(8), F(DOUBLE), make_double(&th, 2.5)));
    CHECK(number(P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(8), F(DOUBLE))) == 2.5);
    /* Unaligned loads of the same bits need two unsigned digits or one signed digit. */
    CHECK(integer_from_s64(&th, INT64_MIN, &q) == PRIM_OK);
    CHECK(P(MISER_PRIM_FOREIGN_SET, 4, p, FIX(1), F(S64), q) == q);
    CHECK(P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(5), F(U32)) == FIX(0x80000000));
    q = P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(1), F(U64));
    CHECK(is_type(q, MISER_WIDETAG_BIGNUM) && header_info(obj(q)[0]) == 2 &&
          obj(q)[1] == SIGN_BIT && obj(q)[2] == 0);
    CHECK(P(MISER_PRIM_FOREIGN_SET, 4, p, FIX(3), F(U64), q) == q);
    q = P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(3), F(S64));
    CHECK(is_type(q, MISER_WIDETAG_BIGNUM) && header_info(obj(q)[0]) == 1 && obj(q)[1] == SIGN_BIT);
    CHECK(P(MISER_PRIM_FOREIGN_SET, 4, p, FIX(1), F(DOUBLE), make_double(&th, 1e300)));
    CHECK(number(P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(1), F(DOUBLE))) == 1e300);
    CHECK(P(MISER_PRIM_FOREIGN_SET, 4, p, FIX(sizeof(void *)), F(U32), FIX(42)) == FIX(42));
    CHECK(P(MISER_PRIM_FOREIGN_SET, 4, p, FIX(0), F(POINTER), p) == p);
    CHECK(P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(sizeof(void *)), F(U32)) == FIX(42));
    q = P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(0), F(POINTER));
    CHECK(q && P(MISER_PRIM_FOREIGN_POINTER_ADDRESS, 1, q) ==
                   P(MISER_PRIM_FOREIGN_POINTER_ADDRESS, 1, p));
#if UINTPTR_MAX == UINT32_MAX
    CHECK(!P(MISER_PRIM_MAKE_FOREIGN_POINTER, 1, FIX(INT64_C(1) << 32)) &&
          trap == MISER_TRAP_FOREIGN_VALUE_ERROR);
    CHECK(P(MISER_PRIM_FOREIGN_ALLOC, 1, FIX((INT64_C(1) << 32) + 1)) == vm.nil);
    CHECK(!P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(INT64_C(1) << 32), F(U8)) &&
          trap == MISER_TRAP_FOREIGN_VALUE_ERROR);
#endif
    CHECK(!P(MISER_PRIM_FOREIGN_SET, 4, p, FIX(0), F(U8), FIX(256)) &&
          trap == MISER_TRAP_FOREIGN_VALUE_ERROR && th.trap_args[1] == F(U8));
    CHECK(!P(MISER_PRIM_FOREIGN_REF, 3, p, FIX(0), F(VOID)) &&
          trap == MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE);
    CHECK(P(MISER_PRIM_FOREIGN_FREE, 1, p) == vm.nil);
    q = kept(P(MISER_PRIM_MAKE_FOREIGN_POINTER, 1, FIX(0)));
    CHECK(!P(MISER_PRIM_FOREIGN_REF, 3, q, FIX(8), F(U8)) &&
          trap == MISER_TRAP_FOREIGN_VALUE_ERROR && th.trap_args[0] == q);
    CHECK(!P(MISER_PRIM_MAKE_FOREIGN_POINTER, 1, FIX(-1)) && trap == MISER_TRAP_FOREIGN_VALUE_ERROR);
    test_vm_free(&th);
    return 0;
}

/* Cryptographic random bytes: zero-length, subrange preservation,
 * distinct draws, and type/range trapping. */
int test_os_random_bytes(void)
{
    value a, b;
    unsigned char zeros[32] = {0};
    unsigned char *pa, *pb;

    test_vm_init(&th, 1 << 20);
    a = alloc_object(&th, MISER_WIDETAG_U8_VECTOR, 36);
    handle_push(&th, a);
    b = alloc_object(&th, MISER_WIDETAG_U8_VECTOR, 32);
    handle_push(&th, b);
    pa = (unsigned char *)(obj(a) + 1);
    pb = (unsigned char *)(obj(b) + 1);
    memset(pa, 0xA5, 36);
    CHECK(P(MISER_PRIM_OS_RANDOM_BYTES, 3, a, FIX(2), FIX(2)) == FIX(0));
    CHECK(pa[0] == 0xA5 && pa[1] == 0xA5 && pa[2] == 0xA5 && pa[35] == 0xA5);
    CHECK(P(MISER_PRIM_OS_RANDOM_BYTES, 3, a, FIX(2), FIX(34)) == FIX(0));
    CHECK(pa[0] == 0xA5 && pa[1] == 0xA5 && pa[34] == 0xA5 && pa[35] == 0xA5);
    CHECK(memcmp(pa + 2, zeros, 32) != 0);
    CHECK(P(MISER_PRIM_OS_RANDOM_BYTES, 3, b, FIX(0), FIX(32)) == FIX(0));
    CHECK(memcmp(pb, zeros, 32) != 0);
    CHECK(memcmp(pa + 2, pb, 32) != 0);
    CHECK(!P(MISER_PRIM_OS_RANDOM_BYTES, 3, S("not-bytes"), FIX(0), FIX(4)) &&
          trap == MISER_TRAP_TYPE_ERROR);
    CHECK(!P(MISER_PRIM_OS_RANDOM_BYTES, 3, b, FIX(-1), FIX(4)) &&
          trap == MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    CHECK(!P(MISER_PRIM_OS_RANDOM_BYTES, 3, b, FIX(5), FIX(4)) &&
          trap == MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    CHECK(!P(MISER_PRIM_OS_RANDOM_BYTES, 3, b, FIX(0), FIX(33)) &&
          trap == MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    test_vm_free(&th);
    return 0;
}

