/* os.h -- The interface between the Miser VM and the operating system.
 *
 * Every call to the operating system goes through this interface.
 * os_posix.c implements it for Linux, macOS, and the BSDs, and
 * os_win32.c implements it for Windows.
 * os_common.c holds the parts that are portable ISO C.
 */

#ifndef MISER_OS_H
#define MISER_OS_H

#include "port.h"

/* Windows names are UTF-16. Convert to and from WTF-8 to preserve lone
 * surrogates. POSIX names are byte strings. OS_SEPARATORS includes the
 * drive separator on Windows. */
#ifdef _WIN32
#define OS_UTF16 1
#define OS_SEPARATORS "\\/:"
#else
#define OS_UTF16 0
#define OS_SEPARATORS "/"
#endif

static inline size_t utf8_size(uint32_t c)
{
    return c < 0x80 ? 1 : c < 0x800 ? 2 : c < 0x10000 ? 3 : 4;
}

static inline unsigned char *utf8_encode(uint32_t c, unsigned char *b)
{
    static const unsigned char lead[] = {0, 0, 0xC0, 0xE0, 0xF0};
    size_t n = utf8_size(c), j;

    if (n == 1) {
        *b = (unsigned char)c;
        return b + 1;
    }
    b[0] = (unsigned char)(lead[n] | c >> 6 * (n - 1));
    for (j = 1; j < n; j++) {
        b[j] = (unsigned char)(0x80u | (c >> 6 * (n - 1 - j) & 0x3Fu));
    }
    return b + n;
}

/* Return 0 if the platform satisfies the run-time assumptions that
 * port.h cannot check at compile time, or a message describing the
 * first one that it violates. */
const char *os_check_platform(void);

/* Memory. A reservation is address space that cannot be touched until
 * it is committed. Committed memory reads as zero until written, and
 * decommitting it returns it to the system until it is committed
 * again. Only whole reservations are released. */
size_t os_page_size(void);
/* Reserve bytes aligned to align, a power of two no larger than
 * 64 KB. Return 0 on failure. */
void *os_reserve(size_t bytes, size_t align);
/* Return 0 on success. */
int os_commit(void *p, size_t bytes);
void os_decommit(void *p, size_t bytes);
void os_release(void *p, size_t bytes);
/* Current soft virtual address-space limit in bytes, or 0 if unlimited. */
size_t os_address_space_limit(void);

/* Errors. The functions below that can fail return a negative error
 * code: the platform's error number (errno, or GetLastError on
 * Windows), negated. */
enum { OS_ERROR_OTHER, OS_ERROR_MISSING, OS_ERROR_EXISTS, OS_ERROR_INTERRUPTED };
/* Classify the code: a file that does not exist, a file that does,
 * a call that a signal or Ctrl-C interrupted, or another error. */
int os_error_kind(long code);
/* The code for a malformed argument, such as a path holding a zero, and
 * the code for running out of memory. */
long os_invalid(void);
long os_no_memory(void);
/* Describe the code in buf, as UTF-8. */
void os_error_message(long code, char *buf, size_t size);

/* Descriptors: small nonnegative integers for open files, of which 0,
 * 1, and 2 are standard input, output, and error, in UTF-8. Paths, here
 * and below, are UTF-8. Flags are the OPEN- constants of layout.lisp.
 * os_read and os_write return the number of bytes transferred, 0 at end
 * of file. */
long os_open(const char *path, unsigned flags);
/* A private, seekable file open for reading and writing. Its storage
 * lasts until the last descriptor and mapping are released. */
long os_open_temporary_file(void);
long os_close(long fd);
long os_read(long fd, void *buf, size_t bytes);
long os_write(long fd, const void *buf, size_t bytes);
/* Whence is 0 for the start, 1 for the current position, 2 for the
 * end; return the new position. */
int64_t os_seek(long fd, int64_t offset, int whence);
int64_t os_file_size(long fd);
int os_terminal(long fd);
/* Read bytes at offset of the file open on fd into buf, perhaps moving
 * its position. Return 0 on success. */
int os_read_file(long fd, uint64_t offset, void *buf, size_t bytes);
/* Map bytes at offset, a multiple of os_map_alignment(), of the file open
 * on fd copy-on-write, at address want if possible and elsewhere if not.
 * Return the address, or 0 on failure. */
void *os_map_file(long fd, uint64_t offset, size_t bytes, void *want);
void os_unmap_file(void *p, size_t bytes);
/* Whether fd must stay open until all its views have been unmapped. */
int os_mapping_needs_fd(long fd);
/* What file offsets that are mapped must be a multiple of: the page size,
 * or 64 KB on Windows. */
size_t os_map_alignment(void);

/* Files by name. Kind is 0 for a file, 1 for a directory, and 2 for
 * anything else; modified is in seconds since 1970. */
struct os_stat {
    int kind;
    int64_t size;
    int64_t modified;
};
long os_stat(const char *path, struct os_stat *st);
long os_delete_file(const char *path);
/* Let the file run as a program: on POSIX, allow execution wherever
 * reading is allowed. */
long os_make_executable(const char *path);
/* Replace any file to. */
long os_rename_file(const char *from, const char *to);
/* Replace the file to, giving from its permissions and, where the
 * process can, its owner. */
long os_replace_file(const char *from, const char *to);
/* Atomically install from at to only if to does not already exist,
 * removing from on success and leaving both untouched if to exists. */
long os_install_file(const char *from, const char *to);
long os_make_directory(const char *path);
long os_delete_directory(const char *path);
/* Delete the directory and everything in it. Links in it, and on Windows
 * junctions and other reparse points, are deleted, never followed; the
 * directory itself must not be one. */
long os_delete_tree(const char *path);
/* Set *names to a new array of the *count new names in the directory,
 * other than . and ..; the caller frees them all. */
long os_list_directory(const char *path, char ***names, size_t *count);
int os_add_string(char ***list, size_t *n, size_t *capacity, char *s);
void os_free_strings(char **strings, size_t n);
/* Set *name to the new absolute name of the current directory, or of
 * the existing file path with links resolved; the caller frees it. */
long os_current_directory(char **name);
long os_set_current_directory(const char *path);
long os_truename(const char *path, char **name);

/* Time, in seconds since 1970, in microseconds since 1970, in microseconds
 * from an arbitrary start that never decreases, and in microseconds of
 * processor time. */
int64_t os_unix_time(void);
int64_t os_unix_time_microseconds(void);
int64_t os_real_time(void);
int64_t os_run_time(void);
/* Convert microseconds to milliseconds, rounding up and clamping to
 * [0, max_ms] without overflow (for max_ms <= INT64_MAX / 1000 - 1). */
static inline int64_t os_ms_timeout(int64_t us, int64_t max_ms)
{
    if (us <= 0) {
        return 0;
    }
    if (us / 1000 >= max_ms) {
        return max_ms;
    }
    return (us + 999) / 1000;
}
/* Find how many seconds local time was behind UTC at the time, in
 * seconds since 1970, counting daylight saving time, and whether
 * daylight saving time was in effect. */
long os_time_zone(int64_t time, int64_t *seconds_west, int *dst);
/* Sleep for the microseconds, or until Ctrl-C. */
void os_sleep(int64_t microseconds);

/* Other processes. A new process's standard stream i is one of these,
 * or a descriptor, whose file it then shares; OS_STREAM_OUTPUT, for
 * stream 2, means the same as stream 1. */
enum { OS_STREAM_INHERIT = -1, OS_STREAM_PIPE = -2, OS_STREAM_NULL = -3, OS_STREAM_OUTPUT = -4 };
/* Start a process running argv, which ends with 0 and whose first
 * element names the program, looked for in PATH if search is nonzero;
 * or, if shell is nonzero, the system's shell running the command
 * argv[0]. Its environment is env, an array of NAME=VALUE strings
 * ending with 0, or this process's if env is 0. It runs in directory,
 * or the current directory if that is 0. If group is nonzero, it leads
 * a new process group. Return its id, having set each
 * streams[i] that was OS_STREAM_PIPE to the descriptor of the VM's end
 * of the pipe, and the others to -1. Only the process's three streams
 * are passed on to it. */
long os_spawn(char **argv, char **env, int shell, int search, const char *directory,
              int group, long streams[3]);
/* Return 1 and set *status if process pid, which os_spawn started, has
 * exited, waiting for it if block is nonzero, or 0 if it has not or
 * Ctrl-C came first. The status is the exit code, or 256 plus the
 * number of the signal that ended the process. */
long os_wait(long pid, int block, int64_t *status);
/* Send the signal to the process; on Windows, any signal ends it with
 * exit code 256 plus the signal. */
long os_kill(long pid, int sig);

/* Sockets, which are descriptors. An address is the 4 bytes of an IPv4
 * address or the 16 of an IPv6 one, in network order, and a port. On
 * Windows these need Winsock started, which the VM leaves to the socket
 * module (src/sockets/sockets.lisp): most programs use no sockets. */
struct os_address {
    unsigned char bytes[16];
    size_t length;
    int port;
};
long os_socket(int ipv6, int datagram);
long os_bind(long fd, const struct os_address *a);
long os_listen(long fd, int backlog);
/* Connect fd to a, waiting at most microseconds unless negative; when a is
 * 0, resume waiting for an already-initiated connect to finish. */
long os_connect_timeout(long fd, const struct os_address *a, int64_t microseconds);
long os_accept_nonblocking(long fd);
/* The address of the socket, or of its peer. */
long os_socket_address(long fd, int peer, struct os_address *a);
/* Send a datagram to to, or on a connected socket if to is 0. */
long os_send_to(long fd, const void *buf, size_t bytes, const struct os_address *to);
long os_receive_from(long fd, void *buf, size_t bytes, struct os_address *from);
/* Set *list to a new array of the *count addresses of the host, or
 * return a negative error code; the caller frees *list. */
long os_lookup(const char *host, struct os_address **list, size_t *count);
/* Set *name to a new host name for address a; the caller frees it. */
long os_reverse_lookup(const struct os_address *a, char **name);
/* Wait until one of the n descriptors can be read without blocking, or
 * for the microseconds unless they are negative, and set ready[i] for
 * each that can; return how many can. */
long os_poll(const long *fds, size_t n, int64_t microseconds, unsigned char *ready);
/* Set or get a SOCKET- option of layout.lisp. */
long os_socket_option(long fd, int option, int64_t value);
long os_get_socket_option(long fd, int option, int64_t *value);
/* Stop receiving (how 0), sending (1), or both (2). */
long os_shutdown(long fd, int how);
/* Store in *native the operating system's own descriptor of the socket fd:
 * fd itself on POSIX, the SOCKET on Windows. Return 0, or a negative error
 * code if fd is not an open socket. */
long os_socket_descriptor(long fd, uintptr_t *native);
/* Forget the socket fd, whose own descriptor is native, without closing it,
 * as os_close forgets a descriptor that it closes: fd is then free, and the
 * caller owns native. Return 0, or a negative error code, having changed
 * nothing, if fd is not an open socket with that descriptor. */
long os_socket_detach(long fd, uintptr_t native);
/* Classify a negative OS error code into a MISER_SOCKET_ERROR_* kind. */
int os_socket_error_kind(long code);
/* Descriptor kinds for interruptible reads. */
enum { OS_FD_OTHER = 0, OS_FD_SOCKET = 1, OS_FD_PIPE = 2 };
/* Classify fd as a socket, pipe/FIFO, or other descriptor. */
int os_fd_kind(long fd);
/* Return a monotonic generation number for fd, bumped on open/close/reuse. */
uint64_t os_fd_generation(long fd);
/* Negative OS error codes for socket timeout, interrupted wait, and bad fd. */
long os_timeout_error(void);
long os_interrupted_error(void);
long os_bad_fd_error(void);
/* Read from socket fd without blocking if its descriptor generation still
 * equals gen. Set *would_block to 1 and return 0 if no data is available;
 * otherwise set *would_block to 0 and return bytes read (0 on EOF) or a
 * negative OS error code (bad-fd if gen changed). */
long os_socket_read_nonblocking(long fd, uint64_t gen, void *buf, size_t bytes, int *would_block);
/* Read from pipe/FIFO fd without blocking if its descriptor generation still
 * equals gen. Set *would_block to 1 and return 0 if no data is available;
 * otherwise set *would_block to 0 and return bytes read (0 on EOF) or a
 * negative OS error code (bad-fd if gen changed). */
long os_pipe_read_nonblocking(long fd, uint64_t gen, void *buf, size_t bytes, int *would_block);

/* Threads, and the mutexes and condition variables that coordinate
 * them, as handles the functions that make them allocate. */
/* Start a thread running run(arg); return 0 and set *thread to a
 * handle that os_thread_join frees, or return a code. */
long os_thread_start(void (*run)(void *), void *arg, void **thread);
void os_thread_join(void *thread);
void os_thread_yield(void);
/* Have the current thread call run(arg) when it ends, unless the whole
 * process does; return 0 or a code. All calls pass the same function. */
long os_thread_at_exit(void (*run)(void *), void *arg);
/* A new mutex or condition variable, or 0 if memory runs out. */
void *os_mutex_new(void);
void os_mutex_free(void *mutex);
void os_mutex_lock(void *mutex);
void os_mutex_unlock(void *mutex);
void *os_cond_new(void);
void os_cond_free(void *cond);
/* Wait on cond, unlocking mutex, which the caller holds, until another
 * thread broadcasts, or perhaps for no reason, or for the microseconds
 * unless they are negative; return 1 if the time ran out, else 0. */
int os_cond_wait(void *cond, void *mutex, int64_t microseconds);
/* As above for a short positive timeout, with a high-resolution timer.
 * Return a negative OS error code on failure. Broadcast with mutex held. */
long os_cond_wait_precise(void *cond, void *mutex, int64_t microseconds);
void os_cond_broadcast(void *cond);

/* Shared libraries. Open the library at path, or the program itself if
 * path is 0, and return its handle; or return 0 and set *why to a new
 * description of the failure, or to 0 if memory ran out. */
void *os_library_open(const char *path, char **why);
/* The address of the symbol of the library, or 0. */
void *os_library_symbol(void *library, const char *name);
/* Close the library; return 0, or -1 if it cannot be closed. */
int os_library_close(void *library);
/* True if this build can load shared libraries dynamically. */
int os_library_supported(void);
/* Read or set the current thread's OS error code (errno / GetLastError). */
int64_t os_last_error(void);
void os_set_last_error(int64_t code);

/* The process. */
/* Prepare the process, before anything else here is used. */
void os_init(void);
/* Record main's arguments, which on Windows are taken from the UTF-16
 * command line instead, and return them as UTF-8. */
char **os_arguments(int *argc, char **argv);
/* Set *path to the new absolute name of the running program's file. */
long os_executable_path(char **path);
/* The value of the environment variable as new UTF-8, or 0. */
char *os_getenv(const char *name);
/* Set the environment variable to value, or remove it if value is 0. */
long os_setenv(const char *name, const char *value);
/* Set *list to a new array of *count NAME=VALUE environment strings; the
 * caller frees them all with os_free_strings. */
long os_environ(char ***list, size_t *count);
/* The id of this process. */
long os_process_id(void);
/* Fill bytes of buf with cryptographically strong random bytes from the
 * operating system; return 0 on success, or a negative error code. */
long os_random_bytes(void *buf, size_t bytes);
/* The operating system, architecture, and host name, such as "linux",
 * "x86-64", and the host's name. */
void os_machine(char *os, char *arch, char *host, size_t size);
/* Call handler, from a signal handler or another thread, when the user
 * presses Ctrl-C; a read from a terminal then returns the code for an
 * interrupted call. */
void os_catch_interrupts(void (*handler)(void));
_Noreturn void os_exit(int code);

/* Terminal control and raw byte input. */
enum {
    OS_TERM_DATA = 0,
    OS_TERM_EOF = 1,
    OS_TERM_TIMEOUT = 2,
    OS_TERM_RESIZE = 3
};
long os_term_enable_raw(void);
long os_term_disable_raw(void);
long os_term_size(int *rows, int *cols);
long os_term_read(void *buf, size_t bytes, int64_t microseconds, int *event);

#endif
