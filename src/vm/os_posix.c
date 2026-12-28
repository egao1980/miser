/* os_posix.c -- The OS interface for Linux, macOS, and the BSDs.
 *
 * On Windows this file compiles to a single placeholder declaration,
 * because ISO C forbids an empty translation unit. That lets every
 * platform build the same list of files.
 */

#ifndef _WIN32

/* Make POSIX and BSD declarations such as MAP_ANON and madvise
 * visible under -std=c11, before any header is included. glibc before
 * 2.19, which releases are built against, knows _DEFAULT_SOURCE by its
 * parts: POSIX.1-2008 and _BSD_SOURCE. */
/* Make GNU accept4 visible and keep file offsets and times wide on Linux. */
#ifdef __linux__
#define _GNU_SOURCE
#define _FILE_OFFSET_BITS 64
#define _TIME_BITS 64
#endif
#define _DEFAULT_SOURCE
#ifdef __linux__
#define _POSIX_C_SOURCE 200809L
#define _BSD_SOURCE
#endif

#include <ctype.h>
#include <dirent.h>
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <arpa/inet.h>
#include <poll.h>
#include <pthread.h>
#include <sched.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <sys/stat.h>
#ifdef __linux__
#include <sys/syscall.h>
#endif
#include <sys/time.h>
#include <sys/utsname.h>
#include <sys/wait.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>
#ifdef __APPLE__
#include <crt_externs.h>
#include <sys/attr.h>
#endif

#include "layout.h"
#include "os.h"
#include "os_socket.h"

#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif

#ifndef MAP_ANON
#define MAP_ANON MAP_ANONYMOUS
#endif

size_t os_page_size(void)
{
    static size_t size;

    if (!size) {
        size = (size_t)sysconf(_SC_PAGESIZE);
    }
    return size;
}

static void *reserve_pages(void *at, size_t bytes, int flags)
{
    void *p = mmap(at, bytes, PROT_NONE, MAP_PRIVATE | MAP_ANON | flags, -1, 0);

#ifdef MADV_NOHUGEPAGE
    /* A transparent huge page would make 2 MB resident for one touched
     * page. */
    if (p != MAP_FAILED) {
        madvise(p, bytes, MADV_NOHUGEPAGE);
    }
#endif
    return p;
}

void *os_reserve(size_t bytes, size_t align)
{
    size_t extra = align > os_page_size() ? align : 0;
    char *p;
    size_t head;

    if (bytes > SIZE_MAX - extra) {
        return 0;
    }
    p = reserve_pages(0, bytes + extra, 0);
    if (p == MAP_FAILED) {
        return 0;
    }
    if (!extra) {
        return p;
    }
    head = (align - (uintptr_t)p % align) % align;
    if (head) {
        munmap(p, head);
    }
    munmap(p + head + bytes, extra - head);
    return p + head;
}

int os_commit(void *p, size_t bytes)
{
    return mprotect(p, bytes, PROT_READ | PROT_WRITE);
}

void os_decommit(void *p, size_t bytes)
{
#ifdef __EMSCRIPTEN__
    /* Linear memory cannot be remapped at a fixed address. Restore the
     * zeroes that a later commit would see, keeping the reservation. */
    memset(p, 0, bytes);
#else
#ifdef __linux__
    /* Discard private anonymous pages without replacing the mapping:
     * mprotect preserves its huge-page advice, MAP_FIXED does not. */
    if (mprotect(p, bytes, PROT_NONE) == 0 && madvise(p, bytes, MADV_DONTNEED) == 0) {
        return;
    }
#endif
    /* On macOS MADV_DONTNEED does not free the pages at once. */
    if (reserve_pages(p, bytes, MAP_FIXED) == MAP_FAILED) {
        perror("miser: cannot decommit pages");
        abort();
    }
#endif
}

void os_release(void *p, size_t bytes)
{
    munmap(p, bytes);
}

/* Errors. */

static long fail(void)
{
    return -(long)errno;
}

int os_error_kind(long code)
{
    switch (-code) {
    case ENOENT:
    case ENOTDIR:
        return OS_ERROR_MISSING;
    case EEXIST:
        return OS_ERROR_EXISTS;
    case EINTR:
        return OS_ERROR_INTERRUPTED;
    default:
        return OS_ERROR_OTHER;
    }
}

long os_invalid(void)
{
    return -EINVAL;
}

long os_no_memory(void)
{
    return -ENOMEM;
}

/* Synthetic negative error codes for getaddrinfo/getnameinfo failures
 * that are not POSIX errno values. */
enum {
    DNS_HOST_NOT_FOUND = 1000001,
    DNS_TRY_AGAIN = 1000002,
    DNS_NO_RECOVERY = 1000003
};

static long dns_fail(int e)
{
#ifdef EAI_NODATA
    if (e == EAI_NODATA) {
        return -(long)DNS_HOST_NOT_FOUND;
    }
#endif
    switch (e) {
    case EAI_NONAME:
        return -(long)DNS_HOST_NOT_FOUND;
    case EAI_AGAIN:
        return -(long)DNS_TRY_AGAIN;
    case EAI_FAIL:
        return -(long)DNS_NO_RECOVERY;
    case EAI_MEMORY:
        return -ENOMEM;
    case EAI_SYSTEM:
        return fail();
    default:
        return -EINVAL;
    }
}

void os_error_message(long code, char *buf, size_t size)
{
    /* strerror may use a static buffer. */
    static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;

    if (-code == DNS_HOST_NOT_FOUND) {
        snprintf(buf, size, "Host not found");
        return;
    }
    if (-code == DNS_TRY_AGAIN) {
        snprintf(buf, size, "Temporary failure in name resolution");
        return;
    }
    if (-code == DNS_NO_RECOVERY) {
        snprintf(buf, size, "Non-recoverable failure in name resolution");
        return;
    }
    pthread_mutex_lock(&lock);
    snprintf(buf, size, "%s", strerror((int)-code));
    pthread_mutex_unlock(&lock);
}

int os_socket_error_kind(long code)
{
    switch (-code) {
    case EINTR:
        return MISER_SOCKET_ERROR_INTERRUPTED;
    case EBADF:
    case ENOTSOCK:
        return MISER_SOCKET_ERROR_BAD_FILE_DESCRIPTOR;
    case EPERM:
    case EACCES:
        return MISER_SOCKET_ERROR_OPERATION_NOT_PERMITTED;
    case EINVAL:
        return MISER_SOCKET_ERROR_INVALID_ARGUMENT;
    case ENOMEM:
        return MISER_SOCKET_ERROR_OUT_OF_MEMORY;
    case ENOBUFS:
        return MISER_SOCKET_ERROR_NO_BUFFERS;
    case EPROTONOSUPPORT:
    case EPROTOTYPE:
    case ENOPROTOOPT:
        return MISER_SOCKET_ERROR_PROTOCOL_NOT_SUPPORTED;
    case EAFNOSUPPORT:
#ifdef ESOCKTNOSUPPORT
    case ESOCKTNOSUPPORT:
#endif
        return MISER_SOCKET_ERROR_SOCKET_TYPE_NOT_SUPPORTED;
    case EOPNOTSUPP:
#if defined(ENOTSUP) && ENOTSUP != EOPNOTSUPP
    case ENOTSUP:
#endif
        return MISER_SOCKET_ERROR_OPERATION_NOT_SUPPORTED;
    case EADDRINUSE:
        return MISER_SOCKET_ERROR_ADDRESS_IN_USE;
    case EADDRNOTAVAIL:
        return MISER_SOCKET_ERROR_ADDRESS_NOT_AVAILABLE;
    case ENETDOWN:
        return MISER_SOCKET_ERROR_NETWORK_DOWN;
    case ENETUNREACH:
        return MISER_SOCKET_ERROR_NETWORK_UNREACHABLE;
    case ENETRESET:
        return MISER_SOCKET_ERROR_NETWORK_RESET;
    case ECONNABORTED:
    case EPIPE:
        return MISER_SOCKET_ERROR_CONNECTION_ABORTED;
    case ECONNRESET:
        return MISER_SOCKET_ERROR_CONNECTION_RESET;
#ifdef ESHUTDOWN
    case ESHUTDOWN:
        return MISER_SOCKET_ERROR_ALREADY_SHUTDOWN;
#endif
    case ETIMEDOUT:
        return MISER_SOCKET_ERROR_TIMEOUT;
    case EAGAIN:
#if defined(EWOULDBLOCK) && EWOULDBLOCK != EAGAIN
    case EWOULDBLOCK:
#endif
        return MISER_SOCKET_ERROR_WOULD_BLOCK;
    case ECONNREFUSED:
        return MISER_SOCKET_ERROR_CONNECTION_REFUSED;
#ifdef EHOSTDOWN
    case EHOSTDOWN:
        return MISER_SOCKET_ERROR_HOST_DOWN;
#endif
    case EHOSTUNREACH:
        return MISER_SOCKET_ERROR_HOST_UNREACHABLE;
    case ENOTCONN:
        return MISER_SOCKET_ERROR_NOT_CONNECTED;
    case EINPROGRESS:
    case EALREADY:
        return MISER_SOCKET_ERROR_IN_PROGRESS;
    case DNS_HOST_NOT_FOUND:
        return MISER_SOCKET_ERROR_HOST_NOT_FOUND;
    case DNS_TRY_AGAIN:
        return MISER_SOCKET_ERROR_TRY_AGAIN;
    case DNS_NO_RECOVERY:
        return MISER_SOCKET_ERROR_NO_RECOVERY;
    default:
        return MISER_SOCKET_ERROR_OTHER;
    }
}

/* Descriptors. */

/* Cache descriptor kinds (0 = unknown, 1 = other, 2 = socket, 3 = pipe) so
 * regular file reads pay no extra syscall while inherited sockets and pipes
 * below 4096 are still classified lazily via fstat(). */
#define FD_KIND_CACHE_SIZE 4096
enum { FD_CACHE_UNKNOWN = 0, FD_CACHE_OTHER = 1, FD_CACHE_SOCKET = 2, FD_CACHE_PIPE = 3 };
static atomic_uchar fd_kind_cache[FD_KIND_CACHE_SIZE];

/* Two-level lock-free descriptor generation table covering up to 1,048,576
 * descriptors (page 0 static; higher pages allocated lazily on demand). */
#define FD_GEN_PAGE_SHIFT 10
#define FD_GEN_PAGE_SIZE (1u << FD_GEN_PAGE_SHIFT)
#define FD_GEN_PAGES 1024u
#define FD_GEN_MAX (FD_GEN_PAGES * FD_GEN_PAGE_SIZE)
static atomic_uint_least64_t fd_gen_page0[FD_GEN_PAGE_SIZE];
static _Atomic(atomic_uint_least64_t *) fd_gen_pages[FD_GEN_PAGES];
static pthread_mutex_t fd_gen_lock = PTHREAD_MUTEX_INITIALIZER;

static pthread_once_t fd_read_locks_once = PTHREAD_ONCE_INIT;
static pthread_mutex_t fd_read_locks[64];

static void init_fd_read_locks(void)
{
    size_t i;

    for (i = 0; i < 64; i++) {
        pthread_mutex_init(&fd_read_locks[i], 0);
    }
}

static atomic_uint_least64_t *fd_gen_slot(long fd, int allocate)
{
    size_t page_idx, offset;
    atomic_uint_least64_t *page;

    if (fd < 0 || (uint64_t)fd >= FD_GEN_MAX) {
        return 0;
    }
    page_idx = (size_t)fd >> FD_GEN_PAGE_SHIFT;
    offset = (size_t)fd & (FD_GEN_PAGE_SIZE - 1u);
    if (page_idx == 0) {
        return &fd_gen_page0[offset];
    }
    page = atomic_load_explicit(&fd_gen_pages[page_idx], memory_order_acquire);
    if (!page && allocate) {
        pthread_mutex_lock(&fd_gen_lock);
        page = atomic_load_explicit(&fd_gen_pages[page_idx], memory_order_relaxed);
        if (!page) {
            page = calloc(FD_GEN_PAGE_SIZE, sizeof *page);
            if (page) {
                atomic_store_explicit(&fd_gen_pages[page_idx], page, memory_order_release);
            }
        }
        pthread_mutex_unlock(&fd_gen_lock);
    }
    return page ? &page[offset] : 0;
}

static void note_fd_kind(long fd, unsigned char kind)
{
    if (fd >= 0 && fd < FD_KIND_CACHE_SIZE) {
        atomic_store_explicit(&fd_kind_cache[fd], kind, memory_order_relaxed);
    }
}

static void bump_fd_generation(long fd)
{
    atomic_uint_least64_t *slot = fd_gen_slot(fd, 1);

    if (slot) {
        atomic_fetch_add_explicit(slot, 1, memory_order_acq_rel);
    }
}

uint64_t os_fd_generation(long fd)
{
    atomic_uint_least64_t *slot;

    if (fd < 0 || (uint64_t)fd >= FD_GEN_MAX) {
        return 0;
    }
    slot = fd_gen_slot(fd, 0);
    return slot ? (uint64_t)atomic_load_explicit(slot, memory_order_acquire) + 1u : 1u;
}

/* The kind of fd, or -1 if fd is not open. */
static int probe_fd_kind(long fd)
{
    struct stat st;

    if (fstat((int)fd, &st) != 0) {
        return -1;
    }
    if (S_ISSOCK(st.st_mode)) {
        return OS_FD_SOCKET;
    }
    if (S_ISFIFO(st.st_mode)) {
        return OS_FD_PIPE;
    }
    return OS_FD_OTHER;
}

int os_fd_kind(long fd)
{
    if (fd < 0) {
        return OS_FD_OTHER;
    }
    if (fd < FD_KIND_CACHE_SIZE) {
        unsigned char cached = atomic_load_explicit(&fd_kind_cache[fd], memory_order_relaxed);

        if (cached != FD_CACHE_UNKNOWN) {
            return (int)(cached - 1);
        }
    }
    {
        int kind = probe_fd_kind(fd);

        /* A descriptor that is not open has no kind to remember: whatever
         * opens that number next, the VM or foreign code, decides it. */
        if (kind < 0) {
            return OS_FD_OTHER;
        }
        if (fd < FD_KIND_CACHE_SIZE) {
            atomic_store_explicit(&fd_kind_cache[fd], (unsigned char)(kind + 1),
                                  memory_order_relaxed);
        }
        return kind;
    }
}

long os_timeout_error(void)
{
    return -ETIMEDOUT;
}

long os_interrupted_error(void)
{
    return -EINTR;
}

long os_bad_fd_error(void)
{
    return -EBADF;
}

long os_socket_read_nonblocking(long fd, uint64_t gen, void *buf, size_t bytes, int *would_block)
{
    ssize_t n;
    int saved_errno = 0;
    pthread_mutex_t *lock;

    *would_block = 0;
    if (fd < 0) {
        return -EBADF;
    }
    pthread_once(&fd_read_locks_once, init_fd_read_locks);
    lock = &fd_read_locks[(unsigned)fd & 63u];
    pthread_mutex_lock(lock);
    if (os_fd_generation(fd) != gen) {
        pthread_mutex_unlock(lock);
        return -EBADF;
    }
    n = recv((int)fd, buf, bytes, MSG_DONTWAIT);
    saved_errno = errno;
    pthread_mutex_unlock(lock);
    if (n < 0) {
        if (saved_errno == EAGAIN
#if defined(EWOULDBLOCK) && EWOULDBLOCK != EAGAIN
            || saved_errno == EWOULDBLOCK
#endif
        ) {
            *would_block = 1;
            return 0;
        }
        if (saved_errno == ENOTSOCK) {
            note_fd_kind(fd, FD_CACHE_UNKNOWN);
        }
        errno = saved_errno;
        return fail();
    }
    return (long)n;
}

long os_pipe_read_nonblocking(long fd, uint64_t gen, void *buf, size_t bytes, int *would_block)
{
    struct pollfd pfd;
    int flags, changed = 0, saved_errno = 0, r;
    ssize_t n;
    pthread_mutex_t *lock;

    *would_block = 0;
    if (fd < 0) {
        return -EBADF;
    }
    pthread_once(&fd_read_locks_once, init_fd_read_locks);
    lock = &fd_read_locks[(unsigned)fd & 63u];
    pthread_mutex_lock(lock);
    if (os_fd_generation(fd) != gen) {
        pthread_mutex_unlock(lock);
        return -EBADF;
    }
    pfd.fd = (int)fd;
    pfd.events = POLLIN;
    pfd.revents = 0;
    r = poll(&pfd, 1, 0);
    if (r < 0) {
        saved_errno = errno;
        pthread_mutex_unlock(lock);
        errno = saved_errno;
        return fail();
    }
    if (r == 0) {
        pthread_mutex_unlock(lock);
        *would_block = 1;
        return 0;
    }
    if (pfd.revents & POLLNVAL) {
        pthread_mutex_unlock(lock);
        return -EBADF;
    }
    flags = fcntl((int)fd, F_GETFL, 0);
    if (flags >= 0 && !(flags & O_NONBLOCK)) {
        if (fcntl((int)fd, F_SETFL, flags | O_NONBLOCK) == 0) {
            changed = 1;
        }
    }
    n = read((int)fd, buf, bytes);
    saved_errno = errno;
    if (changed) {
        fcntl((int)fd, F_SETFL, flags);
    }
    pthread_mutex_unlock(lock);
    if (n < 0) {
        if (saved_errno == EAGAIN
#if defined(EWOULDBLOCK) && EWOULDBLOCK != EAGAIN
            || saved_errno == EWOULDBLOCK
#endif
        ) {
            *would_block = 1;
            return 0;
        }
        errno = saved_errno;
        return fail();
    }
    return (long)n;
}

long os_open(const char *path, unsigned flags)
{
    int mode = flags & MISER_OPEN_OUTPUT ? (flags & MISER_OPEN_INPUT ? O_RDWR : O_WRONLY)
                                         : O_RDONLY;
    int fd;

    mode |= O_CLOEXEC;
    mode |= flags & MISER_OPEN_CREATE ? O_CREAT : 0;
    mode |= flags & MISER_OPEN_TRUNCATE ? O_TRUNC : 0;
    mode |= flags & MISER_OPEN_APPEND ? O_APPEND : 0;
    /* O_EXCL without O_CREAT is undefined. */
    mode |= (flags & MISER_OPEN_CREATE) && (flags & MISER_OPEN_EXCLUSIVE) ? O_EXCL : 0;
    do {
        fd = open(path, mode, 0666);
    } while (fd < 0 && errno == EINTR);
    if (fd >= 0 && (flags & MISER_OPEN_APPEND)) {
        lseek(fd, 0, SEEK_END);
    }
    if (fd >= 0) {
        bump_fd_generation(fd);
        note_fd_kind(fd, FD_CACHE_UNKNOWN);
    }
    return fd < 0 ? fail() : fd;
}

/* Put the null device on descriptor fd, which processes this one
 * starts inherit. */
static long make_null(int fd)
{
    int null = open("/dev/null", O_RDWR);
    long code = null < 0 ? fail() : null == fd || dup2(null, fd) >= 0 ? 0 : fail();

    if (null >= 0 && null != fd) {
        close(null);
    }
    return code;
}

/* Retire fd, which is about to be closed or handed on: advance its
 * generation and forget its kind, so that a read in progress stops and a
 * descriptor that later gets the same number is not taken for this one.
 * The caller holds fd's read lock. */
static void retire_fd(long fd)
{
    bump_fd_generation(fd);
    note_fd_kind(fd, FD_CACHE_UNKNOWN);
}

long os_socket_descriptor(long fd, uintptr_t *native)
{
    if (os_fd_kind(fd) != OS_FD_SOCKET) {
        return -ENOTSOCK;
    }
    *native = (uintptr_t)fd;
    return 0;
}

long os_socket_detach(long fd, uintptr_t native)
{
    if (fd < 0 || (uintptr_t)fd != native || os_fd_kind(fd) != OS_FD_SOCKET) {
        return -ENOTSOCK;
    }
    pthread_once(&fd_read_locks_once, init_fd_read_locks);
    pthread_mutex_lock(&fd_read_locks[(unsigned)fd & 63u]);
    retire_fd(fd);
    pthread_mutex_unlock(&fd_read_locks[(unsigned)fd & 63u]);
    return 0;
}

long os_close(long fd)
{
    long code;

    if (fd < 0) {
        return -EBADF;
    }
    pthread_once(&fd_read_locks_once, init_fd_read_locks);
    pthread_mutex_lock(&fd_read_locks[(unsigned)fd & 63u]);
    retire_fd(fd);
    /* Descriptors 0 to 2 stay open, on the null device, so that a file
     * opened later is not taken for standard input or output. */
    if (fd <= 2) {
        code = make_null((int)fd);
    } else {
        code = close((int)fd) == 0 ? 0 : fail();
    }
    pthread_mutex_unlock(&fd_read_locks[(unsigned)fd & 63u]);
    return code;
}

long os_read(long fd, void *buf, size_t bytes)
{
    ssize_t n = read((int)fd, buf, bytes);

    return n < 0 ? fail() : (long)n;
}

long os_write(long fd, const void *buf, size_t bytes)
{
    const char *at = buf;
    size_t done = 0;

    while (done < bytes) {
        ssize_t n = write((int)fd, at + done, bytes - done);

        if (n < 0) {
            return done > 0 ? (long)done : fail();
        }
        done += (size_t)n;
    }
    return (long)done;
}

int64_t os_seek(long fd, int64_t offset, int whence)
{
    off_t at = lseek((int)fd, (off_t)offset,
                     whence == 0 ? SEEK_SET : whence == 1 ? SEEK_CUR : SEEK_END);

    return at < 0 ? fail() : (int64_t)at;
}

int64_t os_file_size(long fd)
{
    struct stat s;

    return fstat((int)fd, &s) == 0 ? (int64_t)s.st_size : fail();
}

int os_terminal(long fd)
{
    return isatty((int)fd);
}

int os_read_file(long fd, uint64_t offset, void *buf, size_t bytes)
{
    char *at = buf;

    while (bytes > 0) {
        ssize_t n = pread((int)fd, at, bytes, (off_t)offset);

        if (n < 0 && errno == EINTR) {
            continue;
        }
        if (n <= 0) {
            return -1;
        }
        at += n;
        offset += (uint64_t)n;
        bytes -= (size_t)n;
    }
    return 0;
}

void *os_map_file(long fd, uint64_t offset, size_t bytes, void *want)
{
#ifdef __EMSCRIPTEN__
    want = NULL; /* Emscripten rejects address hints. The loader can relocate. */
#endif
    void *p = mmap(want, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE, (int)fd, (off_t)offset);

    return p == MAP_FAILED ? 0 : p;
}

void os_unmap_file(void *p, size_t bytes)
{
    munmap(p, bytes);
}

int os_mapping_needs_fd(long fd)
{
    (void)fd;
    return 0;
}

size_t os_map_alignment(void)
{
    return os_page_size();
}

/* Files by name. */

long os_stat(const char *path, struct os_stat *st)
{
    struct stat s;

    if (stat(path, &s) != 0) {
        return fail();
    }
    st->kind = S_ISREG(s.st_mode) ? 0 : S_ISDIR(s.st_mode) ? 1 : 2;
    st->size = (int64_t)s.st_size;
    st->modified = (int64_t)s.st_mtime;
    return 0;
}

long os_delete_file(const char *path)
{
    return unlink(path) == 0 ? 0 : fail();
}

long os_make_executable(const char *path)
{
    struct stat st;

    if (stat(path, &st) != 0) {
        return fail();
    }
    return chmod(path, (mode_t)((st.st_mode & 07777) | (st.st_mode & 0444) >> 2)) == 0 ? 0 : fail();
}

long os_rename_file(const char *from, const char *to)
{
    return rename(from, to) == 0 ? 0 : fail();
}

long os_replace_file(const char *from, const char *to)
{
    struct stat fs, ls, s;
    int fd = -1, modified = 0;

    if (lstat(from, &fs) != 0) {
        return fail();
    }
    if (S_ISLNK(fs.st_mode)) {
        return -ELOOP;
    }
    if (!S_ISREG(fs.st_mode)) {
        return -EINVAL;
    }
    if (lstat(to, &ls) == 0 && S_ISDIR(ls.st_mode)) {
        return -EISDIR;
    }
    if (stat(to, &s) == 0) {
        mode_t target_mode = s.st_mode;

        if (S_ISDIR(s.st_mode)) {
            return -EISDIR;
        }
        fd = open(from, O_RDONLY | O_NOFOLLOW | O_CLOEXEC);
        if (fd < 0) {
            return fail();
        }
        if (fstat(fd, &fs) != 0) {
            long code = fail();

            close(fd);
            return code;
        }
        if (!S_ISREG(fs.st_mode)) {
            close(fd);
            return -EINVAL;
        }
        /* Without the owner of the file replaced, the new file does not
         * take its set-user-ID and set-group-ID bits. */
        if (fchown(fd, s.st_uid, s.st_gid) != 0) {
            target_mode &= ~(mode_t)(S_ISUID | S_ISGID);
        }
        if (fchmod(fd, target_mode & 07777) != 0) {
            long code = fail();

            if (fchown(fd, fs.st_uid, fs.st_gid) != 0) {
            }
            close(fd);
            return code;
        }
        modified = 1;
    }
    if (rename(from, to) != 0) {
        long code = fail();

        if (modified && fd >= 0) {
            if (fchown(fd, fs.st_uid, fs.st_gid) != 0) {
            }
            if (fchmod(fd, fs.st_mode & 07777) != 0) {
            }
        }
        if (fd >= 0) {
            close(fd);
        }
        return code;
    }
    if (fd >= 0) {
        close(fd);
    }
    return 0;
}

static atomic_uint_least64_t install_claim_seq;

long os_install_file(const char *from, const char *to)
{
    struct stat before;
    char *claim;
    size_t flen;

    if (lstat(from, &before) != 0) {
        return fail();
    }
    if (S_ISLNK(before.st_mode)) {
        return -ELOOP;
    }
    if (!S_ISREG(before.st_mode)) {
        return -EINVAL;
    }
#if defined(__linux__) && defined(SYS_renameat2)
    /* RENAME_NOREPLACE (1) atomically renames FROM to TO iff TO does not exist. */
    if (syscall(SYS_renameat2, AT_FDCWD, from, AT_FDCWD, to, 1u) == 0) {
        return 0;
    }
    if (errno != ENOSYS && errno != EINVAL
#ifdef EOPNOTSUPP
        && errno != EOPNOTSUPP
#endif
    ) {
        return fail();
    }
#elif defined(__APPLE__) && defined(RENAME_EXCL)
    if (renamex_np(from, to, RENAME_EXCL) == 0) {
        return 0;
    }
    if (errno != ENOSYS && errno != ENOTSUP) {
        return fail();
    }
#endif
    /* Filesystem lacks RENAME_NOREPLACE/RENAME_EXCL (e.g., 9p/FUSE/NFSv3):
     * atomically claim FROM under a private unique name first so concurrent
     * installers cannot both link FROM and a newly created FROM is never unlinked. */
    flen = strlen(from);
    claim = malloc(flen + 64);
    if (!claim) {
        return -ENOMEM;
    }
    {
        unsigned long long seq =
            (unsigned long long)atomic_fetch_add_explicit(&install_claim_seq, 1, memory_order_relaxed) + 1u;

        snprintf(claim, flen + 64, "%s.miser-inst.%lu.%llu", from, (unsigned long)getpid(), seq);
    }
    if (rename(from, claim) != 0) {
        long code = fail();

        free(claim);
        return code;
    }
    if (link(claim, to) != 0) {
        long code = fail();

        /* Restore FROM without clobbering any file concurrently created at FROM. */
        if (link(claim, from) == 0) {
            unlink(claim);
        } else if (errno != EEXIST) {
            rename(claim, from);
        }
        free(claim);
        return code;
    }
    unlink(claim);
    free(claim);
    return 0;
}

long os_make_directory(const char *path)
{
    return mkdir(path, 0777) == 0 ? 0 : fail();
}

long os_delete_directory(const char *path)
{
    return rmdir(path) == 0 ? 0 : fail();
}

static long delete_entry(int parent, const char *name);

/* Delete everything in the directory open as fd, which this closes,
 * without following links. The names are read first, since a directory
 * changed while it is read may not list every name. */
static long empty_directory(int fd)
{
    DIR *d = fdopendir(fd);
    char **names = 0;
    size_t n = 0, capacity = 0, i;
    struct dirent *e;
    long code = 0;

    if (!d) {
        code = fail();
        close(fd);
        return code;
    }
    for (errno = 0; (e = readdir(d)) != 0; errno = 0) {
        if (strcmp(e->d_name, ".") != 0 && strcmp(e->d_name, "..") != 0 &&
            os_add_string(&names, &n, &capacity, strdup(e->d_name)) != 0) {
            code = -ENOMEM;
            break;
        }
    }
    if (!code && errno) {
        code = fail();
    }
    for (i = 0; i < n && !code; i++) {
        code = delete_entry(dirfd(d), names[i]);
    }
    os_free_strings(names, n);
    closedir(d);
    return code;
}

/* Delete the entry name of the directory open as parent: a directory
 * with everything in it, or anything else, links included, by itself. */
static long delete_entry(int parent, const char *name)
{
    struct stat s;
    long code;
    int fd;

    if (fstatat(parent, name, &s, AT_SYMLINK_NOFOLLOW) != 0) {
        return fail();
    }
    if (!S_ISDIR(s.st_mode)) {
        return unlinkat(parent, name, 0) == 0 ? 0 : fail();
    }
    fd = openat(parent, name, O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
    if (fd < 0) {
        return fail();
    }
    code = empty_directory(fd);
    return code ? code : unlinkat(parent, name, AT_REMOVEDIR) == 0 ? 0 : fail();
}

long os_delete_tree(const char *path)
{
    int fd = open(path, O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
    long code;

    if (fd < 0) {
        return fail();
    }
    code = empty_directory(fd);
    return code ? code : rmdir(path) == 0 ? 0 : fail();
}

long os_list_directory(const char *path, char ***names, size_t *count)
{
    DIR *d = opendir(path);
    char **list = 0;
    size_t n = 0, capacity = 0;
    long status = 0;
    struct dirent *e;

    if (!d) {
        return fail();
    }
    for (errno = 0; (e = readdir(d)) != 0; errno = 0) {
        if (strcmp(e->d_name, ".") != 0 && strcmp(e->d_name, "..") != 0 &&
            os_add_string(&list, &n, &capacity, strdup(e->d_name)) != 0) {
            status = -ENOMEM;
            break;
        }
    }
    if (!status && errno) {
        status = fail();
    }
    closedir(d);
    if (status) {
        os_free_strings(list, n);
        return status;
    }
    *names = list;
    *count = n;
    return 0;
}

long os_current_directory(char **name)
{
    size_t size;

    for (size = 256;; size *= 2) {
        char *buf = malloc(size);
        int e;

        if (!buf) {
            return -ENOMEM;
        }
        if (getcwd(buf, size)) {
            *name = buf;
            return 0;
        }
        e = errno;
        free(buf);
        if (e != ERANGE) {
            return -(long)e;
        }
    }
}

long os_set_current_directory(const char *path)
{
    return chdir(path) == 0 ? 0 : fail();
}

#ifdef __APPLE__
/* The kernel knows the full name of a file; realpath() asks for every
 * directory in turn. A file with several links has several names, so
 * leave that one, like any failure, to realpath(). */
static char *full_name(const char *path)
{
    struct {
        uint32_t length;
        attribute_set_t returned;
        attrreference_t name;
        uint32_t links;
        char text[PATH_MAX];
    } __attribute__((aligned(4), packed)) a;
    struct attrlist wanted = {ATTR_BIT_MAP_COUNT, 0, ATTR_CMN_RETURNED_ATTRS | ATTR_CMN_FULLPATH,
                              0, 0, ATTR_FILE_LINKCOUNT, 0};

    if (getattrlist(path, &wanted, &a, sizeof a, 0) != 0 ||
        !(a.returned.commonattr & ATTR_CMN_FULLPATH) ||
        ((a.returned.fileattr & ATTR_FILE_LINKCOUNT) && a.links != 1)) {
        return 0;
    }
    return strdup((char *)&a.name + a.name.attr_dataoffset);
}
#else
static char *full_name(const char *path)
{
    (void)path;
    return 0;
}
#endif

long os_truename(const char *path, char **name)
{
    char *resolved = full_name(path);

    if (!resolved) {
        resolved = realpath(path, 0);
    }
    if (!resolved) {
        return fail();
    }
    *name = resolved;
    return 0;
}

/* Time. */

static int64_t clock_microseconds(clockid_t clock)
{
    struct timespec t;

    clock_gettime(clock, &t);
    return (int64_t)t.tv_sec * 1000000 + t.tv_nsec / 1000;
}

int64_t os_unix_time(void)
{
    return clock_microseconds(CLOCK_REALTIME) / 1000000;
}

int64_t os_unix_time_microseconds(void)
{
    return clock_microseconds(CLOCK_REALTIME);
}

int64_t os_real_time(void)
{
    return clock_microseconds(CLOCK_MONOTONIC);
}

int64_t os_run_time(void)
{
    return clock_microseconds(CLOCK_PROCESS_CPUTIME_ID);
}

size_t os_memory(void)
{
#ifdef _SC_PHYS_PAGES
    long pages = sysconf(_SC_PHYS_PAGES), size = sysconf(_SC_PAGESIZE);

    if (pages > 0 && size > 0) {
        return (size_t)pages > SIZE_MAX / (size_t)size ? SIZE_MAX : (size_t)pages * (size_t)size;
    }
#endif
    return (size_t)1 << 30;
}

long os_time_zone(int64_t time, int64_t *seconds_west, int *dst)
{
    time_t t = (time_t)time;
    struct tm local;

    if (!localtime_r(&t, &local)) {
        return fail();
    }
    *seconds_west = -(int64_t)local.tm_gmtoff;
    *dst = local.tm_isdst > 0;
    return 0;
}

void os_sleep(int64_t microseconds)
{
    struct timespec t;

    t.tv_sec = (time_t)(microseconds / 1000000);
    t.tv_nsec = (long)(microseconds % 1000000) * 1000;
    nanosleep(&t, 0);
}

/* Other processes. */

/* os_spawn holds this while it makes the pipes of a new process and
 * forks, so that no process another thread starts inherits them before
 * they are closed on exec; and the environment's functions hold it, so
 * that a new process copies a whole environment. */
static pthread_mutex_t process_lock = PTHREAD_MUTEX_INITIALIZER;

extern char **environ;

/* The process lock protects both TMPDIR and the interval before
 * FD_CLOEXEC is set on a file made by mkstemp. */
static long temporary_file(const char *directory)
{
    static const char suffix[] = "miser-XXXXXX";
    size_t n = strlen(directory);
    char *name;
    int fd;

#ifdef O_TMPFILE
    fd = open(directory, O_TMPFILE | O_EXCL | O_RDWR | O_CLOEXEC, 0600);
    if (fd >= 0) {
        return fd;
    }
#endif
    name = malloc(n + 1 + sizeof suffix);
    if (!name) {
        return -ENOMEM;
    }
    memcpy(name, directory, n);
    if (name[n - 1] != '/') {
        name[n++] = '/';
    }
    memcpy(name + n, suffix, sizeof suffix);
    fd = mkstemp(name);
    if (fd < 0 || unlink(name) < 0 || fcntl(fd, F_SETFD, FD_CLOEXEC) < 0) {
        long error = fail();

        if (fd >= 0) {
            close(fd);
        }
        free(name);
        return error;
    }
    free(name);
    return fd;
}

long os_open_temporary_file(void)
{
    const char *directory;
    long fd;

    pthread_mutex_lock(&process_lock);
    directory = getenv("TMPDIR");
    fd = temporary_file(directory && *directory ? directory : "/tmp");
    pthread_mutex_unlock(&process_lock);
    if (fd >= 0) {
        bump_fd_generation(fd);
        note_fd_kind(fd, FD_CACHE_UNKNOWN);
    }
    return fd;
}

static void close_on_exec(int fd)
{
    fcntl(fd, F_SETFD, FD_CLOEXEC);
}

/* Set *path to a new copy of the file that program names: program
 * itself if it has a slash, else the first executable regular file of
 * that name in the directories of PATH, where an empty one is the
 * current directory. The caller holds the process lock. */
static long find_program(const char *program, char **path)
{
    const char *dirs = getenv("PATH");
    size_t length = strlen(program);
    char *name;

    if (strchr(program, '/')) {
        *path = strdup(program);
        return *path ? 0 : -ENOMEM;
    }
    dirs = dirs ? dirs : "/usr/bin:/bin";
    name = malloc(strlen(dirs) + length + 3);
    if (!name) {
        return -ENOMEM;
    }
    while (*program && dirs) {
        const char *end = strchr(dirs, ':');
        size_t n = end ? (size_t)(end - dirs) : strlen(dirs);
        struct stat s;

        if (n) {
            memcpy(name, dirs, n);
        } else {
            name[0] = '.';
            n = 1;
        }
        name[n] = '/';
        memcpy(name + n + 1, program, length + 1);
        if (stat(name, &s) == 0 && S_ISREG(s.st_mode) && access(name, X_OK) == 0) {
            *path = name;
            return 0;
        }
        dirs = end ? end + 1 : 0;
    }
    free(name);
    return -ENOENT;
}

/* In a new process, which may only make calls that are safe after fork
 * until it runs the program: put the streams in place, and run file
 * with argv and env, or if the system does not know how to run it, the
 * shell with script; or write the error number to report. */
static _Noreturn void run_child(int from[3], const char *file, char **argv, char **script,
                                char **env, const char *directory, int group, int report)
{
    sigset_t none;
    int i, e;

    /* Move each stream's source above 2 first, out of the others' way. */
    for (i = 0; i < 3; i++) {
        if (from[i] >= 0 && from[i] < 3) {
            from[i] = fcntl(from[i], F_DUPFD_CLOEXEC, 3);
        }
    }
    for (i = 0; i < 3; i++) {
        if (from[i] >= 0) {
            dup2(from[i], i);
        }
    }
    /* Ignored and blocked signals stay so after exec, and a thread other
     * than the main one blocks SIGINT. */
    signal(SIGPIPE, SIG_DFL);
    sigemptyset(&none);
    sigprocmask(SIG_SETMASK, &none, 0);
    if ((!group || setpgid(0, 0) == 0) && (!directory || chdir(directory) == 0)) {
        execve(file, argv, env);
        if (errno == ENOEXEC && script) {
            execve("/bin/sh", script, env);
        }
    }
    e = errno;
    while (write(report, &e, sizeof e) < 0 && errno == EINTR) {
    }
    _exit(127);
}

long os_spawn(char **argv, char **env, int shell, int search, const char *directory,
              int group, long streams[3])
{
    char *sh[] = {"/bin/sh", "-c", 0, 0}, *file = 0, **script = 0;
    int from[3] = {-1, -1, -1}, ours[3] = {-1, -1, -1}, owned[3] = {0, 0, 0};
    int report[2] = {-1, -1}, error = 0, i;
    size_t n;
    pid_t pid = -1;

    pthread_mutex_lock(&process_lock);
    if (shell) {
        sh[2] = argv[0];
        file = strdup(sh[0]);
    } else if (search) {
        error = (int)-find_program(argv[0], &file);
    } else {
        file = strdup(argv[0]);
    }
    error = error ? error : !file ? ENOMEM : 0;
    if (!error && !shell && file[0] != '/') {
        /* The process changes to its directory before it runs the file. */
        char *cwd = 0, *full = 0;

        error = (int)-os_current_directory(&cwd);
        full = error ? 0 : malloc(strlen(cwd) + strlen(file) + 2);
        if (full) {
            size_t n = strlen(cwd);

            memcpy(full, cwd, n);
            full[n] = '/';
            memcpy(full + n + 1, file, strlen(file) + 1);
            free(file);
            file = full;
        }
        error = error ? error : full ? 0 : ENOMEM;
        free(cwd);
    }
    if (!error && !shell) {
        /* The shell runs a file that is not a program as a script. */
        for (n = 0; argv[n]; n++) {
        }
        script = malloc((n + 2) * sizeof *script);
        if (script) {
            script[0] = sh[0];
            script[1] = file;
            memcpy(script + 2, argv + 1, n * sizeof *argv);
        }
        error = script ? 0 : ENOMEM;
    }
    for (i = 0; i < 3 && !error; i++) {
        int p[2];

        if (streams[i] == OS_STREAM_PIPE) {
            if (pipe(p) != 0) {
                error = errno;
                break;
            }
            close_on_exec(p[0]);
            close_on_exec(p[1]);
            /* The process reads its input and writes the others. */
            ours[i] = i == 0 ? p[1] : p[0];
            from[i] = i == 0 ? p[0] : p[1];
            owned[i] = 1;
        } else if (streams[i] == OS_STREAM_NULL) {
            from[i] = open("/dev/null", O_RDWR | O_CLOEXEC);
            owned[i] = from[i] >= 0;
            error = from[i] < 0 ? errno : 0;
        } else if (streams[i] == OS_STREAM_OUTPUT) {
            from[i] = from[1] >= 0 ? from[1] : 1;
        } else if (streams[i] >= 0) {
            from[i] = (int)streams[i];
            error = fcntl(from[i], F_GETFD) < 0 ? errno : 0;
        }
    }
    /* The new process reports on this pipe why it could not run the
     * program; if it runs it, exec closes the pipe. */
    if (!error && pipe(report) != 0) {
        error = errno;
        report[0] = report[1] = -1;
    }
    if (!error) {
        close_on_exec(report[0]);
        close_on_exec(report[1]);
        pid = fork();
        if (pid == 0) {
            run_child(from, file, shell ? sh : argv, script, env ? env : environ, directory,
                      group, report[1]);
        }
        error = pid < 0 ? errno : 0;
    }
    pthread_mutex_unlock(&process_lock);
    if (report[1] >= 0) {
        close(report[1]);
    }
    if (pid > 0) {
        ssize_t got;
        int e;

        do {
            got = read(report[0], &e, sizeof e);
        } while (got < 0 && errno == EINTR);
        if (got == (ssize_t)sizeof e) {
            error = e;
            while (waitpid(pid, 0, 0) < 0 && errno == EINTR) {
            }
        }
    }
    if (report[0] >= 0) {
        close(report[0]);
    }
    for (i = 0; i < 3; i++) {
        if (owned[i]) {
            close(from[i]);
        }
        if (error && ours[i] >= 0) {
            close(ours[i]);
        } else if (!error && ours[i] >= 0) {
            bump_fd_generation(ours[i]);
            note_fd_kind(ours[i], FD_CACHE_PIPE);
        }
        streams[i] = error ? -1 : ours[i];
    }
    free(file);
    free(script);
    return error ? -(long)error : (long)pid;
}
long os_wait(long pid, int block, int64_t *status)
{
    int s;
    pid_t r = waitpid((pid_t)pid, &s, block ? 0 : WNOHANG);

    if (r <= 0) {
        return r == 0 || errno == EINTR ? 0 : fail();
    }
    *status = WIFSIGNALED(s) ? 256 + WTERMSIG(s) : WEXITSTATUS(s);
    return 1;
}

long os_kill(long pid, int sig)
{
    return kill((pid_t)pid, sig) == 0 ? 0 : fail();
}

/* Sockets. */

long os_socket(int ipv6, int datagram)
{
    int type = datagram ? SOCK_DGRAM : SOCK_STREAM;
    int fd;

#ifdef SOCK_CLOEXEC
    type |= SOCK_CLOEXEC;
#endif
    fd = socket(ipv6 ? AF_INET6 : AF_INET, type, 0);

    if (fd < 0) {
        return fail();
    }
    close_on_exec(fd);
    bump_fd_generation(fd);
    note_fd_kind(fd, FD_CACHE_SOCKET);
    return fd;
}

long os_bind(long fd, const struct os_address *a)
{
    union address u;
    socklen_t n = to_sockaddr(a, &u);

    return bind((int)fd, &u.sa, n) == 0 ? 0 : fail();
}

long os_listen(long fd, int backlog)
{
    return listen((int)fd, backlog) == 0 ? 0 : fail();
}

static long wait_connect(long fd, int64_t microseconds)
{
    int64_t deadline = microseconds < 0 ? 0 : os_real_time() + microseconds;

    for (;;) {
        int wait_ms;
        struct pollfd pfd;
        int r;

        if (microseconds < 0) {
            wait_ms = -1;
        } else if (microseconds == 0) {
            wait_ms = 0;
        } else {
            int64_t rem = deadline - os_real_time();

            wait_ms = rem <= 0 ? 0
                      : rem / 1000 >= INT_MAX ? INT_MAX : (int)((rem + 999) / 1000);
        }
        pfd.fd = (int)fd;
        pfd.events = POLLOUT;
        pfd.revents = 0;
        r = poll(&pfd, 1, wait_ms);
        if (r < 0) {
            return fail();
        }
        if (r > 0) {
            int so_err = 0;
            socklen_t len = sizeof so_err;

            if (getsockopt((int)fd, SOL_SOCKET, SO_ERROR, &so_err, &len) != 0) {
                return fail();
            }
            return so_err == 0 ? 0 : -(long)so_err;
        }
        if (microseconds == 0 || os_real_time() >= deadline) {
            return -ETIMEDOUT;
        }
    }
}

long os_connect_timeout(long fd, const struct os_address *a, int64_t microseconds)
{
    union address u;
    socklen_t n;
    int flags, r;
    long code;

    if (!a) {
        return wait_connect(fd, microseconds);
    }
    n = to_sockaddr(a, &u);
    if (microseconds < 0) {
        return connect((int)fd, &u.sa, n) == 0 ? 0 : fail();
    }
    flags = fcntl((int)fd, F_GETFL, 0);
    if (flags < 0) {
        return fail();
    }
    if (!(flags & O_NONBLOCK) && fcntl((int)fd, F_SETFL, flags | O_NONBLOCK) < 0) {
        return fail();
    }
    r = connect((int)fd, &u.sa, n);
    if (r == 0) {
        code = 0;
    } else if (errno != EINPROGRESS && errno != EALREADY) {
        code = fail();
    } else {
        code = wait_connect(fd, microseconds);
    }
    if (!(flags & O_NONBLOCK) && fcntl((int)fd, F_SETFL, flags) < 0 && code == 0) {
        code = fail();
    }
    return code;
}

long os_connect(long fd, const struct os_address *a)
{
    return os_connect_timeout(fd, a, -1);
}

long os_accept(long fd)
{
    int s;

#if defined(__linux__) || defined(__FreeBSD__) || defined(__NetBSD__) || defined(__OpenBSD__)
    s = accept4((int)fd, 0, 0, SOCK_CLOEXEC);
    if (s < 0) {
        return fail();
    }
#else
    s = accept((int)fd, 0, 0);
    if (s < 0) {
        return fail();
    }
    close_on_exec(s);
#endif
    bump_fd_generation(s);
    note_fd_kind(s, FD_CACHE_SOCKET);
    return s;
}

long os_accept_nonblocking(long fd)
{
    int flags = fcntl((int)fd, F_GETFL, 0);
    int s, saved_errno = 0;

    if (flags < 0) {
        return fail();
    }
    if (!(flags & O_NONBLOCK) && fcntl((int)fd, F_SETFL, flags | O_NONBLOCK) < 0) {
        return fail();
    }
#if defined(__linux__) || defined(__FreeBSD__) || defined(__NetBSD__) || defined(__OpenBSD__)
    s = accept4((int)fd, 0, 0, SOCK_CLOEXEC);
    if (s < 0) {
        saved_errno = errno;
    }
#else
    /* Non-blocking accept returns immediately; serialize with fork() so the
     * accepted descriptor cannot leak before FD_CLOEXEC is set. */
    pthread_mutex_lock(&process_lock);
    s = accept((int)fd, 0, 0);
    if (s < 0) {
        saved_errno = errno;
    } else {
        close_on_exec(s);
    }
    pthread_mutex_unlock(&process_lock);
#endif
    if (!(flags & O_NONBLOCK)) {
        fcntl((int)fd, F_SETFL, flags);
    }
    if (s < 0) {
        return -(long)saved_errno;
    }
    /* BSD/macOS inherit O_NONBLOCK on accepted sockets; ensure blocking mode. */
    flags = fcntl(s, F_GETFL, 0);
    if (flags < 0 || ((flags & O_NONBLOCK) && fcntl(s, F_SETFL, flags & ~O_NONBLOCK) < 0)) {
        saved_errno = errno;
        close(s);
        return -(long)saved_errno;
    }
    bump_fd_generation(s);
    note_fd_kind(s, FD_CACHE_SOCKET);
    return s;
}

long os_socket_address(long fd, int peer, struct os_address *a)
{
    union address u;
    socklen_t n = sizeof u;

    if ((peer ? getpeername((int)fd, &u.sa, &n) : getsockname((int)fd, &u.sa, &n)) != 0) {
        return fail();
    }
    return from_sockaddr(&u, a) == 0 ? 0 : -EAFNOSUPPORT;
}

long os_send_to(long fd, const void *buf, size_t bytes, const struct os_address *to)
{
    union address u;
    socklen_t n = to ? to_sockaddr(to, &u) : 0;
    ssize_t sent = to ? sendto((int)fd, buf, bytes, 0, &u.sa, n) : send((int)fd, buf, bytes, 0);

    return sent < 0 ? fail() : (long)sent;
}

long os_receive_from(long fd, void *buf, size_t bytes, struct os_address *from)
{
    union address u;
    socklen_t n = sizeof u;
    ssize_t got = recvfrom((int)fd, buf, bytes, 0, &u.sa, &n);

    if (got < 0) {
        return fail();
    }
    if (from_sockaddr(&u, from) != 0) {
        return -EAFNOSUPPORT;
    }
    return (long)got;
}

long os_lookup(const char *host, struct os_address **list, size_t *count)
{
    struct addrinfo hints, *found;
    long status = 0;
    int e;

    memset(&hints, 0, sizeof hints);
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;
    *list = 0;
    *count = 0;
    e = getaddrinfo(host, 0, &hints, &found);
    if (e) {
        return dns_fail(e);
    }
    if (collect_addresses(found, list, count) != 0) {
        status = -ENOMEM;
    }
    freeaddrinfo(found);
    return status;
}

long os_reverse_lookup(const struct os_address *a, char **name)
{
    union address u;
    socklen_t n = to_sockaddr(a, &u);
    char host[1025];
    int e;

    *name = 0;
    e = getnameinfo(&u.sa, n, host, sizeof host, 0, 0, NI_NAMEREQD);
    if (e) {
        return dns_fail(e);
    }
    *name = strdup(host);
    return *name ? 0 : -ENOMEM;
}

long os_poll(const long *fds, size_t n, int64_t microseconds, unsigned char *ready)
{
    struct pollfd *p = malloc(n * sizeof *p + 1);
    int timeout = microseconds < 0 ? -1
                  : microseconds / 1000 >= INT_MAX ? INT_MAX : (int)((microseconds + 999) / 1000);
    long count;
    size_t i;

    if (!p) {
        return -ENOMEM;
    }
    for (i = 0; i < n; i++) {
        p[i].fd = (int)fds[i];
        p[i].events = POLLIN;
        p[i].revents = 0;
    }
    count = poll(p, (nfds_t)n, timeout);
    if (count < 0) {
        count = fail();
    }
    for (i = 0; count > 0 && i < n; i++) {
        if (p[i].revents & POLLNVAL) {
            count = -EBADF;
        }
    }
    for (i = 0; i < n; i++) {
        ready[i] = count > 0 && (p[i].revents & (POLLIN | POLLHUP | POLLERR));
    }
    free(p);
    return count;
}

static int socket_option_ids(int option, int *level, int *name)
{
    switch (option) {
    case MISER_SOCKET_REUSE_ADDRESS:
        *level = SOL_SOCKET;
        *name = SO_REUSEADDR;
        return 1;
    case MISER_SOCKET_NODELAY:
        *level = IPPROTO_TCP;
        *name = TCP_NODELAY;
        return 1;
    case MISER_SOCKET_KEEPALIVE:
        *level = SOL_SOCKET;
        *name = SO_KEEPALIVE;
        return 1;
    case MISER_SOCKET_BROADCAST:
        *level = SOL_SOCKET;
        *name = SO_BROADCAST;
        return 1;
    case MISER_SOCKET_IPV6_ONLY:
        *level = IPPROTO_IPV6;
        *name = IPV6_V6ONLY;
        return 1;
    case MISER_SOCKET_RECEIVE_TIMEOUT:
        *level = SOL_SOCKET;
        *name = SO_RCVTIMEO;
        return 1;
    case MISER_SOCKET_SEND_TIMEOUT:
        *level = SOL_SOCKET;
        *name = SO_SNDTIMEO;
        return 1;
    case MISER_SOCKET_RECEIVE_BUFFER:
        *level = SOL_SOCKET;
        *name = SO_RCVBUF;
        return 1;
    case MISER_SOCKET_SEND_BUFFER:
        *level = SOL_SOCKET;
        *name = SO_SNDBUF;
        return 1;
    default:
        return 0;
    }
}

long os_socket_option(long fd, int option, int64_t value)
{
    int level, name;

    if (option == MISER_SOCKET_EXCLUSIVE_ADDRESS) {
        int reuse = value != 0 ? 0 : 1;

        return setsockopt((int)fd, SOL_SOCKET, SO_REUSEADDR, &reuse, sizeof reuse) == 0 ? 0
                                                                                        : fail();
    }
    if (!socket_option_ids(option, &level, &name)) {
        return -EINVAL;
    }
    if (option == MISER_SOCKET_RECEIVE_TIMEOUT || option == MISER_SOCKET_SEND_TIMEOUT) {
        struct timeval tv;
        int64_t secs;

        if (value < 0) {
            return -EINVAL;
        }
        secs = value / 1000000;
        if ((int64_t)(time_t)secs != secs) {
            return -EINVAL;
        }
        tv.tv_sec = (time_t)secs;
        tv.tv_usec = (suseconds_t)(value % 1000000);
        return setsockopt((int)fd, level, name, &tv, sizeof tv) == 0 ? 0 : fail();
    }
    if (option == MISER_SOCKET_RECEIVE_BUFFER || option == MISER_SOCKET_SEND_BUFFER) {
        int v;

        if (value < 0 || value > INT_MAX) {
            return -EINVAL;
        }
        v = (int)value;
        return setsockopt((int)fd, level, name, &v, sizeof v) == 0 ? 0 : fail();
    }
    {
        int on = value != 0 ? 1 : 0;

        return setsockopt((int)fd, level, name, &on, sizeof on) == 0 ? 0 : fail();
    }
}

long os_get_socket_option(long fd, int option, int64_t *value)
{
    int level, name;

    if (option == MISER_SOCKET_EXCLUSIVE_ADDRESS) {
        int v = 0;
        socklen_t len = sizeof v;

        if (getsockopt((int)fd, SOL_SOCKET, SO_REUSEADDR, &v, &len) != 0) {
            return fail();
        }
        *value = v ? 0 : 1;
        return 0;
    }
    if (!socket_option_ids(option, &level, &name)) {
        return -EINVAL;
    }
    if (option == MISER_SOCKET_RECEIVE_TIMEOUT || option == MISER_SOCKET_SEND_TIMEOUT) {
        struct timeval tv;
        socklen_t len = sizeof tv;

        if (getsockopt((int)fd, level, name, &tv, &len) != 0) {
            return fail();
        }
        *value = (int64_t)tv.tv_sec * 1000000 + (int64_t)tv.tv_usec;
        return 0;
    }
    {
        int v = 0;
        socklen_t len = sizeof v;

        if (getsockopt((int)fd, level, name, &v, &len) != 0) {
            return fail();
        }
        *value = (option == MISER_SOCKET_RECEIVE_BUFFER || option == MISER_SOCKET_SEND_BUFFER)
                     ? (int64_t)v : (v != 0 ? 1 : 0);
        return 0;
    }
}

long os_shutdown(long fd, int how)
{
    return shutdown((int)fd, how == 0 ? SHUT_RD : how == 1 ? SHUT_WR : SHUT_RDWR) == 0 ? 0
                                                                                   : fail();
}

/* Threads. */

struct start {
    void (*run)(void *);
    void *arg;
};

static void *start_thread(void *p)
{
    struct start s = *(struct start *)p;

    free(p);
    s.run(s.arg);
    return 0;
}

long os_thread_start(void (*run)(void *), void *arg, void **thread)
{
    struct start *s = malloc(sizeof *s);
    pthread_t *t = malloc(sizeof *t);
    sigset_t block, old;
    int e = ENOMEM;

    if (s && t) {
        s->run = run;
        s->arg = arg;
        /* The new thread inherits a mask without SIGINT, so that Ctrl-C
         * reaches the main thread and interrupts its waits. */
        sigemptyset(&block);
        sigaddset(&block, SIGINT);
        pthread_sigmask(SIG_BLOCK, &block, &old);
        e = pthread_create(t, 0, start_thread, s);
        pthread_sigmask(SIG_SETMASK, &old, 0);
    }
    if (e) {
        free(s);
        free(t);
        return -(long)e;
    }
    *thread = t;
    return 0;
}

void os_thread_join(void *thread)
{
    pthread_join(*(pthread_t *)thread, 0);
    free(thread);
}

void os_thread_yield(void)
{
    sched_yield();
}

static pthread_key_t exit_key;
static void (*exit_run)(void *);
static int exit_error;

static void make_exit_key(void)
{
    exit_error = pthread_key_create(&exit_key, exit_run);
}

long os_thread_at_exit(void (*run)(void *), void *arg)
{
    static pthread_once_t once = PTHREAD_ONCE_INIT;
    static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
    int e;

    pthread_mutex_lock(&lock);
    exit_run = run;
    pthread_once(&once, make_exit_key);
    e = exit_error ? exit_error : pthread_setspecific(exit_key, arg);
    pthread_mutex_unlock(&lock);
    return -(long)e;
}

void *os_mutex_new(void)
{
    pthread_mutex_t *m = malloc(sizeof *m);

    if (m && pthread_mutex_init(m, 0) != 0) {
        free(m);
        m = 0;
    }
    return m;
}

void os_mutex_free(void *mutex)
{
    if (mutex) {
        pthread_mutex_destroy(mutex);
        free(mutex);
    }
}

void os_mutex_lock(void *mutex)
{
    pthread_mutex_lock(mutex);
}

void os_mutex_unlock(void *mutex)
{
    pthread_mutex_unlock(mutex);
}

/* Timed waits measure time by a clock that the system's time of day does
 * not move: CLOCK_MONOTONIC where a condition variable can use it, and
 * otherwise, on macOS, a relative timeout. */
void *os_cond_new(void)
{
    pthread_cond_t *c = malloc(sizeof *c);
    int ok = c != 0;
#ifdef __APPLE__
    ok = ok && pthread_cond_init(c, 0) == 0;
#else
    pthread_condattr_t a;

    if (ok && pthread_condattr_init(&a) == 0) {
        ok = pthread_condattr_setclock(&a, CLOCK_MONOTONIC) == 0 && pthread_cond_init(c, &a) == 0;
        pthread_condattr_destroy(&a);
    } else {
        ok = 0;
    }
#endif
    if (!ok) {
        free(c);
        c = 0;
    }
    return c;
}

void os_cond_free(void *cond)
{
    if (cond) {
        pthread_cond_destroy(cond);
        free(cond);
    }
}

int os_cond_wait(void *cond, void *mutex, int64_t microseconds)
{
    struct timespec t;

    if (microseconds < 0) {
        pthread_cond_wait(cond, mutex);
        return 0;
    }
#ifdef __APPLE__
    t.tv_sec = (time_t)(microseconds / 1000000);
    t.tv_nsec = (long)(microseconds % 1000000) * 1000;
    return pthread_cond_timedwait_relative_np(cond, mutex, &t) == ETIMEDOUT;
#else
    clock_gettime(CLOCK_MONOTONIC, &t);
    t.tv_sec += (time_t)(microseconds / 1000000);
    t.tv_nsec += (long)(microseconds % 1000000) * 1000;
    if (t.tv_nsec >= 1000000000) {
        t.tv_sec++;
        t.tv_nsec -= 1000000000;
    }
    return pthread_cond_timedwait(cond, mutex, &t) == ETIMEDOUT;
#endif
}

long os_cond_wait_precise(void *cond, void *mutex, int64_t microseconds)
{
    return os_cond_wait(cond, mutex, microseconds);
}

void os_cond_broadcast(void *cond)
{
    pthread_cond_broadcast(cond);
}

/* The process. */

char **os_arguments(int *argc, char **argv)
{
    static char **args;
    static int count;

    if (argv) {
        args = argv;
        count = *argc;
    }
    *argc = count;
    return args;
}

#if !defined(__linux__) && !defined(__APPLE__)
/* The absolute name of the file argv0 runs: itself if it has a slash,
 * else the first executable file of that name in PATH. */
static long program_in_path(const char *argv0, char **path)
{
    char *name = 0;
    long code;

    pthread_mutex_lock(&process_lock);
    code = find_program(argv0, &name);
    pthread_mutex_unlock(&process_lock);
    if (code == 0) {
        *path = realpath(name, 0);
        code = *path ? 0 : fail();
    }
    free(name);
    return code;
}
#endif
long os_executable_path(char **path)
{
#if defined(__linux__)
    size_t size;

    for (size = 256;; size *= 2) {
        char *buf = malloc(size);
        ssize_t n;

        if (!buf) {
            return -ENOMEM;
        }
        n = readlink("/proc/self/exe", buf, size);
        if (n < 0) {
            long code = fail();

            free(buf);
            return code;
        }
        /* The name is cut short when it fills the buffer. */
        if ((size_t)n < size) {
            buf[n] = 0;
            *path = buf;
            return 0;
        }
        free(buf);
    }
#elif defined(__APPLE__)
    uint32_t size = 0;
    char *raw;
    long code;

    _NSGetExecutablePath(0, &size);
    raw = malloc(size + 1);
    if (!raw || _NSGetExecutablePath(raw, &size) != 0) {
        free(raw);
        return -ENOMEM;
    }
    *path = realpath(raw, 0);
    code = *path ? 0 : fail();
    free(raw);
    return code;
#else
    int argc;
    char **argv = os_arguments(&argc, 0);

    return argv && argc ? program_in_path(argv[0], path) : -ENOENT;
#endif
}

char *os_getenv(const char *name)
{
    const char *v;
    char *copy;

    pthread_mutex_lock(&process_lock);
    v = getenv(name);
    copy = v ? strdup(v) : 0;
    pthread_mutex_unlock(&process_lock);
    return copy;
}

long os_setenv(const char *name, const char *value)
{
    long code;

    pthread_mutex_lock(&process_lock);
    code = (value ? setenv(name, value, 1) : unsetenv(name)) == 0 ? 0 : fail();
    pthread_mutex_unlock(&process_lock);
    return code;
}

long os_environ(char ***list, size_t *count)
{
    char **out = 0;
    size_t n = 0, room = 0;
    long code = 0;
    char **env;

    pthread_mutex_lock(&process_lock);
#ifdef __APPLE__
    env = *_NSGetEnviron();
#else
    {
        extern char **environ;
        env = environ;
    }
#endif
    for (; env && *env; env++) {
        if (os_add_string(&out, &n, &room, strdup(*env)) != 0) {
            code = -ENOMEM;
            break;
        }
    }
    pthread_mutex_unlock(&process_lock);
    if (code < 0) {
        os_free_strings(out, n);
        return code;
    }
    *list = out;
    *count = n;
    return 0;
}

long os_process_id(void)
{
    return (long)getpid();
}

long os_random_bytes(void *buf, size_t bytes)
{
    if (bytes == 0) {
        return 0;
    }
#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__) || \
    defined(__DragonFly__)
    arc4random_buf(buf, bytes);
    return 0;
#elif defined(__EMSCRIPTEN__)
    {
        unsigned char *p = buf;

        while (bytes > 0) {
            size_t chunk = bytes > 256 ? 256 : bytes;

            if (getentropy(p, chunk) != 0) {
                return fail();
            }
            p += chunk;
            bytes -= chunk;
        }
        return 0;
    }
#else
    {
        unsigned char *p = buf;
        int fd;

#if defined(__linux__) && defined(SYS_getrandom)
        while (bytes > 0) {
            long n = syscall(SYS_getrandom, p, bytes, 0);

            if (n > 0) {
                p += (size_t)n;
                bytes -= (size_t)n;
            } else if (n < 0 && errno == EINTR) {
                continue;
            } else if (n < 0 && errno == ENOSYS) {
                break;
            } else {
                return n == 0 ? -EIO : fail();
            }
        }
        if (bytes == 0) {
            return 0;
        }
#endif
        do {
            fd = open("/dev/urandom", O_RDONLY | O_CLOEXEC);
        } while (fd < 0 && errno == EINTR);
        if (fd < 0) {
            return fail();
        }
        while (bytes > 0) {
            ssize_t n = read(fd, p, bytes);

            if (n > 0) {
                p += (size_t)n;
                bytes -= (size_t)n;
            } else if (n < 0 && errno == EINTR) {
                continue;
            } else {
                long code = n == 0 ? -EIO : fail();

                close(fd);
                return code;
            }
        }
        close(fd);
        return 0;
    }
#endif
}

void *os_library_open(const char *path, char **why)
{
    void *library = dlopen(path, RTLD_NOW | RTLD_GLOBAL);
    const char *message = library ? 0 : dlerror();

    *why = library ? 0 : strdup(message ? message : "cannot open the library");
    return library;
}

void *os_library_symbol(void *library, const char *name)
{
    return dlsym(library, name);
}

int os_library_close(void *library)
{
    return dlclose(library) == 0 ? 0 : -1;
}

int os_library_supported(void)
{
    static atomic_int state;
    int s = atomic_load(&state);

    if (!s) {
        void *library = dlopen(0, RTLD_LAZY);

        s = library ? 2 : 1;
        if (library) {
            dlclose(library);
        }
        atomic_store(&state, s);
    }
    return s == 2;
}

int64_t os_last_error(void)
{
    return (int64_t)errno;
}

void os_set_last_error(int64_t code)
{
    errno = (int)code;
}

void os_machine(char *os, char *arch, char *host, size_t size)
{
    struct utsname u;
    size_t i;

    if (uname(&u) != 0) {
        memset(&u, 0, sizeof u);
    }
    for (i = 0; i + 1 < size && u.sysname[i]; i++) {
        os[i] = (char)tolower((unsigned char)u.sysname[i]);
    }
    os[i] = 0;
#if defined(__i386__)
    snprintf(arch, size, "x86");
#elif defined(__arm__)
    snprintf(arch, size, "arm");
#elif defined(__wasm32__)
    snprintf(arch, size, "wasm32");
#elif defined(__wasm64__)
    snprintf(arch, size, "wasm64");
#else
    snprintf(arch, size, "%s",
             strcmp(u.machine, "x86_64") == 0 || strcmp(u.machine, "amd64") == 0 ? "x86-64"
             : strcmp(u.machine, "aarch64") == 0 ? "arm64" : u.machine);
#endif
    snprintf(host, size, "%s", u.nodename);
}

/* A signal handler may only read static objects that are lock-free
 * atomics (C11 7.14.1.1). */
static void (*_Atomic interrupt_handler)(void);

static void on_interrupt(int sig)
{
    void (*handler)(void) = atomic_load(&interrupt_handler);

    (void)sig;
    if (handler) {
        handler();
    }
}

void os_catch_interrupts(void (*handler)(void))
{
    struct sigaction action;

    atomic_store(&interrupt_handler, handler);
    memset(&action, 0, sizeof action);
    action.sa_handler = on_interrupt;
    sigemptyset(&action.sa_mask);
    /* Without SA_RESTART, a read waiting on a terminal returns EINTR. */
    action.sa_flags = 0;
    sigaction(SIGINT, &action, 0);
}

void os_init(void)
{
    int fd;

    for (fd = 0; fd <= 2; fd++) {
        if (fcntl(fd, F_GETFD) < 0 && errno == EBADF) {
            make_null(fd);
        }
    }
    /* A write to a closed pipe or socket returns EPIPE instead. */
    signal(SIGPIPE, SIG_IGN);
}

/* Terminal control and raw byte input. */

static pthread_mutex_t term_lock = PTHREAD_MUTEX_INITIALIZER;
static int term_raw_active;
static struct termios saved_termios;
static struct sigaction saved_winch_action;
/* winch_pipe stays open for the lifetime of the process once created so
 * neither the SIGWINCH handler nor a concurrent os_term_read can touch a
 * closed or recycled descriptor. */
static int winch_pipe[2] = {-1, -1};
static atomic_int winch_write_fd = -1;
static atomic_int winch_enabled;

static void on_winch(int sig)
{
    int saved_errno = errno;

    (void)sig;
    if (atomic_load_explicit(&winch_enabled, memory_order_acquire)) {
        int fd = atomic_load_explicit(&winch_write_fd, memory_order_relaxed);

        if (fd >= 0) {
            char b = 'w';
            ssize_t r = write(fd, &b, 1);

            (void)r;
        }
    }
    errno = saved_errno;
}

static int set_nonblock_cloexec(int fd)
{
    int flags = fcntl(fd, F_GETFL, 0);

    if (flags < 0 || fcntl(fd, F_SETFL, flags | O_NONBLOCK) < 0 ||
        fcntl(fd, F_SETFD, FD_CLOEXEC) < 0) {
        return -1;
    }
    return 0;
}

static void drain_winch_pipe(int fd)
{
    char drain[64];

    while (fd >= 0 && read(fd, drain, sizeof drain) > 0) {
    }
}

long os_term_enable_raw(void)
{
    struct termios raw;
    struct sigaction action;

    pthread_mutex_lock(&term_lock);
    if (term_raw_active) {
        pthread_mutex_unlock(&term_lock);
        return 0;
    }
    if (winch_pipe[0] < 0) {
        int fds[2];

        if (pipe(fds) < 0) {
            long code = fail();

            pthread_mutex_unlock(&term_lock);
            return code;
        }
        if (set_nonblock_cloexec(fds[0]) < 0 || set_nonblock_cloexec(fds[1]) < 0) {
            long code = fail();

            close(fds[0]);
            close(fds[1]);
            pthread_mutex_unlock(&term_lock);
            return code;
        }
        winch_pipe[0] = fds[0];
        winch_pipe[1] = fds[1];
        atomic_store_explicit(&winch_write_fd, fds[1], memory_order_release);
    }
    drain_winch_pipe(winch_pipe[0]);
    if (tcgetattr(0, &saved_termios) < 0) {
        long code = fail();

        pthread_mutex_unlock(&term_lock);
        return code;
    }
    /* Full cfmakeraw-equivalent flags so all control bytes pass through raw. */
    raw = saved_termios;
    raw.c_iflag &= ~(tcflag_t)(IGNBRK | BRKINT | PARMRK | ISTRIP | INLCR | IGNCR | ICRNL | IXON);
    raw.c_oflag &= ~(tcflag_t)(OPOST);
    raw.c_lflag &= ~(tcflag_t)(ECHO | ECHONL | ICANON | ISIG | IEXTEN);
    raw.c_cflag &= ~(tcflag_t)(CSIZE | PARENB);
    raw.c_cflag |= (tcflag_t)(CS8);
    raw.c_cc[VMIN] = 0;
    raw.c_cc[VTIME] = 0;
    memset(&action, 0, sizeof action);
    action.sa_handler = on_winch;
    sigemptyset(&action.sa_mask);
    action.sa_flags = 0;
    if (sigaction(SIGWINCH, &action, &saved_winch_action) < 0) {
        long code = fail();

        pthread_mutex_unlock(&term_lock);
        return code;
    }
    if (tcsetattr(0, TCSAFLUSH, &raw) < 0) {
        long code = fail();

        sigaction(SIGWINCH, &saved_winch_action, 0);
        pthread_mutex_unlock(&term_lock);
        return code;
    }
    atomic_store_explicit(&winch_enabled, 1, memory_order_release);
    term_raw_active = 1;
    pthread_mutex_unlock(&term_lock);
    return 0;
}

long os_term_disable_raw(void)
{
    long code = 0;

    pthread_mutex_lock(&term_lock);
    if (!term_raw_active) {
        pthread_mutex_unlock(&term_lock);
        return 0;
    }
    atomic_store_explicit(&winch_enabled, 0, memory_order_release);
    sigaction(SIGWINCH, &saved_winch_action, 0);
    drain_winch_pipe(winch_pipe[0]);
    if (tcsetattr(0, TCSAFLUSH, &saved_termios) < 0) {
        code = fail();
    }
    term_raw_active = 0;
    pthread_mutex_unlock(&term_lock);
    return code;
}

long os_term_size(int *rows, int *cols)
{
    struct winsize ws;

    memset(&ws, 0, sizeof ws);
    if (ioctl(0, TIOCGWINSZ, &ws) < 0 && ioctl(1, TIOCGWINSZ, &ws) < 0) {
        return fail();
    }
    if (ws.ws_row == 0 || ws.ws_col == 0) {
        return -ENOTTY;
    }
    *rows = (int)ws.ws_row;
    *cols = (int)ws.ws_col;
    return 0;
}

long os_term_read(void *buf, size_t bytes, int64_t microseconds, int *event)
{
    int64_t deadline = microseconds < 0 ? 0 : os_real_time() + microseconds;

    for (;;) {
        struct pollfd fds[2];
        nfds_t nfds = 1;
        int wfd = -1;
        int timeout;
        int r;

        if (atomic_load_explicit(&winch_enabled, memory_order_acquire)) {
            pthread_mutex_lock(&term_lock);
            if (term_raw_active) {
                wfd = winch_pipe[0];
            }
            pthread_mutex_unlock(&term_lock);
        }
        if (microseconds < 0) {
            timeout = -1;
        } else if (microseconds == 0) {
            timeout = 0;
        } else {
            int64_t rem = deadline - os_real_time();

            if (rem <= 0) {
                *event = OS_TERM_TIMEOUT;
                return 0;
            }
            timeout = rem / 1000 >= INT_MAX ? INT_MAX : (int)((rem + 999) / 1000);
        }

        fds[0].fd = 0;
        fds[0].events = POLLIN;
        fds[0].revents = 0;
        if (wfd >= 0) {
            fds[1].fd = wfd;
            fds[1].events = POLLIN;
            fds[1].revents = 0;
            nfds = 2;
        }
        r = poll(fds, nfds, timeout);
        if (r < 0) {
            if (errno == EINTR && wfd >= 0) {
                char drain[64];

                if (read(wfd, drain, sizeof drain) > 0) {
                    drain_winch_pipe(wfd);
                    *event = OS_TERM_RESIZE;
                    return 0;
                }
                errno = EINTR;
            }
            return fail();
        }
        if (r == 0) {
            *event = OS_TERM_TIMEOUT;
            return 0;
        }
        if (nfds == 2 && (fds[1].revents & POLLIN)) {
            drain_winch_pipe(wfd);
            *event = OS_TERM_RESIZE;
            return 0;
        }
        if (fds[0].revents & (POLLIN | POLLHUP | POLLERR)) {
            struct pollfd check_fd;
            int flags, changed = 0, saved_errno = 0, ready;
            ssize_t n;

            if (bytes == 0) {
                *event = OS_TERM_DATA;
                return 0;
            }
            pthread_once(&fd_read_locks_once, init_fd_read_locks);
            pthread_mutex_lock(&fd_read_locks[0]);
            check_fd.fd = 0;
            check_fd.events = POLLIN;
            check_fd.revents = 0;
            ready = poll(&check_fd, 1, 0);
            if (ready <= 0) {
                saved_errno = errno;
                pthread_mutex_unlock(&fd_read_locks[0]);
                if (ready < 0) {
                    errno = saved_errno;
                    return fail();
                }
                if (microseconds == 0 || (microseconds > 0 && os_real_time() >= deadline)) {
                    *event = OS_TERM_TIMEOUT;
                    return 0;
                }
                continue;
            }
            flags = fcntl(0, F_GETFL, 0);
            if (flags >= 0 && !(flags & O_NONBLOCK)) {
                if (fcntl(0, F_SETFL, flags | O_NONBLOCK) == 0) {
                    changed = 1;
                }
            }
            n = read(0, buf, bytes);
            saved_errno = errno;
            if (changed) {
                fcntl(0, F_SETFL, flags);
            }
            pthread_mutex_unlock(&fd_read_locks[0]);
            if (n > 0) {
                *event = OS_TERM_DATA;
                return (long)n;
            }
            if (n == 0) {
                *event = OS_TERM_EOF;
                return 0;
            }
            if (saved_errno == EAGAIN
#if defined(EWOULDBLOCK) && EWOULDBLOCK != EAGAIN
                || saved_errno == EWOULDBLOCK
#endif
            ) {
                if (microseconds == 0 || (microseconds > 0 && os_real_time() >= deadline)) {
                    *event = OS_TERM_TIMEOUT;
                    return 0;
                }
                continue;
            }
            errno = saved_errno;
            return fail();
        }
        *event = OS_TERM_TIMEOUT;
        return 0;
    }
}

#else

typedef int os_posix_placeholder;

#endif
