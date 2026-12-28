/* os_win32.c -- The OS interface for Windows.
 *
 * On other platforms this file compiles to a single placeholder
 * declaration, because ISO C forbids an empty translation unit. That
 * lets every platform build the same list of files.
 */

#ifdef _WIN32

#define _CRT_RAND_S
#define WIN32_LEAN_AND_MEAN
#include <winsock2.h>
#include <ws2tcpip.h>
#include <mswsock.h>
#include <windows.h>
#include <shellapi.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "layout.h"
#include "os.h"
#include "os_socket.h"

size_t os_page_size(void)
{
    SYSTEM_INFO info;

    GetSystemInfo(&info);
    return info.dwPageSize;
}

void *os_reserve(size_t bytes, size_t align)
{
    /* Reservations are aligned to the allocation granularity, 64 KB. */
    if (align > 65536) {
        return 0;
    }
    return VirtualAlloc(0, bytes, MEM_RESERVE, PAGE_NOACCESS);
}

int os_commit(void *p, size_t bytes)
{
    return VirtualAlloc(p, bytes, MEM_COMMIT, PAGE_READWRITE) ? 0 : -1;
}

void os_decommit(void *p, size_t bytes)
{
    VirtualFree(p, bytes, MEM_DECOMMIT);
}

void os_release(void *p, size_t bytes)
{
    (void)bytes;
    VirtualFree(p, 0, MEM_RELEASE);
}

/* Strings cross the boundary in WTF-8, UTF-8 extended to lone
 * surrogates, so that names that are not valid UTF-16 round trip. */

/* Convert the n units at w to WTF-8 at out, which has room for 3n
 * bytes; return the number of bytes. */
static size_t to_wtf8(const wchar_t *w, size_t n, char *out)
{
    unsigned char *o = (unsigned char *)out;
    size_t i;

    for (i = 0; i < n; i++) {
        uint32_t c = w[i];

        if (c >= 0xD800 && c < 0xDC00 && i + 1 < n && w[i + 1] >= 0xDC00 && w[i + 1] < 0xE000) {
            c = 0x10000 + ((c - 0xD800) << 10) + (w[++i] - 0xDC00u);
        }
        o = utf8_encode(c, o);
    }
    return (size_t)(o - (unsigned char *)out);
}

/* Convert the WTF-8 string s to UTF-16 at out, which has room for
 * strlen(s) + 1 units, and end it with a zero. A byte that does not
 * begin a sequence becomes U+FFFD. */
static void from_wtf8(const char *s, wchar_t *out)
{
    static const uint32_t least[] = {0, 0x80, 0x800, 0x10000};
    const unsigned char *b = (const unsigned char *)s;

    while (*b) {
        uint32_t c = *b;
        int k = c < 0x80 ? 0 : c >= 0xC2 && c < 0xE0 ? 1 : c >= 0xE0 && c < 0xF0 ? 2
                : c >= 0xF0 && c < 0xF5 ? 3 : -1;
        int j;

        c &= k <= 0 ? 0xFF : 0x3Fu >> k;
        for (j = 1; j <= k && (b[j] & 0xC0) == 0x80; j++) {
            c = c << 6 | (b[j] & 0x3Fu);
        }
        if (k < 0 || j <= k || c < least[k] || c > 0x10FFFF) {
            c = 0xFFFD;
            j = 1;
        }
        b += j;
        if (c >= 0x10000) {
            *out++ = (wchar_t)(0xD800 + ((c - 0x10000) >> 10));
            *out++ = (wchar_t)(0xDC00 + (c & 0x3FF));
        } else {
            *out++ = (wchar_t)c;
        }
    }
    *out = 0;
}

/* The UTF-16 form of a WTF-8 path, which the caller frees, or 0. */
static wchar_t *wide(const char *path)
{
    wchar_t *w = malloc((strlen(path) + 1) * sizeof *w);

    if (w) {
        from_wtf8(path, w);
    }
    return w;
}

static int device_path(const wchar_t *w)
{
    return wcsncmp(w, L"\\\\?\\", 4) == 0 || wcsncmp(w, L"\\\\.\\", 4) == 0;
}

/* Like wide, for file operations that need room for EXTRA more UTF-16
 * units. Only use \\?\ when necessary: it disables Win32 normalization,
 * so it must be applied to the full path, not to the caller's spelling. */
static wchar_t *wide_path(const char *path, DWORD extra)
{
    wchar_t *w = wide(path), *full;
    DWORD limit = MAX_PATH - extra, room, length;

    if (!w || device_path(w)) {
        return w;
    }
    /* The required size includes the terminator; the length does not.
     * Leave names that cannot be expanded to the file call to diagnose. */
    room = GetFullPathNameW(w, 0, 0, 0);
    if (room <= limit) {
        return w;
    }
    for (;;) {
        /* Replacing the leading \\ of a UNC name by \\?\UNC\ adds six. */
        full = malloc(((size_t)room + 6) * sizeof *full);
        if (!full) {
            free(w);
            return 0;
        }
        length = GetFullPathNameW(w, room, full, 0);
        if (length < room) {
            break;
        }
        /* Another thread may have changed the current directory. */
        free(full);
        room = length;
    }
    if (!length) {
        free(full);
        return w;
    }
    free(w);
    /* Resolving . and .. can bring the name back under the limit. */
    if (length >= limit && !device_path(full)) {
        int unc = full[0] == L'\\' && full[1] == L'\\';
        const wchar_t *prefix = unc ? L"\\\\?\\UNC\\" : L"\\\\?\\";
        size_t p = wcslen(prefix), skip = unc ? 2 : 0;

        memmove(full + p, full + skip, (length + 1 - skip) * sizeof *full);
        memcpy(full, prefix, p * sizeof *full);
    }
    return full;
}

/* The WTF-8 form of a UTF-16 string, which the caller frees, or 0. */
static char *narrow(const wchar_t *w)
{
    size_t n = wcslen(w);
    char *s = malloc(3 * n + 1);

    if (s) {
        s[to_wtf8(w, n, s)] = 0;
    }
    return s;
}

static HANDLE open_file(const char *path, DWORD access, DWORD disposition)
{
    wchar_t *w = wide_path(path, 0);
    HANDLE h;

    if (!w) {
        SetLastError(ERROR_NOT_ENOUGH_MEMORY);
        return INVALID_HANDLE_VALUE;
    }
    h = CreateFileW(w, access, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, 0,
                    disposition, FILE_ATTRIBUTE_NORMAL, 0);
    free(w);
    return h;
}

/* Errors. */

static long fail(void)
{
    return -(long)GetLastError();
}

int os_error_kind(long code)
{
    switch ((DWORD)-code) {
    case ERROR_FILE_NOT_FOUND:
    case ERROR_PATH_NOT_FOUND:
    case ERROR_INVALID_DRIVE:
    case ERROR_BAD_NETPATH:
    case ERROR_BAD_NET_NAME:
    case ERROR_INVALID_NAME:
        return OS_ERROR_MISSING;
    case ERROR_FILE_EXISTS:
    case ERROR_ALREADY_EXISTS:
        return OS_ERROR_EXISTS;
    case ERROR_OPERATION_ABORTED:
    case WSAEINTR:
        return OS_ERROR_INTERRUPTED;
    default:
        return OS_ERROR_OTHER;
    }
}

int os_socket_error_kind(long code)
{
    switch ((DWORD)-code) {
    case WSAEINTR:
    case ERROR_OPERATION_ABORTED:
        return MISER_SOCKET_ERROR_INTERRUPTED;
    case WSAEBADF:
    case WSAENOTSOCK:
    case ERROR_INVALID_HANDLE:
        return MISER_SOCKET_ERROR_BAD_FILE_DESCRIPTOR;
    case WSAEACCES:
    case ERROR_ACCESS_DENIED:
        return MISER_SOCKET_ERROR_OPERATION_NOT_PERMITTED;
    case WSAEINVAL:
    case ERROR_INVALID_PARAMETER:
    case ERROR_INVALID_NAME:
        return MISER_SOCKET_ERROR_INVALID_ARGUMENT;
    case WSA_NOT_ENOUGH_MEMORY:
        return MISER_SOCKET_ERROR_OUT_OF_MEMORY;
    case WSAENOBUFS:
        return MISER_SOCKET_ERROR_NO_BUFFERS;
    case WSAEPROTONOSUPPORT:
    case WSAEPROTOTYPE:
    case WSAENOPROTOOPT:
        return MISER_SOCKET_ERROR_PROTOCOL_NOT_SUPPORTED;
    case WSAESOCKTNOSUPPORT:
    case WSAEAFNOSUPPORT:
        return MISER_SOCKET_ERROR_SOCKET_TYPE_NOT_SUPPORTED;
    case WSAEOPNOTSUPP:
        return MISER_SOCKET_ERROR_OPERATION_NOT_SUPPORTED;
    case WSAEADDRINUSE:
        return MISER_SOCKET_ERROR_ADDRESS_IN_USE;
    case WSAEADDRNOTAVAIL:
        return MISER_SOCKET_ERROR_ADDRESS_NOT_AVAILABLE;
    case WSAENETDOWN:
        return MISER_SOCKET_ERROR_NETWORK_DOWN;
    case WSAENETUNREACH:
        return MISER_SOCKET_ERROR_NETWORK_UNREACHABLE;
    case WSAENETRESET:
        return MISER_SOCKET_ERROR_NETWORK_RESET;
    case WSAECONNABORTED:
        return MISER_SOCKET_ERROR_CONNECTION_ABORTED;
    case WSAECONNRESET:
        return MISER_SOCKET_ERROR_CONNECTION_RESET;
    case WSAESHUTDOWN:
        return MISER_SOCKET_ERROR_ALREADY_SHUTDOWN;
    case WSAETIMEDOUT:
        return MISER_SOCKET_ERROR_TIMEOUT;
    case WSAEWOULDBLOCK:
        return MISER_SOCKET_ERROR_WOULD_BLOCK;
    case WSAECONNREFUSED:
        return MISER_SOCKET_ERROR_CONNECTION_REFUSED;
    case WSAEHOSTDOWN:
        return MISER_SOCKET_ERROR_HOST_DOWN;
    case WSAEHOSTUNREACH:
        return MISER_SOCKET_ERROR_HOST_UNREACHABLE;
    case WSAENOTCONN:
        return MISER_SOCKET_ERROR_NOT_CONNECTED;
    case WSAEINPROGRESS:
    case WSAEALREADY:
        return MISER_SOCKET_ERROR_IN_PROGRESS;
    case WSAHOST_NOT_FOUND:
    case WSANO_DATA:
        return MISER_SOCKET_ERROR_HOST_NOT_FOUND;
    case WSATRY_AGAIN:
        return MISER_SOCKET_ERROR_TRY_AGAIN;
    case WSANO_RECOVERY:
        return MISER_SOCKET_ERROR_NO_RECOVERY;
    default:
        return MISER_SOCKET_ERROR_OTHER;
    }
}

long os_invalid(void)
{
    return -(long)ERROR_INVALID_NAME;
}

long os_no_memory(void)
{
    return -(long)ERROR_NOT_ENOUGH_MEMORY;
}

void os_error_message(long code, char *buf, size_t size)
{
    wchar_t w[512];
    DWORD n = FormatMessageW(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS, 0,
                             (DWORD)-code, 0, w, 512, 0);
    int length;

    /* Drop the line break and period that end the system's messages. */
    while (n > 0 && (w[n - 1] == L'\r' || w[n - 1] == L'\n' || w[n - 1] == L' ' ||
                     w[n - 1] == L'.')) {
        n--;
    }
    length = n ? WideCharToMultiByte(CP_UTF8, 0, w, (int)n, buf, (int)size - 1, 0, 0) : 0;
    if (length <= 0) {
        snprintf(buf, size, "error %ld", -code);
    } else {
        buf[length] = 0;
    }
}

/* Descriptors. 0, 1, and 2 are the standard handles, and the others
 * index this table of the files, pipes, and sockets that the VM made.
 * socket is 0 for non-sockets, 1 for stream sockets, and 2 for datagram
 * sockets. used tells a slot that holds a descriptor from a free one: the
 * handle cannot, since 0 is a valid SOCKET. */

static struct file {
    HANDLE handle;
    int used;
    int socket;
    int delete_on_close;
    int shutdown_read;
    uint64_t gen;
} *files;
static long nfiles;
static uint64_t std_gen[3] = {1, 1, 1};

/* Threads open, close, and look up descriptors, and start and wait for
 * processes, at once. Lock order is always fd_read_locks[stripe] -> tables. */
static SRWLOCK tables = SRWLOCK_INIT;
static SRWLOCK fd_read_locks[64];

static HANDLE std_handle(long fd)
{
    return GetStdHandle(fd == 0 ? STD_INPUT_HANDLE
                        : fd == 1 ? STD_OUTPUT_HANDLE : STD_ERROR_HANDLE);
}

/* The handle of fd, or 0 if fd is not open, having set the last error.
 * socket_of looks up a socket, whose SOCKET can be 0. */
static HANDLE handle_of(long fd)
{
    HANDLE h = 0;

    if (fd >= 0 && fd <= 2) {
        h = std_handle(fd);
    } else if (fd > 2) {
        AcquireSRWLockShared(&tables);
        h = fd < nfiles && files[fd].used ? files[fd].handle : 0;
        ReleaseSRWLockShared(&tables);
    }
    if (!h || h == INVALID_HANDLE_VALUE) {
        SetLastError(ERROR_INVALID_HANDLE);
        return 0;
    }
    return h;
}

/* The socket of fd, or INVALID_SOCKET if fd is not one. */
static SOCKET socket_of(long fd)
{
    SOCKET s = INVALID_SOCKET;

    if (fd > 2) {
        AcquireSRWLockShared(&tables);
        if (fd < nfiles && files[fd].used && files[fd].socket) {
            s = (SOCKET)files[fd].handle;
        }
        ReleaseSRWLockShared(&tables);
    }
    return s;
}

static int socket_shutdown_read(long fd)
{
    int shut = 0;

    if (fd > 2) {
        AcquireSRWLockShared(&tables);
        if (fd < nfiles && files[fd].used && files[fd].socket && files[fd].shutdown_read) {
            shut = 1;
        }
        ReleaseSRWLockShared(&tables);
    }
    return shut;
}

static int is_datagram_socket(long fd)
{
    int datagram = 0;

    if (fd > 2) {
        AcquireSRWLockShared(&tables);
        if (fd < nfiles && files[fd].used && files[fd].socket == 2) {
            datagram = 1;
        }
        ReleaseSRWLockShared(&tables);
    }
    return datagram;
}

/* Give h, a socket if socket is nonzero, the lowest free descriptor
 * above 2. */
static long new_descriptor(HANDLE h, int socket, int delete_on_close)
{
    long fd;
    int ok;

    AcquireSRWLockExclusive(&tables);
    for (fd = 3; fd < nfiles && files[fd].used; fd++) {
    }
    if (fd >= nfiles) {
        long n = nfiles ? 2 * nfiles : 16;
        struct file *grown = realloc(files, (size_t)n * sizeof *grown);

        if (grown) {
            memset(grown + nfiles, 0, (size_t)(n - nfiles) * sizeof *grown);
            files = grown;
            nfiles = n;
        }
    }
    ok = fd < nfiles;
    if (ok) {
        files[fd].handle = h;
        files[fd].used = 1;
        files[fd].socket = socket;
        files[fd].delete_on_close = delete_on_close;
        files[fd].shutdown_read = 0;
        if (++files[fd].gen == 0) {
            files[fd].gen = 1;
        }
    }
    ReleaseSRWLockExclusive(&tables);
    if (!ok) {
        if (socket) {
            closesocket((SOCKET)h);
        } else {
            CloseHandle(h);
        }
        return -(long)ERROR_NOT_ENOUGH_MEMORY;
    }
    return fd;
}

long os_open(const char *path, unsigned flags)
{
    DWORD access = 0, disposition;
    HANDLE h;

    if (flags & MISER_OPEN_INPUT) {
        access |= GENERIC_READ;
    }
    if (flags & MISER_OPEN_OUTPUT) {
        access |= flags & MISER_OPEN_APPEND
                      ? FILE_APPEND_DATA | FILE_READ_ATTRIBUTES | SYNCHRONIZE : GENERIC_WRITE;
    }
    if (flags & MISER_OPEN_CREATE) {
        disposition = flags & MISER_OPEN_EXCLUSIVE ? CREATE_NEW
                      : flags & MISER_OPEN_TRUNCATE ? CREATE_ALWAYS : OPEN_ALWAYS;
    } else {
        disposition = flags & MISER_OPEN_TRUNCATE ? TRUNCATE_EXISTING : OPEN_EXISTING;
    }
    h = open_file(path, access, disposition);
    if (h == INVALID_HANDLE_VALUE) {
        return fail();
    }
    if (flags & MISER_OPEN_APPEND) {
        LARGE_INTEGER zero;

        zero.QuadPart = 0;
        SetFilePointerEx(h, zero, 0, FILE_END);
    }
    return new_descriptor(h, 0, 0);
}

/* GetTempPathW can itself be limited to MAX_PATH. Use its directory
 * search order, then pass the complete filename through wide_path. */
static long temporary_directory(char **name)
{
    static const char *const vars[] = {"TMP", "TEMP", "USERPROFILE"};
    size_t i;
    DWORD room, length;
    wchar_t *w;

    for (i = 0; i < sizeof vars / sizeof vars[0]; i++) {
        char *dir = os_getenv(vars[i]);

        if (dir && *dir) {
            *name = dir;
            return 0;
        }
        free(dir);
    }
    room = GetWindowsDirectoryW(0, 0);
    if (!room) {
        return fail();
    }
    w = malloc((size_t)room * sizeof *w);
    if (!w) {
        return os_no_memory();
    }
    length = GetWindowsDirectoryW(w, room);
    if (!length || length >= room) {
        long code = length ? -(long)ERROR_INSUFFICIENT_BUFFER : fail();

        free(w);
        return code;
    }
    *name = narrow(w);
    free(w);
    return *name ? 0 : os_no_memory();
}

long os_open_temporary_file(void)
{
    static const char hex[] = "0123456789abcdef";
    unsigned char id[16];
    char *directory, *name;
    size_t length;
    int attempt;
    long code = temporary_directory(&directory);

    if (code < 0) {
        return code;
    }
    length = strlen(directory);
    name = realloc(directory, length + 2 * sizeof id + 2);
    if (!name) {
        free(directory);
        return os_no_memory();
    }
    if (!strchr(OS_SEPARATORS, name[length - 1])) {
        name[length++] = '\\';
    }
    /* Create and request deletion in one call. No other opener needs
     * to share the file, even while it is mapped as an image. */
    for (attempt = 0; attempt < 16; attempt++) {
        wchar_t *path;
        HANDLE h;
        size_t i;

        code = os_random_bytes(id, sizeof id);
        if (code < 0) {
            break;
        }
        for (i = 0; i < sizeof id; i++) {
            name[length + 2 * i] = hex[id[i] >> 4];
            name[length + 2 * i + 1] = hex[id[i] & 15];
        }
        name[length + 2 * sizeof id] = 0;
        path = wide_path(name, 0);
        if (!path) {
            code = os_no_memory();
            break;
        }
        h = CreateFileW(path, GENERIC_READ | GENERIC_WRITE, 0, 0, CREATE_NEW,
                        FILE_ATTRIBUTE_TEMPORARY | FILE_FLAG_DELETE_ON_CLOSE, 0);
        code = h == INVALID_HANDLE_VALUE ? fail() : new_descriptor(h, 0, 1);
        free(path);
        if (code != -(long)ERROR_FILE_EXISTS) {
            break;
        }
    }
    free(name);
    return code;
}

/* Retire descriptor fd, which is above 2: free its slot and advance its
 * generation, holding its read stripe so that no concurrent nonblocking read
 * works on a closed, detached, or reused handle. With socket_only, retire
 * only a socket whose SOCKET is *h. Return whether the slot was retired,
 * with its handle in *h and its kind in *socket: the caller closes the
 * handle or hands it on. */
static int retire_descriptor(long fd, int socket_only, HANDLE *h, int *socket)
{
    SRWLOCK *lock = &fd_read_locks[(unsigned)fd & 63u];
    int retired = 0;

    AcquireSRWLockExclusive(lock);
    AcquireSRWLockExclusive(&tables);
    if (fd < nfiles && files[fd].used &&
        (!socket_only || (files[fd].socket && files[fd].handle == *h))) {
        *h = files[fd].handle;
        *socket = files[fd].socket;
        files[fd].used = 0;
        files[fd].handle = 0;
        files[fd].shutdown_read = 0;
        if (++files[fd].gen == 0) {
            files[fd].gen = 1;
        }
        retired = 1;
    }
    ReleaseSRWLockExclusive(&tables);
    ReleaseSRWLockExclusive(lock);
    return retired;
}

long os_close(long fd)
{
    HANDLE h = 0;
    int socket = 0;

    if (fd > 2) {
        if (!retire_descriptor(fd, 0, &h, &socket)) {
            SetLastError(ERROR_INVALID_HANDLE);
            return fail();
        }
        return socket ? (closesocket((SOCKET)h) == 0 ? 0 : -(long)WSAGetLastError())
                      : (CloseHandle(h) != 0 ? 0 : fail());
    }
    if (fd >= 0 && fd <= 2) {
        SRWLOCK *lock = &fd_read_locks[(unsigned)fd & 63u];

        AcquireSRWLockExclusive(lock);
        AcquireSRWLockExclusive(&tables);
        if (++std_gen[fd] == 0) {
            std_gen[fd] = 1;
        }
        ReleaseSRWLockExclusive(&tables);
        h = std_handle(fd);
        if (!h || h == INVALID_HANDLE_VALUE || !CloseHandle(h)) {
            long code = fail();

            ReleaseSRWLockExclusive(lock);
            return code;
        }
        SetStdHandle(fd == 0 ? STD_INPUT_HANDLE : fd == 1 ? STD_OUTPUT_HANDLE : STD_ERROR_HANDLE, 0);
        ReleaseSRWLockExclusive(lock);
        return 0;
    }
    SetLastError(ERROR_INVALID_HANDLE);
    return fail();
}

/* A console is written and read in UTF-16 with WriteConsoleW and
 * ReadConsoleW, so Unicode works in a terminal; anything else is a byte
 * stream. */

/* Bytes of an unfinished UTF-8 sequence held back from each console,
 * which threads write in turn. */
static char held[3][4];
static size_t held_count[3];
static SRWLOCK console_out = SRWLOCK_INIT;

/* Return the number of bytes at the end of s[0..n) that begin a UTF-8
 * sequence they do not finish. */
static size_t unfinished(const unsigned char *s, size_t n)
{
    size_t i = n;

    while (i > 0 && n - i < 3 && (s[i - 1] & 0xC0) == 0x80) {
        i--;
    }
    if (i > 0) {
        unsigned lead = s[i - 1];
        size_t length = lead >= 0xF0 ? 4 : lead >= 0xE0 ? 3 : lead >= 0xC0 ? 2 : 1;

        if (length > n - i + 1) {
            return n - i + 1;
        }
    }
    return 0;
}

static long write_console(HANDLE h, long fd, const char *s, size_t bytes)
{
    enum { CHUNK = 1024 };
    char chunk[CHUNK + 4];
    wchar_t wide[CHUNK + 4];
    size_t done = 0;

    while (done < bytes) {
        size_t n = held_count[fd];
        size_t take = bytes - done < CHUNK ? bytes - done : CHUNK;
        size_t keep;
        int count;
        DWORD written;

        memcpy(chunk, held[fd], n);
        memcpy(chunk + n, s + done, take);
        done += take;
        n += take;
        keep = unfinished((const unsigned char *)chunk, n);
        n -= keep;
        memcpy(held[fd], chunk + n, keep);
        held_count[fd] = keep;
        count = n ? MultiByteToWideChar(CP_UTF8, 0, chunk, (int)n, wide, CHUNK + 4) : 0;
        if (count > 0 && !WriteConsoleW(h, wide, (DWORD)count, &written, 0)) {
            return fail();
        }
    }
    return (long)bytes;
}

long os_write(long fd, const void *buf, size_t bytes)
{
    SOCKET s = socket_of(fd);
    HANDLE h = s == INVALID_SOCKET ? handle_of(fd) : 0;
    const char *at = buf;
    size_t done = 0;
    DWORD mode;

    if (s == INVALID_SOCKET && !h) {
        return fail();
    }
    /* A long, which returns the count, has 32 bits on Windows. */
    bytes = bytes > LONG_MAX ? LONG_MAX : bytes;
    while (s != INVALID_SOCKET && done < bytes) {
        int n = send(s, at + done, (int)(bytes - done), 0);

        if (n < 0) {
            return done > 0 ? (long)done : -(long)WSAGetLastError();
        }
        done += (size_t)n;
    }
    if (s != INVALID_SOCKET) {
        return (long)done;
    }
    if (fd <= 2 && GetConsoleMode(h, &mode)) {
        long n;

        AcquireSRWLockExclusive(&console_out);
        n = write_console(h, fd, at, bytes);
        ReleaseSRWLockExclusive(&console_out);
        return n;
    }
    while (done < bytes) {
        DWORD n;
        DWORD want = bytes - done > 0x40000000 ? 0x40000000 : (DWORD)(bytes - done);

        if (!WriteFile(h, at + done, want, &n, 0)) {
            return done > 0 ? (long)done : fail();
        }
        done += n;
    }
    return (long)done;
}

/* Signaled by Ctrl-C, after the interrupt handler has run, to end a
 * wait of the thread that takes Ctrl-C. That thread alone waits for
 * it, since a wait resets it. */
static HANDLE interrupted;
static DWORD interrupted_thread;

/* The event that ends the calling thread's waits for Ctrl-C, or 0. */
static HANDLE my_interrupt(void)
{
    return GetCurrentThreadId() == interrupted_thread ? interrupted : 0;
}

/* WTF-8 read from the console and not yet returned, and a high
 * surrogate read without the low one that the next read brings. */
static char typed[4096];
static size_t typed_start, typed_end;
static wchar_t held_high;
static SRWLOCK console_in = SRWLOCK_INIT;

static long read_console(HANDLE h, void *buf, size_t bytes)
{
    size_t count;
    DWORD n;

    /* A read that brings only a high surrogate is held, and read again. */
    while (typed_start == typed_end) {
        wchar_t units[1025];
        DWORD start = held_high ? 1 : 0;

        units[0] = held_high;
        if (!ReadConsoleW(h, units + start, 1024, &n, 0)) {
            return fail();
        }
        /* Ctrl-C returns nothing, perhaps before the system's thread for
         * it has run the handler, so wait for that, and Ctrl-Z at the
         * start of a line ends the input. */
        if (n == 0) {
            if (my_interrupt()) {
                WaitForSingleObject(my_interrupt(), 100);
            }
            return -(long)ERROR_OPERATION_ABORTED;
        }
        if (!start && units[0] == 26) {
            return 0;
        }
        n += start;
        held_high = 0;
        if (units[n - 1] >= 0xD800 && units[n - 1] < 0xDC00) {
            held_high = units[--n];
        }
        typed_start = 0;
        typed_end = to_wtf8(units, n, typed);
    }
    count = typed_end - typed_start < bytes ? typed_end - typed_start : bytes;
    memcpy(buf, typed + typed_start, count);
    typed_start += count;
    return (long)count;
}

long os_read(long fd, void *buf, size_t bytes)
{
    SOCKET s = socket_of(fd);
    HANDLE h = s == INVALID_SOCKET ? handle_of(fd) : 0;
    DWORD mode;
    DWORD n;
    long count;

    if (s == INVALID_SOCKET && !h) {
        return fail();
    }
    if (s != INVALID_SOCKET) {
        int got;

        if (socket_shutdown_read(fd)) {
            return 0;
        }
        got = recv(s, buf, bytes > INT_MAX ? INT_MAX : (int)bytes, 0);
        return got < 0 ? -(long)WSAGetLastError() : got;
    }
    if (fd != 0 || !GetConsoleMode(h, &mode)) {
        DWORD want = bytes > 0x40000000 ? 0x40000000 : (DWORD)bytes;

        if (!ReadFile(h, buf, want, &n, 0)) {
            return GetLastError() == ERROR_BROKEN_PIPE ? 0 : fail();
        }
        return (long)n;
    }
    AcquireSRWLockExclusive(&console_in);
    count = read_console(h, buf, bytes);
    ReleaseSRWLockExclusive(&console_in);
    return count;
}

int64_t os_seek(long fd, int64_t offset, int whence)
{
    HANDLE h = handle_of(fd);
    LARGE_INTEGER to, at;

    to.QuadPart = offset;
    /* SetFilePointerEx can succeed on a pipe or console, which has no position. */
    if (h && GetFileType(h) != FILE_TYPE_DISK) {
        SetLastError(ERROR_SEEK_ON_DEVICE);
        return fail();
    }
    if (!h || !SetFilePointerEx(h, to, &at, whence == 0 ? FILE_BEGIN
                                            : whence == 1 ? FILE_CURRENT : FILE_END)) {
        return fail();
    }
    return at.QuadPart;
}

int64_t os_file_size(long fd)
{
    HANDLE h = handle_of(fd);
    LARGE_INTEGER size;

    return h && GetFileSizeEx(h, &size) ? size.QuadPart : fail();
}

int os_terminal(long fd)
{
    HANDLE h = handle_of(fd);
    DWORD mode;

    return h && GetConsoleMode(h, &mode);
}

int os_read_file(long fd, uint64_t offset, void *buf, size_t bytes)
{
    HANDLE h = handle_of(fd);
    char *at = buf;

    if (!h) {
        return -1;
    }
    while (bytes > 0) {
        OVERLAPPED where;
        DWORD n = 0;
        DWORD want = bytes > 0x40000000 ? 0x40000000 : (DWORD)bytes;

        memset(&where, 0, sizeof where);
        where.Offset = (DWORD)offset;
        where.OffsetHigh = (DWORD)(offset >> 32);
        if (!ReadFile(h, at, want, &n, &where) || n == 0) {
            return -1;
        }
        at += n;
        offset += n;
        bytes -= n;
    }
    return 0;
}

void *os_map_file(long fd, uint64_t offset, size_t bytes, void *want)
{
    HANDLE file = handle_of(fd);
    HANDLE map = file ? CreateFileMappingW(file, 0, PAGE_WRITECOPY, 0, 0, 0) : 0;
    void *p = 0;

    if (map) {
        DWORD high = (DWORD)(offset >> 32);
        DWORD low = (DWORD)offset;

        p = MapViewOfFileEx(map, FILE_MAP_COPY, high, low, bytes, want);
        if (!p && want) {
            p = MapViewOfFileEx(map, FILE_MAP_COPY, high, low, bytes, 0);
        }
        CloseHandle(map);
    }
    return p;
}

void os_unmap_file(void *p, size_t bytes)
{
    (void)bytes;
    UnmapViewOfFile(p);
}

int os_mapping_needs_fd(long fd)
{
    int keep;

    /* Don't trigger delete-on-close while the image can still page in. */
    AcquireSRWLockShared(&tables);
    keep = fd > 2 && fd < nfiles && files[fd].used && files[fd].delete_on_close;
    ReleaseSRWLockShared(&tables);
    return keep;
}

size_t os_map_alignment(void)
{
    /* Views start at multiples of the allocation granularity. */
    return 65536;
}

/* Files by name. */

/* Seconds from 1601, where FILETIME starts, to 1970. */
#define FILETIME_UNIX_SECONDS INT64_C(11644473600)

static int64_t filetime_seconds(FILETIME t)
{
    return (int64_t)(((uint64_t)t.dwHighDateTime << 32 | t.dwLowDateTime) / 10000000) -
           FILETIME_UNIX_SECONDS;
}

long os_stat(const char *path, struct os_stat *st)
{
    wchar_t *w = wide_path(path, 0);
    /* Opening the file follows links, as stat does on POSIX. */
    HANDLE h = w ? CreateFileW(w, 0, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, 0,
                               OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0)
                 : INVALID_HANDLE_VALUE;
    long code = !w ? os_no_memory() : h == INVALID_HANDLE_VALUE ? fail() : 0;
    BY_HANDLE_FILE_INFORMATION info;
    WIN32_FIND_DATAW entry;
    HANDLE find;

    memset(&info, 0, sizeof info);
    if (h != INVALID_HANDLE_VALUE) {
        code = GetFileInformationByHandle(h, &info) ? 0 : fail();
        CloseHandle(h);
    } else if (code == -(long)ERROR_SHARING_VIOLATION || code == -(long)ERROR_ACCESS_DENIED) {
        /* A file that no one may open, such as the page file, is
         * described by its directory entry. */
        find = FindFirstFileW(w, &entry);
        if (find != INVALID_HANDLE_VALUE) {
            FindClose(find);
            info.dwFileAttributes = entry.dwFileAttributes;
            info.nFileSizeHigh = entry.nFileSizeHigh;
            info.nFileSizeLow = entry.nFileSizeLow;
            info.ftLastWriteTime = entry.ftLastWriteTime;
            code = 0;
        }
    }
    free(w);
    if (code == 0) {
        st->kind = info.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY ? 1
                   : info.dwFileAttributes & FILE_ATTRIBUTE_DEVICE ? 2 : 0;
        st->size = (int64_t)((uint64_t)info.nFileSizeHigh << 32 | info.nFileSizeLow);
        st->modified = filetime_seconds(info.ftLastWriteTime);
    }
    return code;
}

/* Apply the function to the name, then free it. */
static long by_name(BOOL (WINAPI *f)(LPCWSTR), wchar_t *w)
{
    long code = !w ? os_no_memory() : f(w) ? 0 : fail();

    free(w);
    return code;
}

static BOOL WINAPI create_directory(LPCWSTR path)
{
    return CreateDirectoryW(path, 0);
}

long os_delete_file(const char *path)
{
    return by_name(DeleteFileW, wide_path(path, 0));
}

/* Windows runs a file for its name, not for a mode of the file. */
static BOOL WINAPI file_exists(LPCWSTR path)
{
    return GetFileAttributesW(path) != INVALID_FILE_ATTRIBUTES;
}

long os_make_executable(const char *path)
{
    return by_name(file_exists, wide_path(path, 0));
}

long os_make_directory(const char *path)
{
    /* CreateDirectoryW reserves room for an 8.3 file name. */
    return by_name(create_directory, wide_path(path, 12));
}

long os_delete_directory(const char *path)
{
    return by_name(RemoveDirectoryW, wide_path(path, 0));
}

/* Whether a file with the attributes and reparse tag is a link: a
 * symbolic link, a junction, or another reparse point that stands for
 * another name. Other reparse points, such as a file kept in the cloud,
 * are the files they seem to be. */
static int is_link(DWORD attributes, DWORD tag)
{
    return (attributes & FILE_ATTRIBUTE_REPARSE_POINT) && IsReparseTagNameSurrogate(tag);
}

/* The parts of the native API that open a file by its name in an open
 * directory, which never looks up the directory's own name again. */
typedef struct {
    USHORT length;
    USHORT room;
    PWSTR buffer;
} nt_string;

typedef struct {
    ULONG length;
    HANDLE root;
    nt_string *name;
    ULONG attributes;
    PVOID security;
    PVOID quality;
} nt_object;

typedef struct {
    union {
        LONG status;
        PVOID pointer;
    } u;
    ULONG_PTR information;
} nt_status_block;

typedef LONG(NTAPI *nt_create_file)(PHANDLE, ACCESS_MASK, nt_object *, nt_status_block *,
                                    PLARGE_INTEGER, ULONG, ULONG, ULONG, ULONG, PVOID, ULONG);
typedef ULONG(NTAPI *nt_status_to_error)(LONG);

#define NT_FILE_OPEN 1
#define NT_DIRECTORY_FILE 0x1
#define NT_SYNCHRONOUS_IO_NONALERT 0x20
#define NT_OPEN_FOR_BACKUP_INTENT 0x4000
#define NT_OPEN_REPARSE_POINT 0x200000
#define NT_CASE_INSENSITIVE 0x40
#define NT_DONT_REPARSE 0x1000

/* What a file opened to be deleted is opened for: to delete it and read
 * its attributes, and for a directory, to list it, as long as a file
 * that may not be read can still be deleted. While it is open no one
 * else can delete or rename it. */
#define DELETE_ACCESS (DELETE | FILE_READ_ATTRIBUTES | SYNCHRONIZE)
#define DELETE_SHARING (FILE_SHARE_READ | FILE_SHARE_WRITE)

/* Open the entry name of the directory open as parent, without
 * following it if it is a link. */
static HANDLE open_child(HANDLE parent, const wchar_t *name, DWORD access)
{
    static nt_create_file create;
    static nt_status_to_error to_error;
    static ULONG dont_reparse = NT_DONT_REPARSE;
    HMODULE nt = GetModuleHandleW(L"ntdll.dll");
    nt_string string;
    nt_object object;
    nt_status_block block;
    HANDLE h = INVALID_HANDLE_VALUE;
    LONG status;
    FARPROC f;

    if (!create && nt) {
        f = GetProcAddress(nt, "NtCreateFile");
        memcpy(&create, &f, sizeof create);
        f = GetProcAddress(nt, "RtlNtStatusToDosError");
        memcpy(&to_error, &f, sizeof to_error);
    }
    if (!create || !to_error) {
        SetLastError(ERROR_PROC_NOT_FOUND);
        return INVALID_HANDLE_VALUE;
    }
    string.length = (USHORT)(wcslen(name) * sizeof *name);
    string.room = string.length;
    string.buffer = (PWSTR)name;
    for (;;) {
        memset(&object, 0, sizeof object);
        object.length = sizeof object;
        object.root = parent;
        object.name = &string;
        /* Systems before Windows 10 1703 reject OBJ_DONT_REPARSE. */
        object.attributes = NT_CASE_INSENSITIVE | dont_reparse;
        status = create(&h, access, &object, &block, 0, 0, DELETE_SHARING, NT_FILE_OPEN,
                        NT_SYNCHRONOUS_IO_NONALERT | NT_OPEN_FOR_BACKUP_INTENT |
                            NT_OPEN_REPARSE_POINT,
                        0, 0);
        if (status == (LONG)0xC000000DL && dont_reparse) {
            dont_reparse = 0;
            continue;
        }
        break;
    }
    if (status < 0) {
        SetLastError(to_error(status));
        return INVALID_HANDLE_VALUE;
    }
    return h;
}

/* Open the file at path, or the entry name of the directory open as
 * parent, to delete it, and set *info to its attributes and reparse
 * tag. */
static HANDLE open_entry(HANDLE parent, const wchar_t *name, FILE_ATTRIBUTE_TAG_INFO *info)
{
    DWORD flags = FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT;
    HANDLE h = parent ? open_child(parent, name, DELETE_ACCESS | FILE_LIST_DIRECTORY)
                      : CreateFileW(name, DELETE_ACCESS | FILE_LIST_DIRECTORY, DELETE_SHARING, 0,
                                    OPEN_EXISTING, flags, 0);

    if (h == INVALID_HANDLE_VALUE &&
        (GetLastError() == ERROR_ACCESS_DENIED || GetLastError() == ERROR_SHARING_VIOLATION)) {
        h = parent ? open_child(parent, name, DELETE_ACCESS)
                   : CreateFileW(name, DELETE_ACCESS, DELETE_SHARING, 0, OPEN_EXISTING, flags, 0);
    }
    if (h != INVALID_HANDLE_VALUE &&
        !GetFileInformationByHandleEx(h, FileAttributeTagInfo, info, sizeof *info)) {
        DWORD e = GetLastError();

        CloseHandle(h);
        SetLastError(e);
        h = INVALID_HANDLE_VALUE;
    }
    return h;
}

/* Delete the file open as h, which has the attributes. Its name goes at
 * once, even if others have it open, and even if it is read-only; where
 * the file system cannot do that, it goes when the last handle to it is
 * closed, made writable first if it is read-only and not a link, as
 * Windows deletes no read-only file. */
static long remove_open(HANDLE h, DWORD attributes, int link)
{
    FILE_DISPOSITION_INFO_EX now;
    FILE_DISPOSITION_INFO later;
    FILE_BASIC_INFO basic;
    HANDLE writer;
    DWORD e;

    now.Flags = FILE_DISPOSITION_FLAG_DELETE | FILE_DISPOSITION_FLAG_POSIX_SEMANTICS |
                FILE_DISPOSITION_FLAG_IGNORE_READONLY_ATTRIBUTE;
    if (SetFileInformationByHandle(h, FileDispositionInfoEx, &now, sizeof now)) {
        return 0;
    }
    e = GetLastError();
    if (e != ERROR_INVALID_PARAMETER && e != ERROR_INVALID_FUNCTION && e != ERROR_NOT_SUPPORTED) {
        return -(long)e;
    }
    if (!link && (attributes & FILE_ATTRIBUTE_READONLY)) {
        writer = ReOpenFile(h, FILE_WRITE_ATTRIBUTES | SYNCHRONIZE,
                            DELETE_SHARING | FILE_SHARE_DELETE,
                            FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT);
        memset(&basic, 0, sizeof basic);
        basic.FileAttributes = attributes & ~(DWORD)FILE_ATTRIBUTE_READONLY;
        basic.FileAttributes = basic.FileAttributes ? basic.FileAttributes : FILE_ATTRIBUTE_NORMAL;
        if (writer == INVALID_HANDLE_VALUE ||
            !SetFileInformationByHandle(writer, FileBasicInfo, &basic, sizeof basic)) {
            e = GetLastError();
            if (writer != INVALID_HANDLE_VALUE) {
                CloseHandle(writer);
            }
            return -(long)e;
        }
        CloseHandle(writer);
    }
    later.DeleteFile = TRUE;
    return SetFileInformationByHandle(h, FileDispositionInfo, &later, sizeof later) ? 0 : fail();
}

static long delete_entry(HANDLE parent, const wchar_t *name);

/* Delete everything in the directory open as h, without following
 * links. The names are read through the handle, all of them before any
 * is deleted, since a directory changed while it is read may not list
 * every name, and each is opened in the directory through the handle. */
static long empty_directory(HANDLE h)
{
    char **names = 0;
    size_t n = 0, room = 0, i;
    union {
        FILE_FULL_DIR_INFO info;
        unsigned char bytes[65536];
    } *buffer = malloc(sizeof *buffer);
    long code = buffer ? 0 : -(long)ERROR_NOT_ENOUGH_MEMORY;

    while (!code) {
        FILE_FULL_DIR_INFO *e = &buffer->info;

        if (!GetFileInformationByHandleEx(h, FileFullDirectoryInfo, buffer, sizeof *buffer)) {
            code = GetLastError() == ERROR_NO_MORE_FILES ? 1 : fail();
            break;
        }
        for (;;) {
            size_t units = e->FileNameLength / sizeof(wchar_t);
            wchar_t *w = malloc((units + 1) * sizeof *w);

            if (!w) {
                code = -(long)ERROR_NOT_ENOUGH_MEMORY;
                break;
            }
            memcpy(w, e->FileName, units * sizeof *w);
            w[units] = 0;
            if (wcscmp(w, L".") == 0 || wcscmp(w, L"..") == 0) {
                free(w);
            } else if (os_add_string(&names, &n, &room, (char *)w) != 0) {
                code = -(long)ERROR_NOT_ENOUGH_MEMORY;
                break;
            }
            if (!e->NextEntryOffset) {
                break;
            }
            e = (FILE_FULL_DIR_INFO *)((unsigned char *)e + e->NextEntryOffset);
        }
    }
    code = code == 1 ? 0 : code;
    free(buffer);
    for (i = 0; i < n && !code; i++) {
        code = delete_entry(h, (wchar_t *)names[i]);
    }
    os_free_strings(names, n);
    return code;
}

/* Delete the file at path, or the entry name of the directory open as
 * parent: a directory with everything in it, or anything else, links
 * included, by itself. The file at path must be a directory that is not
 * a link. */
static long delete_entry(HANDLE parent, const wchar_t *name)
{
    FILE_ATTRIBUTE_TAG_INFO info;
    HANDLE h = open_entry(parent, name, &info);
    long code = h != INVALID_HANDLE_VALUE ? 0 : fail();
    int link = !code && is_link(info.FileAttributes, info.ReparseTag);
    int directory = !code && !link && (info.FileAttributes & FILE_ATTRIBUTE_DIRECTORY);

    if (!code && !parent && !directory) {
        code = -(long)ERROR_DIRECTORY;
    }
    if (!code && directory) {
        code = empty_directory(h);
    }
    if (!code) {
        code = remove_open(h, info.FileAttributes, link);
    }
    if (h != INVALID_HANDLE_VALUE) {
        CloseHandle(h);
    }
    return code;
}

long os_delete_tree(const char *path)
{
    wchar_t *w = wide_path(path, 0);
    size_t n = w ? wcslen(w) : 0;
    long code;

    if (!w) {
        return os_no_memory();
    }
    /* A final separator would make the system follow a link. */
    while (n > 1 && (w[n - 1] == L'\\' || w[n - 1] == L'/') && w[n - 2] != L':') {
        w[--n] = 0;
    }
    code = delete_entry(0, w);
    free(w);
    return code;
}

long os_set_current_directory(const char *path)
{
    return by_name(SetCurrentDirectoryW, wide(path));
}

long os_rename_file(const char *from, const char *to)
{
    wchar_t *a = wide_path(from, 0);
    wchar_t *b = wide_path(to, 0);
    long code = !a || !b ? os_no_memory()
                : MoveFileExW(a, b, MOVEFILE_REPLACE_EXISTING) ? 0 : fail();

    free(a);
    free(b);
    return code;
}

static long check_regular_source(const wchar_t *a)
{
    DWORD attr = GetFileAttributesW(a);

    if (attr == INVALID_FILE_ATTRIBUTES) {
        return fail();
    }
    if (attr & (FILE_ATTRIBUTE_DIRECTORY | FILE_ATTRIBUTE_REPARSE_POINT)) {
        return -(long)ERROR_ACCESS_DENIED;
    }
    return 0;
}

static volatile LONG replace_backup_seq;

static const wchar_t replace_prefix[] = L".miser-bak.";
/* The prefix, the process ID, a dot, and the sequence number. */
#define REPLACE_PREFIX_LENGTH (sizeof replace_prefix / sizeof *replace_prefix - 1)
#define REPLACE_BACKUP_MAX (REPLACE_PREFIX_LENGTH + 10 + 1 + 10)

static wchar_t *append_ulong_w(wchar_t *p, unsigned long v)
{
    wchar_t tmp[32];
    size_t n = 0;

    do {
        tmp[n++] = (wchar_t)(L'0' + (v % 10u));
        v /= 10u;
    } while (v > 0);
    while (n > 0) {
        *p++ = tmp[--n];
    }
    *p = 0;
    return p;
}

/* Keep the drive and directory, but not the target's last component:
 * it may already be as long as the file system permits. */
static long make_replace_backup_name(const wchar_t *target, wchar_t **name)
{
    size_t directory = 0, i;
    wchar_t *backup, *sequence;
    long code = -(long)ERROR_FILE_EXISTS;
    int attempt;

    for (i = 0; target[i]; i++) {
        if (target[i] == L'\\' || target[i] == L'/' || (i == 1 && target[i] == L':')) {
            directory = i + 1;
        }
    }
    backup = malloc((directory + REPLACE_BACKUP_MAX + 1) * sizeof *backup);
    if (!backup) {
        return os_no_memory();
    }
    memcpy(backup, target, directory * sizeof *backup);
    memcpy(backup + directory, replace_prefix, sizeof replace_prefix);
    sequence = append_ulong_w(backup + directory + REPLACE_PREFIX_LENGTH, GetCurrentProcessId());
    *sequence++ = L'.';
    for (attempt = 0; attempt < 16; attempt++) {
        append_ulong_w(sequence, (unsigned long)InterlockedIncrement(&replace_backup_seq));
        if (GetFileAttributesW(backup) == INVALID_FILE_ATTRIBUTES) {
            code = fail();
            if (code == -(long)ERROR_FILE_NOT_FOUND) {
                *name = backup;
                return 0;
            }
            break;
        }
    }
    free(backup);
    return code;
}

static long replace_with_backup(const wchar_t *a, const wchar_t *b)
{
    wchar_t *backup;
    long code = make_replace_backup_name(b, &backup);

    if (code) {
        return code;
    }
    if (ReplaceFileW(b, a, backup, 0, 0, 0)) {
        DeleteFileW(backup);
        code = 0;
    } else {
        DWORD err = GetLastError();

        /* If ReplaceFileW failed mid-swap (e.g. ERROR_UNABLE_TO_MOVE_REPLACEMENT),
         * restore the original target from its backup so neither file is lost. */
        if (GetFileAttributesW(b) == INVALID_FILE_ATTRIBUTES &&
            GetFileAttributesW(backup) != INVALID_FILE_ATTRIBUTES) {
            MoveFileExW(backup, b, 0);
        }
        code = -(long)err;
    }
    free(backup);
    return code;
}

long os_replace_file(const char *from, const char *to)
{
    wchar_t *a = wide_path(from, 0);
    wchar_t *b = wide_path(to, REPLACE_BACKUP_MAX);
    long code;

    if (!a || !b) {
        code = os_no_memory();
    } else if ((code = check_regular_source(a)) != 0) {
        /* Reject missing, directory, or symlink/reparse-point sources. */
    } else {
        code = replace_with_backup(a, b);
        /* If the target did not yet exist, install atomically on the same
         * volume; if a concurrent creator appeared first, retry ReplaceFileW. */
        if (code == -(long)ERROR_FILE_NOT_FOUND &&
            GetFileAttributesW(b) == INVALID_FILE_ATTRIBUTES &&
            GetLastError() == ERROR_FILE_NOT_FOUND) {
            if (MoveFileExW(a, b, 0)) {
                code = 0;
            } else if (GetLastError() == ERROR_ALREADY_EXISTS) {
                code = replace_with_backup(a, b);
            } else {
                code = fail();
            }
        }
    }
    free(a);
    free(b);
    return code;
}

long os_install_file(const char *from, const char *to)
{
    wchar_t *a = wide_path(from, 0);
    wchar_t *b = wide_path(to, 0);
    long code;

    if (!a || !b) {
        code = os_no_memory();
    } else if ((code = check_regular_source(a)) != 0) {
        /* Reject missing, directory, or symlink/reparse-point sources. */
    } else {
        /* MoveFileExW with flags 0 performs a same-volume atomic move and fails
         * with ERROR_ALREADY_EXISTS if target exists or ERROR_NOT_SAME_DEVICE
         * across volumes, leaving both source and target untouched. */
        code = MoveFileExW(a, b, 0) ? 0 : fail();
    }
    free(a);
    free(b);
    return code;
}

long os_list_directory(const char *path, char ***names, size_t *count)
{
    size_t length = strlen(path);
    char *pattern = malloc(length + 3);
    const char *suffix;
    wchar_t *w;
    WIN32_FIND_DATAW entry;
    HANDLE find;
    char **list = 0;
    size_t n = 0, capacity = 0;
    long status = 0;

    if (!pattern) {
        return -(long)ERROR_NOT_ENOUGH_MEMORY;
    }
    memcpy(pattern, path, length);
    suffix = length && strchr("/\\:", path[length - 1]) ? "*" : "\\*";
    memcpy(pattern + length, suffix, strlen(suffix) + 1);
    w = wide_path(pattern, 0);
    free(pattern);
    find = w ? FindFirstFileW(w, &entry) : INVALID_HANDLE_VALUE;
    status = !w ? os_no_memory() : find != INVALID_HANDLE_VALUE ? 0
             : GetLastError() == ERROR_FILE_NOT_FOUND ? 1 : fail();
    free(w);
    while (status == 0) {
        if (wcscmp(entry.cFileName, L".") != 0 && wcscmp(entry.cFileName, L"..") != 0 &&
            os_add_string(&list, &n, &capacity, narrow(entry.cFileName)) != 0) {
            status = -(long)ERROR_NOT_ENOUGH_MEMORY;
            break;
        }
        if (!FindNextFileW(find, &entry)) {
            status = GetLastError() == ERROR_NO_MORE_FILES ? 1 : fail();
        }
    }
    if (find != INVALID_HANDLE_VALUE) {
        FindClose(find);
    }
    if (status < 0) {
        os_free_strings(list, n);
        return status;
    }
    *names = list;
    *count = n;
    return 0;
}

long os_current_directory(char **name)
{
    DWORD n = GetCurrentDirectoryW(0, 0);
    wchar_t *w = n ? malloc(n * sizeof *w) : 0;
    long code = !n ? fail() : !w ? -(long)ERROR_NOT_ENOUGH_MEMORY
                : GetCurrentDirectoryW(n, w) ? 0 : fail();

    if (code == 0) {
        *name = narrow(w);
        code = *name ? 0 : -(long)ERROR_NOT_ENOUGH_MEMORY;
    }
    free(w);
    return code;
}

long os_truename(const char *path, char **name)
{
    wchar_t *w = wide_path(path, 0);
    HANDLE h = w ? CreateFileW(w, 0, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, 0,
                               OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0)
                 : INVALID_HANDLE_VALUE;
    DWORD n = h != INVALID_HANDLE_VALUE ? GetFinalPathNameByHandleW(h, 0, 0, 0) : 0;
    wchar_t *full = n ? malloc((n + 1) * sizeof *full) : 0;
    long code = !w ? os_no_memory() : !n ? fail() : !full ? os_no_memory()
                : GetFinalPathNameByHandleW(h, full, n + 1, 0) ? 0 : fail();

    if (code == 0) {
        /* Drop the \\?\ prefix, keeping a UNC name's leading \\. */
        wchar_t *at = full;

        if (wcsncmp(at, L"\\\\?\\UNC\\", 8) == 0) {
            at += 6;
            at[0] = L'\\';
        } else if (wcsncmp(at, L"\\\\?\\", 4) == 0) {
            at += 4;
        }
        *name = narrow(at);
        code = *name ? 0 : -(long)ERROR_NOT_ENOUGH_MEMORY;
    }
    if (h != INVALID_HANDLE_VALUE) {
        CloseHandle(h);
    }
    free(full);
    free(w);
    return code;
}

/* Time. */

int64_t os_unix_time(void)
{
    FILETIME now;

    GetSystemTimeAsFileTime(&now);
    return filetime_seconds(now);
}

int64_t os_unix_time_microseconds(void)
{
    FILETIME now;
    uint64_t ticks;

    GetSystemTimeAsFileTime(&now);
    ticks = ((uint64_t)now.dwHighDateTime << 32) | now.dwLowDateTime;
    return (int64_t)(ticks / 10) - FILETIME_UNIX_SECONDS * INT64_C(1000000);
}

long os_time_zone(int64_t time, int64_t *seconds_west, int *dst)
{
    /* A FILETIME counts 100 ns from 1601 to about the year 30000. */
    int in_range = time >= -FILETIME_UNIX_SECONDS && time < INT64_C(900000000000);
    uint64_t ticks = in_range ? (uint64_t)(time + FILETIME_UNIX_SECONDS) * 10000000 : 0;
    TIME_ZONE_INFORMATION zone;
    FILETIME utc, local;
    SYSTEMTIME utc_parts, local_parts;
    USHORT year;
    int tries;

    utc.dwLowDateTime = (DWORD)ticks;
    utc.dwHighDateTime = (DWORD)(ticks >> 32);
    if (!in_range) {
        return -(long)ERROR_INVALID_PARAMETER;
    }
    if (!FileTimeToSystemTime(&utc, &utc_parts)) {
        return fail();
    }
    /* The zone's rules for the year of the time, which can differ from
     * this year's, give its local time and its standard offset; near New
     * Year, the year is the local one. */
    year = utc_parts.wYear;
    for (tries = 0; tries < 2; tries++) {
        if (!GetTimeZoneInformationForYear(year, 0, &zone) ||
            !SystemTimeToTzSpecificLocalTime(&zone, &utc_parts, &local_parts) ||
            !SystemTimeToFileTime(&local_parts, &local)) {
            return fail();
        }
        if (local_parts.wYear == year) {
            break;
        }
        year = local_parts.wYear;
    }
    *seconds_west = filetime_seconds(utc) - filetime_seconds(local);
    *dst = *seconds_west != (int64_t)(zone.Bias + zone.StandardBias) * 60;
    return 0;
}

int64_t os_real_time(void)
{
    static LARGE_INTEGER frequency;
    LARGE_INTEGER count;

    if (!frequency.QuadPart) {
        QueryPerformanceFrequency(&frequency);
    }
    QueryPerformanceCounter(&count);
    return count.QuadPart / frequency.QuadPart * 1000000 +
           count.QuadPart % frequency.QuadPart * 1000000 / frequency.QuadPart;
}

int64_t os_run_time(void)
{
    FILETIME created, exited, kernel, user;

    GetProcessTimes(GetCurrentProcess(), &created, &exited, &kernel, &user);
    return (int64_t)((((uint64_t)kernel.dwHighDateTime << 32 | kernel.dwLowDateTime) +
                      ((uint64_t)user.dwHighDateTime << 32 | user.dwLowDateTime)) / 10);
}

size_t os_memory(void)
{
    MEMORYSTATUSEX status;

    status.dwLength = sizeof status;
    if (GlobalMemoryStatusEx(&status) && status.ullTotalPhys > 0) {
        return status.ullTotalPhys > SIZE_MAX ? SIZE_MAX : (size_t)status.ullTotalPhys;
    }
    return (size_t)1 << 30;
}

void os_sleep(int64_t microseconds)
{
    int64_t ms = (microseconds + 999) / 1000;
    DWORD wait = ms > 0x7FFFFFFE ? 0x7FFFFFFE : (DWORD)ms;

    if (my_interrupt()) {
        WaitForSingleObject(my_interrupt(), wait);
    } else {
        Sleep(wait);
    }
}

/* Other processes. */

/* The processes that os_spawn started and os_wait has not seen end. */
static struct child {
    DWORD id;
    HANDLE process;
} *children;
static size_t nchildren, children_room;

/* Make room in the table for one more child; the caller holds the
 * tables lock. Return 0 if memory runs out. */
static int child_room(void)
{
    struct child *grown;

    if (nchildren < children_room) {
        return 1;
    }
    grown = realloc(children, (2 * children_room + 8) * sizeof *grown);
    if (!grown) {
        return 0;
    }
    children = grown;
    children_room = 2 * children_room + 8;
    return 1;
}

/* The child with the id; the caller holds the tables lock. */
static struct child *find_child(long pid)
{
    size_t i;

    for (i = 0; i < nchildren; i++) {
        if (children[i].id == (DWORD)pid) {
            return &children[i];
        }
    }
    return 0;
}

/* Append arg to the command line at out, quoted if it must be, so that
 * the C runtime's parser reads it back as one argument; return the end. */
static char *quote(char *out, const char *arg)
{
    if (*arg && !strpbrk(arg, " \t\n\v\"")) {
        size_t n = strlen(arg);

        memcpy(out, arg, n);
        return out + n;
    }
    *out++ = '"';
    for (;; arg++) {
        size_t slashes = 0;

        while (*arg == '\\') {
            slashes++;
            arg++;
        }
        /* Backslashes are literal except before a quote, the closing
         * one included, where each pair stands for one. */
        if (!*arg || *arg == '"') {
            slashes = 2 * slashes + (*arg == '"');
        }
        memset(out, '\\', slashes);
        out += slashes;
        if (!*arg) {
            break;
        }
        *out++ = *arg;
    }
    *out++ = '"';
    return out;
}

/* The command line for argv, or for the shell running argv[0]. */
static wchar_t *command_line(char **argv, int shell)
{
    size_t size = 32, i;
    char *line, *at;
    wchar_t *w;

    for (i = 0; argv[i]; i++) {
        size += 2 * strlen(argv[i]) + 3;
    }
    line = malloc(size);
    if (!line) {
        return 0;
    }
    if (shell) {
        /* With /s, cmd runs what is between the outer quotes as it is. */
        snprintf(line, size, "cmd.exe /d /s /c \"%s\"", argv[0]);
    } else {
        for (at = line, i = 0; argv[i]; i++) {
            if (i) {
                *at++ = ' ';
            }
            at = quote(at, argv[i]);
        }
        *at = 0;
    }
    w = wide(line);
    free(line);
    return w;
}

/* Find the handle that stream i of a new process gets from, and for a
 * pipe, the VM's end, and what to close once the process has started. */
static long child_stream(int i, long stream, HANDLE from[3], HANDLE *ours, HANDLE *owned)
{
    if (stream == OS_STREAM_PIPE) {
        HANDLE r, w;

        if (!CreatePipe(&r, &w, 0, 0)) {
            return fail();
        }
        /* The process reads its input and writes the others. */
        *ours = i == 0 ? w : r;
        *owned = i == 0 ? r : w;
        from[i] = *owned;
    } else if (stream == OS_STREAM_NULL) {
        from[i] = CreateFileW(L"NUL", GENERIC_READ | GENERIC_WRITE,
                              FILE_SHARE_READ | FILE_SHARE_WRITE, 0, OPEN_EXISTING, 0, 0);
        if (from[i] == INVALID_HANDLE_VALUE) {
            from[i] = 0;
            return fail();
        }
        *owned = from[i];
    } else if (stream == OS_STREAM_OUTPUT) {
        from[i] = from[1];
    } else if (stream == OS_STREAM_INHERIT) {
        from[i] = std_handle(i);
    } else {
        from[i] = handle_of(stream);
        if (!from[i]) {
            return fail();
        }
    }
    return 0;
}

/* The environment block of the NAME=VALUE strings of env, which ends
 * with 0, for CreateProcessW, or 0 if memory runs out. */
static wchar_t *environment_block(char **env)
{
    size_t size = 2, i;
    wchar_t *block, *at;

    for (i = 0; env[i]; i++) {
        size += strlen(env[i]) + 1;
    }
    block = malloc(size * sizeof *block);
    if (!block) {
        return 0;
    }
    for (at = block, i = 0; env[i]; i++) {
        from_wtf8(env[i], at);
        at += wcslen(at) + 1;
    }
    /* An empty block still ends with two zeros. */
    at[0] = 0;
    at[at == block] = 0;
    return block;
}

long os_spawn(char **argv, char **env, int shell, int search, const char *directory,
              int group, long streams[3])
{
    HANDLE self = GetCurrentProcess(), from[3] = {0, 0, 0}, ours[3] = {0, 0, 0};
    HANDLE owned[3] = {0, 0, 0}, given[3] = {0, 0, 0}, list[3];
    wchar_t *line = command_line(argv, shell), *dir = directory ? wide(directory) : 0;
    wchar_t *block = env ? environment_block(env) : 0;
    wchar_t *program = !shell && !search ? wide(argv[0]) : 0;
    wchar_t cmd[MAX_PATH + 16];
    STARTUPINFOEXW si;
    PROCESS_INFORMATION pi;
    SIZE_T size = 0;
    DWORD n = 0, length;
    long code = 0;
    int i, listed = 0;

    memset(&si, 0, sizeof si);
    memset(&pi, 0, sizeof pi);
    if (!line || (directory && !dir) || (env && !block) || (!shell && !search && !program)) {
        code = -(long)ERROR_NOT_ENOUGH_MEMORY;
    }
    for (i = 0; i < 3 && !code; i++) {
        code = child_stream(i, streams[i], from, &ours[i], &owned[i]);
    }
    /* The process inherits copies of its streams' handles, and only
     * those, so that it holds no other end of another process's pipe. */
    for (i = 0; i < 3 && !code; i++) {
        if (from[i] && from[i] != INVALID_HANDLE_VALUE) {
            if (DuplicateHandle(self, from[i], self, &given[i], 0, TRUE, DUPLICATE_SAME_ACCESS)) {
                list[n++] = given[i];
            } else {
                given[i] = 0;
            }
        }
    }
    if (!code && n) {
        InitializeProcThreadAttributeList(0, 1, 0, &size);
        si.lpAttributeList = malloc(size);
        listed = si.lpAttributeList &&
                 InitializeProcThreadAttributeList(si.lpAttributeList, 1, 0, &size);
        if (!listed || !UpdateProcThreadAttribute(si.lpAttributeList, 0,
                                                  PROC_THREAD_ATTRIBUTE_HANDLE_LIST, list,
                                                  n * sizeof *list, 0, 0)) {
            code = fail();
        }
    }
    if (!code && shell) {
        length = GetSystemDirectoryW(cmd, MAX_PATH);
        if (!length || length >= MAX_PATH) {
            code = fail();
        } else {
            memcpy(cmd + length, L"\\cmd.exe", sizeof L"\\cmd.exe");
        }
    }
    if (!code) {
        si.StartupInfo.cb = listed ? sizeof si : sizeof si.StartupInfo;
        si.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
        si.StartupInfo.hStdInput = given[0];
        si.StartupInfo.hStdOutput = given[1];
        si.StartupInfo.hStdError = given[2];
        if (CreateProcessW(shell ? cmd : program, line, 0, 0, listed,
                           (listed ? EXTENDED_STARTUPINFO_PRESENT : 0) |
                               (block ? CREATE_UNICODE_ENVIRONMENT : 0) |
                               (group ? CREATE_NEW_PROCESS_GROUP : 0),
                           block, dir, &si.StartupInfo, &pi)) {
            CloseHandle(pi.hThread);
            AcquireSRWLockExclusive(&tables);
            if (child_room()) {
                children[nchildren].id = pi.dwProcessId;
                children[nchildren++].process = pi.hProcess;
            } else {
                /* It runs on, but cannot be waited for. */
                CloseHandle(pi.hProcess);
                code = -(long)ERROR_NOT_ENOUGH_MEMORY;
            }
            ReleaseSRWLockExclusive(&tables);
        } else {
            code = fail();
        }
    }
    if (listed) {
        DeleteProcThreadAttributeList(si.lpAttributeList);
    }
    free(si.lpAttributeList);
    for (i = 0; i < 3; i++) {
        if (given[i]) {
            CloseHandle(given[i]);
        }
        if (owned[i]) {
            CloseHandle(owned[i]);
        }
        streams[i] = -1;
        if (ours[i] && code) {
            CloseHandle(ours[i]);
        } else if (ours[i]) {
            streams[i] = new_descriptor(ours[i], 0, 0);
        }
    }
    free(line);
    free(dir);
    free(block);
    free(program);
    return code ? code : (long)pi.dwProcessId;
}

long os_wait(long pid, int block, int64_t *status)
{
    HANDLE self = GetCurrentProcess(), waits[2];
    struct child *c;
    DWORD r, code = 0;
    long result;
    int found;

    /* Wait on a copy of the handle, which another thread waiting for the
     * same process cannot close. */
    AcquireSRWLockShared(&tables);
    c = find_child(pid);
    found = c && DuplicateHandle(self, c->process, self, &waits[0], 0, FALSE,
                                 DUPLICATE_SAME_ACCESS);
    result = c ? (found ? 0 : fail()) : -(long)ERROR_INVALID_PARAMETER;
    ReleaseSRWLockShared(&tables);
    if (!found) {
        return result;
    }
    waits[1] = my_interrupt();
    r = WaitForMultipleObjects(waits[1] ? 2 : 1, waits, FALSE, block ? INFINITE : 0);
    result = r == WAIT_FAILED ? fail()
             : r != WAIT_OBJECT_0 ? 0 : GetExitCodeProcess(waits[0], &code) ? 1 : fail();
    CloseHandle(waits[0]);
    if (result == 1) {
        AcquireSRWLockExclusive(&tables);
        c = find_child(pid);
        if (c) {
            CloseHandle(c->process);
            *c = children[--nchildren];
        }
        ReleaseSRWLockExclusive(&tables);
        result = c ? 1 : -(long)ERROR_INVALID_PARAMETER;
        *status = code;
    }
    return result;
}

long os_kill(long pid, int sig)
{
    struct child *c;
    HANDLE h;
    long code = 1;

    AcquireSRWLockShared(&tables);
    c = find_child(pid);
    if (c) {
        code = TerminateProcess(c->process, 256 + (UINT)sig) ? 0 : fail();
    }
    ReleaseSRWLockShared(&tables);
    if (code != 1) {
        return code;
    }
    h = OpenProcess(PROCESS_TERMINATE, FALSE, (DWORD)pid);
    code = h && TerminateProcess(h, 256 + (UINT)sig) ? 0 : fail();
    if (h) {
        CloseHandle(h);
    }
    return code;
}

/* Sockets. */

#define NOT_SOCKET (-(long)WSAENOTSOCK)

static long net_fail(void)
{
    return -(long)WSAGetLastError();
}

long os_socket(int ipv6, int datagram)
{
    SOCKET s = WSASocketW(ipv6 ? AF_INET6 : AF_INET, datagram ? SOCK_DGRAM : SOCK_STREAM, 0, 0,
                          0, WSA_FLAG_OVERLAPPED | WSA_FLAG_NO_HANDLE_INHERIT);

    if (s == INVALID_SOCKET) {
        return net_fail();
    }
    /* Match POSIX: unconnected UDP sockets must not fail recvfrom with
     * WSAECONNRESET after an ICMP Port Unreachable from a prior sendto. */
    if (datagram) {
        BOOL report = FALSE;
        DWORD bytes = 0;

        WSAIoctl(s, SIO_UDP_CONNRESET, &report, sizeof report, 0, 0, &bytes, 0, 0);
    }
    return new_descriptor((HANDLE)s, datagram ? 2 : 1, 0);
}

long os_bind(long fd, const struct os_address *a)
{
    SOCKET s = socket_of(fd);
    union address u;
    int n = to_sockaddr(a, &u);

    return s == INVALID_SOCKET ? NOT_SOCKET : bind(s, &u.sa, n) == 0 ? 0 : net_fail();
}

long os_listen(long fd, int backlog)
{
    SOCKET s = socket_of(fd);

    return s == INVALID_SOCKET ? NOT_SOCKET : listen(s, backlog) == 0 ? 0 : net_fail();
}

static long wait_connect(SOCKET s, int64_t microseconds)
{
    int64_t deadline = microseconds < 0 ? 0 : os_real_time() + microseconds;

    for (;;) {
        int64_t slice;
        fd_set wfds, efds;
        struct timeval tv;
        int r;

        if (microseconds < 0) {
            slice = 100000;
        } else if (microseconds == 0) {
            slice = 0;
        } else {
            int64_t rem = deadline - os_real_time();

            slice = rem <= 0 ? 0 : rem > 100000 ? 100000 : rem;
        }
        wfds.fd_count = 1;
        wfds.fd_array[0] = s;
        efds.fd_count = 1;
        efds.fd_array[0] = s;
        tv.tv_sec = (long)(slice / 1000000);
        tv.tv_usec = (long)(slice % 1000000);
        r = select(0, 0, &wfds, &efds, &tv);
        if (r < 0) {
            return net_fail();
        }
        if (r > 0) {
            int so_err = 0;
            int len = (int)sizeof so_err;

            if (getsockopt(s, SOL_SOCKET, SO_ERROR, (char *)&so_err, &len) != 0) {
                return net_fail();
            }
            return so_err == 0 ? 0 : -(long)so_err;
        }
        if (my_interrupt() && WaitForSingleObject(my_interrupt(), 0) == WAIT_OBJECT_0) {
            return -(long)ERROR_OPERATION_ABORTED;
        }
        if (microseconds >= 0 && (microseconds == 0 || os_real_time() >= deadline)) {
            return -(long)WSAETIMEDOUT;
        }
    }
}

long os_connect_timeout(long fd, const struct os_address *a, int64_t microseconds)
{
    SOCKET s = socket_of(fd);
    union address u;
    u_long nonblock;
    long code;
    int n, r;

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    if (!a) {
        code = wait_connect(s, microseconds);
        nonblock = 0;
        if (ioctlsocket(s, FIONBIO, &nonblock) != 0 && code == 0) {
            code = net_fail();
        }
        return code;
    }
    n = to_sockaddr(a, &u);
    nonblock = 1;
    if (ioctlsocket(s, FIONBIO, &nonblock) != 0) {
        return net_fail();
    }
    r = connect(s, &u.sa, n);
    if (r == 0) {
        code = 0;
    } else {
        int err = WSAGetLastError();

        if (err != WSAEWOULDBLOCK && err != WSAEINPROGRESS) {
            code = -(long)err;
        } else {
            code = wait_connect(s, microseconds);
        }
    }
    nonblock = 0;
    if (ioctlsocket(s, FIONBIO, &nonblock) != 0 && code == 0) {
        code = net_fail();
    }
    if (code == 0 && is_datagram_socket(fd)) {
        BOOL report = TRUE;
        DWORD bytes = 0;

        WSAIoctl(s, SIO_UDP_CONNRESET, &report, sizeof report, 0, 0, &bytes, 0, 0);
    }
    return code;
}

long os_connect(long fd, const struct os_address *a)
{
    return os_connect_timeout(fd, a, -1);
}

long os_accept(long fd)
{
    SOCKET s = socket_of(fd), c;

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    c = accept(s, 0, 0);
    if (c == INVALID_SOCKET) {
        return net_fail();
    }
    SetHandleInformation((HANDLE)c, HANDLE_FLAG_INHERIT, 0);
    return new_descriptor((HANDLE)c, 1, 0);
}

long os_accept_nonblocking(long fd)
{
    SOCKET s = socket_of(fd), c;
    u_long nonblock = 1;
    int err = 0;

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    if (ioctlsocket(s, FIONBIO, &nonblock) != 0) {
        return net_fail();
    }
    c = accept(s, 0, 0);
    if (c == INVALID_SOCKET) {
        err = WSAGetLastError();
    }
    nonblock = 0;
    ioctlsocket(s, FIONBIO, &nonblock);
    if (c == INVALID_SOCKET) {
        return -(long)err;
    }
    /* Winsock accept() inherits nonblocking mode from the listener. */
    if (ioctlsocket(c, FIONBIO, &nonblock) != 0) {
        err = WSAGetLastError();
        closesocket(c);
        return -(long)err;
    }
    SetHandleInformation((HANDLE)c, HANDLE_FLAG_INHERIT, 0);
    return new_descriptor((HANDLE)c, 1, 0);
}

long os_socket_address(long fd, int peer, struct os_address *a)
{
    SOCKET s = socket_of(fd);
    union address u;
    int n = (int)sizeof u;

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    if ((peer ? getpeername(s, &u.sa, &n) : getsockname(s, &u.sa, &n)) != 0) {
        return net_fail();
    }
    return from_sockaddr(&u, a) == 0 ? 0 : -(long)WSAEAFNOSUPPORT;
}

long os_send_to(long fd, const void *buf, size_t bytes, const struct os_address *to)
{
    SOCKET s = socket_of(fd);
    union address u;
    int n = to ? to_sockaddr(to, &u) : 0;
    int want = bytes > INT_MAX ? INT_MAX : (int)bytes, sent;

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    sent = to ? sendto(s, buf, want, 0, &u.sa, n) : send(s, buf, want, 0);
    return sent < 0 ? net_fail() : sent;
}

long os_receive_from(long fd, void *buf, size_t bytes, struct os_address *from)
{
    SOCKET s = socket_of(fd);
    union address u;
    int n = (int)sizeof u, want = bytes > INT_MAX ? INT_MAX : (int)bytes, got;

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    got = recvfrom(s, buf, want, 0, &u.sa, &n);
    /* A datagram too long for the buffer is cut short, as on POSIX. */
    if (got < 0 && WSAGetLastError() != WSAEMSGSIZE) {
        return net_fail();
    }
    if (from_sockaddr(&u, from) != 0) {
        return -(long)WSAEAFNOSUPPORT;
    }
    return got < 0 ? want : got;
}

long os_lookup(const char *host, struct os_address **list, size_t *count)
{
    ADDRINFOW hints, *found;
    wchar_t *w = wide(host);
    long status = 0;
    int e;

    memset(&hints, 0, sizeof hints);
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;
    *list = 0;
    *count = 0;
    if (!w) {
        return os_invalid();
    }
    e = GetAddrInfoW(w, 0, &hints, &found);
    free(w);
    if (e) {
        return -(long)e;
    }
    if (collect_addresses(found, list, count) != 0) {
        status = -(long)ERROR_NOT_ENOUGH_MEMORY;
    }
    FreeAddrInfoW(found);
    return status;
}

long os_reverse_lookup(const struct os_address *a, char **name)
{
    union address u;
    int n = to_sockaddr(a, &u);
    wchar_t host[NI_MAXHOST];
    int e;

    *name = 0;
    e = GetNameInfoW(&u.sa, n, host, NI_MAXHOST, 0, 0, NI_NAMEREQD);
    if (e) {
        return -(long)e;
    }
    *name = narrow(host);
    return *name ? 0 : -(long)ERROR_NOT_ENOUGH_MEMORY;
}

long os_poll(const long *fds, size_t n, int64_t microseconds, unsigned char *ready)
{
    WSAPOLLFD *p;
    int64_t deadline = microseconds < 0 ? 0 : os_real_time() + microseconds;
    long count = 0;
    size_t i;

    if (n == 0) {
        if (microseconds == 0) {
            return 0;
        }
        for (;;) {
            int64_t rem = microseconds < 0 ? 100000 : deadline - os_real_time();
            DWORD wait = rem <= 0 ? 0 : rem > 100000 ? 100 : (DWORD)((rem + 999) / 1000);

            if (my_interrupt()) {
                if (WaitForSingleObject(my_interrupt(), wait) == WAIT_OBJECT_0) {
                    return -(long)ERROR_OPERATION_ABORTED;
                }
            } else {
                Sleep(wait);
            }
            if (microseconds >= 0 && os_real_time() >= deadline) {
                return 0;
            }
        }
    }
    if (n == 1 && microseconds == 0 && socket_of(fds[0]) == INVALID_SOCKET) {
        HANDLE h = handle_of(fds[0]);
        DWORD type;

        if (!h) {
            return fail();
        }
        type = GetFileType(h);
        if (type == FILE_TYPE_DISK) {
            ready[0] = 1;
            return 1;
        }
        if (type == FILE_TYPE_PIPE) {
            DWORD avail = 0;

            if (PeekNamedPipe(h, 0, 0, 0, &avail, 0)) {
                ready[0] = avail > 0 ? 1 : 0;
                return ready[0];
            }
            if (GetLastError() == ERROR_BROKEN_PIPE) {
                /* EOF: a read returns 0 immediately without blocking. */
                ready[0] = 1;
                return 1;
            }
            ready[0] = 0;
            return 0;
        }
        if (type == FILE_TYPE_CHAR) {
            DWORD mode;

            if (fds[0] == 0 && GetConsoleMode(h, &mode)) {
                /* Check buffered console bytes or pending key input. */
                AcquireSRWLockShared(&console_in);
                ready[0] = typed_start < typed_end ? 1 : 0;
                ReleaseSRWLockShared(&console_in);
                return ready[0];
            }
            ready[0] = 1;
            return 1;
        }
        return NOT_SOCKET;
    }
    p = malloc(n * sizeof *p);
    if (!p) {
        return -(long)ERROR_NOT_ENOUGH_MEMORY;
    }
    for (i = 0; i < n; i++) {
        p[i].fd = socket_of(fds[i]);
        p[i].events = POLLRDNORM;
        p[i].revents = 0;
        count = p[i].fd == INVALID_SOCKET ? NOT_SOCKET : count;
    }
    if (count == 0) {
        long ready_shut = 0;

        for (i = 0; i < n; i++) {
            ready[i] = (unsigned char)(socket_shutdown_read(fds[i]) ? 1 : 0);
            ready_shut += ready[i];
        }
        if (ready_shut > 0) {
            int pr = WSAPoll(p, (ULONG)n, 0);
            long merged = 0;

            for (i = 0; i < n; i++) {
                if (pr > 0 && (p[i].revents & POLLNVAL)) {
                    free(p);
                    return -(long)WSAEBADF;
                }
                if (pr > 0 && (p[i].revents & (POLLRDNORM | POLLHUP | POLLERR))) {
                    ready[i] = 1;
                }
                merged += ready[i];
            }
            free(p);
            return merged;
        }
    }
    /* Wait in slices, so that Ctrl-C and local shutdown can end the wait. */
    while (count == 0) {
        int slice;

        if (microseconds < 0) {
            slice = 100;
        } else if (microseconds == 0) {
            slice = 0;
        } else {
            int64_t rem = deadline - os_real_time();

            slice = rem <= 0 ? 0 : rem > 100000 ? 100 : (int)((rem + 999) / 1000);
        }
        count = WSAPoll(p, (ULONG)n, slice);
        if (count < 0) {
            count = net_fail();
        } else if (count == 0) {
            long ready_shut = 0;

            for (i = 0; i < n; i++) {
                ready[i] = (unsigned char)(socket_shutdown_read(fds[i]) ? 1 : 0);
                ready_shut += ready[i];
            }
            if (ready_shut > 0) {
                int pr = WSAPoll(p, (ULONG)n, 0);
                long merged = 0;

                for (i = 0; i < n; i++) {
                    if (pr > 0 && (p[i].revents & POLLNVAL)) {
                        free(p);
                        return -(long)WSAEBADF;
                    }
                    if (pr > 0 && (p[i].revents & (POLLRDNORM | POLLHUP | POLLERR))) {
                        ready[i] = 1;
                    }
                    merged += ready[i];
                }
                free(p);
                return merged;
            }
            if (my_interrupt() && WaitForSingleObject(my_interrupt(), 0) == WAIT_OBJECT_0) {
                count = -(long)ERROR_OPERATION_ABORTED;
            } else if (microseconds >= 0 && (microseconds == 0 || os_real_time() >= deadline)) {
                break;
            }
        }
    }
    if (count > 0) {
        long merged = 0;

        for (i = 0; i < n; i++) {
            if (p[i].revents & POLLNVAL) {
                free(p);
                return -(long)WSAEBADF;
            }
            ready[i] = (unsigned char)(((p[i].revents & (POLLRDNORM | POLLHUP | POLLERR)) ||
                                        socket_shutdown_read(fds[i]))
                                           ? 1
                                           : 0);
            merged += ready[i];
        }
        free(p);
        return merged;
    }
    for (i = 0; i < n; i++) {
        ready[i] = 0;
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
    case MISER_SOCKET_EXCLUSIVE_ADDRESS:
        *level = SOL_SOCKET;
        *name = SO_EXCLUSIVEADDRUSE;
        return 1;
    default:
        return 0;
    }
}

long os_socket_option(long fd, int option, int64_t value)
{
    SOCKET s = socket_of(fd);
    int level, name;

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    if (!socket_option_ids(option, &level, &name)) {
        return -(long)WSAEINVAL;
    }
    if (option == MISER_SOCKET_RECEIVE_TIMEOUT || option == MISER_SOCKET_SEND_TIMEOUT) {
        uint64_t uval, ms64;
        DWORD ms;

        if (value < 0) {
            return -(long)WSAEINVAL;
        }
        uval = (uint64_t)value;
        if (uval > UINT64_MAX - 999) {
            return -(long)WSAEINVAL;
        }
        ms64 = uval == 0 ? 0 : (uval + 999) / 1000;
        if (ms64 > UINT32_MAX) {
            return -(long)WSAEINVAL;
        }
        ms = (DWORD)ms64;
        return setsockopt(s, level, name, (const char *)&ms, (int)sizeof ms) == 0 ? 0 : net_fail();
    }
    if (option == MISER_SOCKET_RECEIVE_BUFFER || option == MISER_SOCKET_SEND_BUFFER) {
        int v;

        if (value < 0 || value > INT_MAX) {
            return -(long)WSAEINVAL;
        }
        v = (int)value;
        return setsockopt(s, level, name, (const char *)&v, (int)sizeof v) == 0 ? 0 : net_fail();
    }
    {
        int on = value != 0 ? 1 : 0;

        return setsockopt(s, level, name, (const char *)&on, (int)sizeof on) == 0 ? 0 : net_fail();
    }
}

long os_get_socket_option(long fd, int option, int64_t *value)
{
    SOCKET s = socket_of(fd);
    int level, name;

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    if (!socket_option_ids(option, &level, &name)) {
        return -(long)WSAEINVAL;
    }
    if (option == MISER_SOCKET_RECEIVE_TIMEOUT || option == MISER_SOCKET_SEND_TIMEOUT) {
        DWORD ms = 0;
        int len = (int)sizeof ms;

        if (getsockopt(s, level, name, (char *)&ms, &len) != 0) {
            return net_fail();
        }
        *value = (int64_t)ms * 1000;
        return 0;
    }
    {
        int v = 0;
        int len = (int)sizeof v;

        if (getsockopt(s, level, name, (char *)&v, &len) != 0) {
            return net_fail();
        }
        *value = (option == MISER_SOCKET_RECEIVE_BUFFER || option == MISER_SOCKET_SEND_BUFFER)
                     ? (int64_t)v : (v != 0 ? 1 : 0);
        return 0;
    }
}

long os_socket_descriptor(long fd, uintptr_t *native)
{
    SOCKET s = socket_of(fd);

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    *native = (uintptr_t)s;
    return 0;
}

long os_socket_detach(long fd, uintptr_t native)
{
    HANDLE h = (HANDLE)native;
    int socket = 0;

    return fd > 2 && retire_descriptor(fd, 1, &h, &socket) ? 0 : NOT_SOCKET;
}

long os_shutdown(long fd, int how)
{
    SOCKET s = socket_of(fd);
    long code;

    if (s == INVALID_SOCKET) {
        return NOT_SOCKET;
    }
    code = shutdown(s, how == 0 ? SD_RECEIVE : how == 1 ? SD_SEND : SD_BOTH) == 0 ? 0 : net_fail();
    if (code == 0 && (how == 0 || how == 2)) {
        AcquireSRWLockExclusive(&tables);
        if (fd > 2 && fd < nfiles && files[fd].used && files[fd].handle == (HANDLE)s &&
            files[fd].socket) {
            files[fd].shutdown_read = 1;
        }
        ReleaseSRWLockExclusive(&tables);
    }
    /* On Winsock, shutdown(SD_BOTH) alone does not wake a thread already
     * blocked in recv() or send(); cancel pending I/O on the overlapped socket. */
    if (code == 0 && how == 2) {
        CancelIoEx((HANDLE)s, 0);
    }
    return code;
}

int os_fd_kind(long fd)
{
    HANDLE h;

    if (socket_of(fd) != INVALID_SOCKET) {
        return OS_FD_SOCKET;
    }
    h = handle_of(fd);
    if (h && GetFileType(h) == FILE_TYPE_PIPE) {
        return OS_FD_PIPE;
    }
    return OS_FD_OTHER;
}

uint64_t os_fd_generation(long fd)
{
    uint64_t gen = 0;

    if (fd >= 0 && fd <= 2) {
        HANDLE h = std_handle(fd);

        if (h && h != INVALID_HANDLE_VALUE) {
            AcquireSRWLockShared(&tables);
            gen = std_gen[fd];
            ReleaseSRWLockShared(&tables);
        }
    } else if (fd > 2) {
        AcquireSRWLockShared(&tables);
        if (fd < nfiles && files[fd].used) {
            gen = files[fd].gen;
        }
        ReleaseSRWLockShared(&tables);
    }
    return gen;
}

long os_timeout_error(void)
{
    return -(long)WSAETIMEDOUT;
}

long os_interrupted_error(void)
{
    return -(long)ERROR_OPERATION_ABORTED;
}

long os_bad_fd_error(void)
{
    return -(long)ERROR_INVALID_HANDLE;
}

long os_socket_read_nonblocking(long fd, uint64_t gen, void *buf, size_t bytes, int *would_block)
{
    SRWLOCK *lock = &fd_read_locks[(unsigned)fd & 63u];
    SOCKET s = INVALID_SOCKET;
    WSAPOLLFD pfd;
    int r, got;
    long code;

    *would_block = 0;
    if (fd <= 2) {
        return -(long)ERROR_INVALID_HANDLE;
    }
    /* Serialize generation check + readiness check + recv per descriptor stripe
     * so concurrent readers cannot race with close/reuse or block in recv,
     * while leaving FIONBIO untouched so duplex sends stay blocking. */
    AcquireSRWLockExclusive(lock);
    AcquireSRWLockShared(&tables);
    if (fd < nfiles && files[fd].used && files[fd].socket && files[fd].gen == gen) {
        s = (SOCKET)files[fd].handle;
    }
    ReleaseSRWLockShared(&tables);
    if (s == INVALID_SOCKET) {
        ReleaseSRWLockExclusive(lock);
        return -(long)ERROR_INVALID_HANDLE;
    }
    if (socket_shutdown_read(fd)) {
        ReleaseSRWLockExclusive(lock);
        return 0;
    }
    pfd.fd = s;
    pfd.events = POLLRDNORM;
    pfd.revents = 0;
    r = WSAPoll(&pfd, 1, 0);
    if (r < 0) {
        code = net_fail();
        ReleaseSRWLockExclusive(lock);
        return code;
    }
    if (r == 0) {
        ReleaseSRWLockExclusive(lock);
        *would_block = 1;
        return 0;
    }
    if (pfd.revents & POLLNVAL) {
        ReleaseSRWLockExclusive(lock);
        return -(long)WSAEBADF;
    }
    got = recv(s, buf, bytes > INT_MAX ? INT_MAX : (int)bytes, 0);
    code = got < 0 ? net_fail() : got;
    ReleaseSRWLockExclusive(lock);
    return code;
}

long os_pipe_read_nonblocking(long fd, uint64_t gen, void *buf, size_t bytes, int *would_block)
{
    SRWLOCK *lock = &fd_read_locks[(unsigned)fd & 63u];
    HANDLE h = 0;
    DWORD avail = 0, want, got = 0;

    *would_block = 0;
    if (fd < 0) {
        return -(long)ERROR_INVALID_HANDLE;
    }
    AcquireSRWLockExclusive(lock);
    if (fd <= 2) {
        AcquireSRWLockShared(&tables);
        if (std_gen[fd] == gen) {
            h = std_handle(fd);
        }
        ReleaseSRWLockShared(&tables);
        if (h == INVALID_HANDLE_VALUE) {
            h = 0;
        }
    } else {
        AcquireSRWLockShared(&tables);
        if (fd < nfiles && files[fd].used && !files[fd].socket && files[fd].gen == gen) {
            h = files[fd].handle;
        }
        ReleaseSRWLockShared(&tables);
    }
    if (!h) {
        ReleaseSRWLockExclusive(lock);
        return -(long)ERROR_INVALID_HANDLE;
    }
    if (!PeekNamedPipe(h, 0, 0, 0, &avail, 0)) {
        DWORD err = GetLastError();

        ReleaseSRWLockExclusive(lock);
        if (err == ERROR_BROKEN_PIPE) {
            return 0;
        }
        return -(long)err;
    }
    if (avail == 0) {
        ReleaseSRWLockExclusive(lock);
        *would_block = 1;
        return 0;
    }
    want = bytes > 0x40000000 ? 0x40000000 : (DWORD)bytes;
    if (avail < want) {
        want = avail;
    }
    if (!ReadFile(h, buf, want, &got, 0)) {
        DWORD err = GetLastError();

        ReleaseSRWLockExclusive(lock);
        if (err == ERROR_BROKEN_PIPE) {
            return 0;
        }
        return -(long)err;
    }
    ReleaseSRWLockExclusive(lock);
    return (long)got;
}

/* Threads. */

/* A thread's system stack grows on demand, and Windows reports a page
 * it has no memory for as a stack overflow. Say so before the process
 * ends. The guarantee is what the report itself can use of the stack; it
 * is committed for each thread. */
#define STACK_GUARANTEE ((ULONG)16 * 1024)

static void guarantee_stack(void)
{
    ULONG bytes = STACK_GUARANTEE;

    SetThreadStackGuarantee(&bytes);
}

static LONG CALLBACK on_exception(EXCEPTION_POINTERS *e)
{
    static const char deep[] = "miser: fatal error: system stack overflow\n";
    static const char memory[] = "miser: fatal error: no memory for a thread's system stack\n";
    static volatile LONG reported;
    MEMORY_BASIC_INFORMATION info;
    DWORD n;
    int room;

    if (e->ExceptionRecord->ExceptionCode != EXCEPTION_STACK_OVERFLOW ||
        InterlockedExchange(&reported, 1)) {
        return EXCEPTION_CONTINUE_SEARCH;
    }
    /* The stack is one reservation, which a deep recursion uses up. */
    room = VirtualQuery(&info, &info, sizeof info) &&
           (size_t)((char *)&info - (char *)info.AllocationBase) > 4 * (size_t)STACK_GUARANTEE;
    WriteFile(GetStdHandle(STD_ERROR_HANDLE), room ? memory : deep,
              (DWORD)(room ? sizeof memory : sizeof deep) - 1, &n, 0);
    return EXCEPTION_CONTINUE_SEARCH;
}

struct start {
    void (*run)(void *);
    void *arg;
};

static DWORD WINAPI start_thread(LPVOID p)
{
    struct start s = *(struct start *)p;

    free(p);
    guarantee_stack();
    s.run(s.arg);
    return 0;
}

long os_thread_start(void (*run)(void *), void *arg, void **thread)
{
    struct start *s = malloc(sizeof *s);
    HANDLE h;

    if (!s) {
        return -(long)ERROR_NOT_ENOUGH_MEMORY;
    }
    s->run = run;
    s->arg = arg;
    h = CreateThread(0, 0, start_thread, s, 0, 0);
    if (!h) {
        free(s);
        return fail();
    }
    *thread = h;
    return 0;
}

void os_thread_join(void *thread)
{
    WaitForSingleObject(thread, INFINITE);
    CloseHandle(thread);
}

void os_thread_yield(void)
{
    SwitchToThread();
}

static void (*exit_run)(void *);
static BOOLEAN (NTAPI *shutting_down)(void);
static DWORD exit_index = FLS_OUT_OF_INDEXES;

/* When the process ends, the threads that held locks are gone. */
static void NTAPI thread_exits(PVOID arg)
{
    if (arg && !(shutting_down && shutting_down())) {
        exit_run(arg);
    }
}

long os_thread_at_exit(void (*run)(void *), void *arg)
{
    static SRWLOCK lock = SRWLOCK_INIT;
    long code = 0;

    AcquireSRWLockExclusive(&lock);
    if (exit_index == FLS_OUT_OF_INDEXES) {
        HMODULE nt = GetModuleHandleW(L"ntdll.dll");
        FARPROC f = nt ? GetProcAddress(nt, "RtlDllShutdownInProgress") : 0;

        memcpy(&shutting_down, &f, sizeof f);
        exit_run = run;
        exit_index = FlsAlloc(thread_exits);
    }
    if (exit_index == FLS_OUT_OF_INDEXES || !FlsSetValue(exit_index, arg)) {
        code = fail();
    }
    ReleaseSRWLockExclusive(&lock);
    return code;
}

void *os_mutex_new(void)
{
    SRWLOCK *m = malloc(sizeof *m);

    if (m) {
        InitializeSRWLock(m);
    }
    return m;
}

void os_mutex_free(void *mutex)
{
    free(mutex);
}

void os_mutex_lock(void *mutex)
{
    AcquireSRWLockExclusive(mutex);
}

void os_mutex_unlock(void *mutex)
{
    ReleaseSRWLockExclusive(mutex);
}

struct precise_waiter {
    HANDLE wake;
    struct precise_waiter *next;
};

struct condition {
    CONDITION_VARIABLE cv;
    struct precise_waiter *waiters;
};

void *os_cond_new(void)
{
    struct condition *c = malloc(sizeof *c);

    if (c) {
        InitializeConditionVariable(&c->cv);
        c->waiters = 0;
    }
    return c;
}

void os_cond_free(void *cond)
{
    free(cond);
}

int os_cond_wait(void *cond, void *mutex, int64_t microseconds)
{
    struct condition *c = cond;
    DWORD ms = microseconds < 0 ? INFINITE
               : microseconds / 1000 >= INFINITE - 1 ? INFINITE - 1
               : (DWORD)((microseconds + 999) / 1000);

    return !SleepConditionVariableSRW(&c->cv, mutex, ms, 0) && GetLastError() == ERROR_TIMEOUT;
}

/* Ordinary condition timeouts can synchronize a sampler with the system
 * clock tick. Wait on a private timer and a broadcast event instead. The
 * condition's mutex protects the list, including each event's lifetime. */
long os_cond_wait_precise(void *cond, void *mutex, int64_t microseconds)
{
    struct condition *c = cond;
    struct precise_waiter waiter, **link;
    HANDLE handles[2];
    LARGE_INTEGER due;
    DWORD status;
    long result;

    handles[1] = CreateWaitableTimerExW(0, 0, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION,
                                        TIMER_MODIFY_STATE | SYNCHRONIZE);
    if (!handles[1]) {
        return fail();
    }
    handles[0] = waiter.wake = CreateEventW(0, FALSE, FALSE, 0);
    due.QuadPart = -10 * microseconds;  /* relative time, in 100 ns units */
    if (!waiter.wake || !SetWaitableTimer(handles[1], &due, 0, 0, 0, FALSE)) {
        result = fail();
    } else {
        waiter.next = c->waiters;
        c->waiters = &waiter;
        os_mutex_unlock(mutex);
        status = WaitForMultipleObjects(2, handles, FALSE, INFINITE);
        result = status == WAIT_FAILED ? fail() : status == WAIT_OBJECT_0 + 1;
        os_mutex_lock(mutex);
        for (link = &c->waiters; *link != &waiter; link = &(*link)->next) {
        }
        *link = waiter.next;
    }
    if (waiter.wake) {
        CloseHandle(waiter.wake);
    }
    CloseHandle(handles[1]);
    return result;
}

void os_cond_broadcast(void *cond)
{
    struct condition *c = cond;
    struct precise_waiter *w;

    for (w = c->waiters; w; w = w->next) {
        SetEvent(w->wake);
    }
    WakeAllConditionVariable(&c->cv);
}

/* The process. */

char **os_arguments(int *argc, char **argv)
{
    static char **args;
    static int count;

    (void)argv;
    if (!args) {
        int n, i;
        wchar_t **w = CommandLineToArgvW(GetCommandLineW(), &n);

        args = w ? calloc((size_t)n + 1, sizeof *args) : 0;
        for (i = 0; args && i < n; i++) {
            args[i] = narrow(w[i]);
        }
        count = args ? n : 0;
        LocalFree(w);
    }
    *argc = count;
    return args;
}

long os_executable_path(char **path)
{
    DWORD size, n;

    for (size = MAX_PATH;; size *= 2) {
        wchar_t *w = malloc(size * sizeof *w);
        long code;

        if (!w) {
            return -(long)ERROR_NOT_ENOUGH_MEMORY;
        }
        n = GetModuleFileNameW(0, w, size);
        code = n ? 0 : fail();
        /* The name is cut short when it fills the buffer. */
        if (n && n < size) {
            *path = narrow(w);
            code = *path ? 0 : -(long)ERROR_NOT_ENOUGH_MEMORY;
        }
        free(w);
        if (!n || n < size) {
            return code;
        }
    }
}

void *os_library_open(const char *path, char **why)
{
    wchar_t *w = path ? wide(path) : 0;
    HMODULE library = !path ? GetModuleHandleW(0) : w ? LoadLibraryW(w) : 0;
    long code = library ? 0 : path && !w ? os_invalid() : fail();
    char message[256];

    free(w);
    *why = 0;
    if (!library) {
        os_error_message(code, message, sizeof message);
        *why = malloc(strlen(message) + 1);
        if (*why) {
            memcpy(*why, message, strlen(message) + 1);
        }
    }
    return library;
}

/* The static VM need not already have the Universal CRT loaded. Keep
 * one reference for the process lifetime, independent of Lisp handles. */
static BOOL CALLBACK load_ucrt(PINIT_ONCE once, void *arg, void **module)
{
    (void)once;
    (void)arg;
    *module = LoadLibraryExW(L"ucrtbase.dll", 0, LOAD_LIBRARY_SEARCH_SYSTEM32);
    return *module != 0;
}

static HMODULE kernel32;

/* GetProcAddress on the program does not search its imports. Kernel32
 * is linked into the VM and cannot go away. Search it and the UCRT,
 * not arbitrary DLLs that happen to export the same name. */
static FARPROC process_symbol(const char *name)
{
    static INIT_ONCE once = INIT_ONCE_STATIC_INIT;
    FARPROC f = kernel32 ? GetProcAddress(kernel32, name) : 0;
    void *ucrt;

    if (!f && InitOnceExecuteOnce(&once, load_ucrt, 0, &ucrt)) {
        f = GetProcAddress(ucrt, name);
    }
    return f;
}

void *os_library_symbol(void *library, const char *name)
{
    FARPROC f = GetProcAddress(library, name);
    void *address;

    if (!f && library == (void *)GetModuleHandleW(0)) {
        f = process_symbol(name);
    }

    /* ISO C has no conversion from a function pointer to void *. */
    memcpy(&address, &f, sizeof address);
    return address;
}

int os_library_close(void *library)
{
    /* The program's own module was not loaded, so it is not freed. */
    if (library == (void *)GetModuleHandleW(0)) {
        return 0;
    }
    return FreeLibrary(library) ? 0 : -1;
}

int os_library_supported(void)
{
    return 1;
}

int64_t os_last_error(void)
{
    return (int64_t)GetLastError();
}

void os_set_last_error(int64_t code)
{
    SetLastError((DWORD)code);
}

char *os_getenv(const char *name)
{
    wchar_t *w = wide(name);
    DWORD n = w ? GetEnvironmentVariableW(w, 0, 0) : 0;
    wchar_t *v = n ? malloc(n * sizeof *v) : 0;
    char *s = 0;

    /* The count is 0 both for an empty value and for failure. */
    if (v) {
        v[0] = 0;
        s = GetEnvironmentVariableW(w, v, n) < n ? narrow(v) : 0;
    }

    free(v);
    free(w);
    return s;
}

long os_setenv(const char *name, const char *value)
{
    wchar_t *n = wide(name), *v = value ? wide(value) : 0;
    long code = !n || (value && !v) ? os_invalid() : !*n || wcschr(n, L'=')
                ? -(long)ERROR_INVALID_PARAMETER : 0;

    if (!code) {
        /* Keep the C runtime's copy of the environment, which getenv
         * reads, the same, though it cannot hold an empty value. */
        _wputenv_s(n, v ? v : L"");
        code = SetEnvironmentVariableW(n, v) || (!v && GetLastError() == ERROR_ENVVAR_NOT_FOUND)
                   ? 0 : fail();
    }
    free(n);
    free(v);
    return code;
}

long os_environ(char ***list, size_t *count)
{
    LPWCH block = GetEnvironmentStringsW();
    const wchar_t *p;
    char **out = 0;
    size_t n = 0, room = 0;
    long code = 0;

    if (!block) {
        return fail();
    }
    for (p = block; *p; p += wcslen(p) + 1) {
        if (p[0] == L'=') {
            continue;
        }
        if (os_add_string(&out, &n, &room, narrow(p)) != 0) {
            code = -(long)ERROR_NOT_ENOUGH_MEMORY;
            break;
        }
    }
    FreeEnvironmentStringsW(block);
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
    return (long)GetCurrentProcessId();
}

long os_random_bytes(void *buf, size_t bytes)
{
    unsigned char *p = buf;

    while (bytes > 0) {
        unsigned int word = 0;
        size_t take = bytes < sizeof word ? bytes : sizeof word;

        if (rand_s(&word) != 0) {
            DWORD err = GetLastError();

            return -(long)(err ? err : ERROR_GEN_FAILURE);
        }
        memcpy(p, &word, take);
        p += take;
        bytes -= take;
    }
    return 0;
}

void os_machine(char *os, char *arch, char *host, size_t size)
{
    SYSTEM_INFO info;
    wchar_t name[256];
    DWORD n = 256;
    char *s;

    GetSystemInfo(&info);
    snprintf(os, size, "windows");
    snprintf(arch, size, "%s",
             info.wProcessorArchitecture == PROCESSOR_ARCHITECTURE_AMD64 ? "x86-64"
             : info.wProcessorArchitecture == PROCESSOR_ARCHITECTURE_INTEL ? "x86"
             : info.wProcessorArchitecture == PROCESSOR_ARCHITECTURE_ARM64 ? "arm64" : "unknown");
    s = GetComputerNameExW(ComputerNameDnsHostname, name, &n) ? narrow(name) : 0;
    snprintf(host, size, "%s", s ? s : "");
    free(s);
}

static void (*interrupt_handler)(void);

static BOOL WINAPI on_control(DWORD event)
{
    if (event != CTRL_C_EVENT && event != CTRL_BREAK_EVENT) {
        return FALSE;
    }
    interrupt_handler();
    SetEvent(interrupted);
    return TRUE;
}

void os_catch_interrupts(void (*handler)(void))
{
    interrupt_handler = handler;
    interrupted_thread = GetCurrentThreadId();
    interrupted = CreateEventW(0, FALSE, FALSE, 0);
    SetConsoleCtrlHandler(on_control, TRUE);
}

void os_init(void)
{
    WSADATA data;

    kernel32 = GetModuleHandleW(L"kernel32.dll");
    guarantee_stack();
    AddVectoredExceptionHandler(0, on_exception);
    WSAStartup(MAKEWORD(2, 2), &data);
}

/* Terminal control and raw byte input. */

#ifndef ENABLE_VIRTUAL_TERMINAL_INPUT
#define ENABLE_VIRTUAL_TERMINAL_INPUT 0x0200
#endif
#ifndef ENABLE_VIRTUAL_TERMINAL_PROCESSING
#define ENABLE_VIRTUAL_TERMINAL_PROCESSING 0x0004
#endif

static SRWLOCK term_lock = SRWLOCK_INIT;
static SRWLOCK term_read_lock = SRWLOCK_INIT;
static int term_raw_active;
static int term_is_pipe;
static DWORD saved_in_mode;
static DWORD saved_out_mode;
static int term_last_rows;
static int term_last_cols;
static char term_utf8[4096];
static size_t term_utf8_start;
static size_t term_utf8_end;
static wchar_t term_held_high;
static wchar_t term_repeat_char;
static DWORD term_repeat_left;

static void reset_term_input_buffer(void)
{
    AcquireSRWLockExclusive(&term_read_lock);
    term_utf8_start = term_utf8_end = 0;
    term_held_high = 0;
    term_repeat_char = 0;
    term_repeat_left = 0;
    ReleaseSRWLockExclusive(&term_read_lock);
}

static long drain_term_buffered(void *buf, size_t bytes, int *event);

long os_term_size(int *rows, int *cols)
{
    HANDLE hout = GetStdHandle(STD_OUTPUT_HANDLE);
    CONSOLE_SCREEN_BUFFER_INFO info;

    if (!hout || hout == INVALID_HANDLE_VALUE || !GetConsoleScreenBufferInfo(hout, &info)) {
        return -(long)ERROR_INVALID_HANDLE;
    }
    {
        int r = (int)(info.srWindow.Bottom - info.srWindow.Top + 1);
        int c = (int)(info.srWindow.Right - info.srWindow.Left + 1);

        if (r <= 0 || c <= 0) {
            return -(long)ERROR_INVALID_HANDLE;
        }
        *rows = r;
        *cols = c;
    }
    return 0;
}

long os_term_enable_raw(void)
{
    HANDLE hin = GetStdHandle(STD_INPUT_HANDLE);
    HANDLE hout = GetStdHandle(STD_OUTPUT_HANDLE);

    AcquireSRWLockExclusive(&term_lock);
    if (term_raw_active) {
        ReleaseSRWLockExclusive(&term_lock);
        return 0;
    }
    if (!hin || hin == INVALID_HANDLE_VALUE) {
        ReleaseSRWLockExclusive(&term_lock);
        return -(long)ERROR_INVALID_HANDLE;
    }
    if (GetFileType(hin) == FILE_TYPE_PIPE) {
        term_is_pipe = 1;
        term_raw_active = 1;
        ReleaseSRWLockExclusive(&term_lock);
        reset_term_input_buffer();
        return 0;
    }
    term_is_pipe = 0;
    if (!GetConsoleMode(hin, &saved_in_mode)) {
        long code = fail();

        ReleaseSRWLockExclusive(&term_lock);
        return code;
    }
    if (hout && hout != INVALID_HANDLE_VALUE) {
        GetConsoleMode(hout, &saved_out_mode);
    }
    if (!SetConsoleMode(hin, ENABLE_VIRTUAL_TERMINAL_INPUT | ENABLE_WINDOW_INPUT)) {
        long code = fail();

        ReleaseSRWLockExclusive(&term_lock);
        return code;
    }
    if (hout && hout != INVALID_HANDLE_VALUE) {
        SetConsoleMode(hout, ENABLE_PROCESSED_OUTPUT | ENABLE_VIRTUAL_TERMINAL_PROCESSING);
    }
    if (os_term_size(&term_last_rows, &term_last_cols) != 0) {
        term_last_rows = term_last_cols = 0;
    }
    term_raw_active = 1;
    ReleaseSRWLockExclusive(&term_lock);
    reset_term_input_buffer();
    return 0;
}

long os_term_disable_raw(void)
{
    HANDLE hin = GetStdHandle(STD_INPUT_HANDLE);
    HANDLE hout = GetStdHandle(STD_OUTPUT_HANDLE);

    AcquireSRWLockExclusive(&term_lock);
    if (!term_raw_active) {
        ReleaseSRWLockExclusive(&term_lock);
        return 0;
    }
    if (!term_is_pipe) {
        if (hin && hin != INVALID_HANDLE_VALUE) {
            SetConsoleMode(hin, saved_in_mode);
        }
        if (hout && hout != INVALID_HANDLE_VALUE) {
            SetConsoleMode(hout, saved_out_mode);
        }
    }
    term_raw_active = 0;
    term_is_pipe = 0;
    ReleaseSRWLockExclusive(&term_lock);
    reset_term_input_buffer();
    return 0;
}

static long drain_term_utf8(void *buf, size_t bytes, int *event)
{
    size_t avail = term_utf8_end - term_utf8_start;
    size_t take = avail < bytes ? avail : bytes;

    if (take > 0) {
        memcpy(buf, term_utf8 + term_utf8_start, take);
        term_utf8_start += take;
        if (term_utf8_start == term_utf8_end) {
            term_utf8_start = term_utf8_end = 0;
        }
        *event = OS_TERM_DATA;
        return (long)take;
    }
    return 0;
}

/* Drain buffered UTF-8 bytes or pending overflow key repeats under term_read_lock. */
static long drain_term_buffered(void *buf, size_t bytes, int *event)
{
    if (term_utf8_start < term_utf8_end) {
        return drain_term_utf8(buf, bytes, event);
    }
    if (term_repeat_left > 0) {
        wchar_t units[1025];
        DWORD got = 0;
        DWORD take;

        if (term_held_high) {
            units[got++] = term_held_high;
            term_held_high = 0;
        }
        take = term_repeat_left > (1024u - got) ? (1024u - got) : term_repeat_left;
        term_repeat_left -= take;
        while (take-- > 0) {
            units[got++] = term_repeat_char;
        }
        if (got > 0 && units[got - 1] >= 0xD800 && units[got - 1] < 0xDC00) {
            term_held_high = units[--got];
        }
        if (got > 0) {
            term_utf8_start = 0;
            term_utf8_end = to_wtf8(units, got, term_utf8);
            return drain_term_utf8(buf, bytes, event);
        }
    }
    return 0;
}

static long term_read_pipe(HANDLE hin, void *buf, size_t bytes, int64_t microseconds, int *event)
{
    int64_t deadline = microseconds < 0 ? 0 : os_real_time() + microseconds;

    for (;;) {
        DWORD avail = 0;

        /* Serialize PeekNamedPipe + ReadFile under fd_read_locks[0] (shared
         * with ordinary stdin pipe reads) so competing readers cannot both see
         * avail > 0 and block past their timeout. */
        AcquireSRWLockExclusive(&fd_read_locks[0]);
        if (!PeekNamedPipe(hin, 0, 0, 0, &avail, 0)) {
            DWORD err = GetLastError();

            ReleaseSRWLockExclusive(&fd_read_locks[0]);
            if (err == ERROR_BROKEN_PIPE) {
                *event = OS_TERM_EOF;
                return 0;
            }
            return -(long)err;
        }
        if (avail > 0) {
            DWORD want = bytes > 0x40000000 ? 0x40000000 : (DWORD)bytes;
            DWORD got = 0;

            if (want == 0) {
                ReleaseSRWLockExclusive(&fd_read_locks[0]);
                *event = OS_TERM_DATA;
                return 0;
            }
            if (avail < want) {
                want = avail;
            }
            if (!ReadFile(hin, buf, want, &got, 0)) {
                DWORD err = GetLastError();

                ReleaseSRWLockExclusive(&fd_read_locks[0]);
                if (err == ERROR_BROKEN_PIPE) {
                    *event = OS_TERM_EOF;
                    return 0;
                }
                return -(long)err;
            }
            ReleaseSRWLockExclusive(&fd_read_locks[0]);
            if (got > 0) {
                *event = OS_TERM_DATA;
                return (long)got;
            }
            *event = OS_TERM_EOF;
            return 0;
        }
        ReleaseSRWLockExclusive(&fd_read_locks[0]);
        if (my_interrupt() && WaitForSingleObject(my_interrupt(), 0) == WAIT_OBJECT_0) {
            return -(long)ERROR_OPERATION_ABORTED;
        }
        if (microseconds == 0 || (microseconds > 0 && os_real_time() >= deadline)) {
            *event = OS_TERM_TIMEOUT;
            return 0;
        }
        {
            DWORD slice = 5;

            if (microseconds > 0) {
                int64_t rem_ms = (deadline - os_real_time() + 999) / 1000;

                if (rem_ms <= 0) {
                    *event = OS_TERM_TIMEOUT;
                    return 0;
                }
                if (rem_ms < (int64_t)slice) {
                    slice = (DWORD)rem_ms;
                }
            }
            if (my_interrupt()) {
                if (WaitForSingleObject(my_interrupt(), slice) == WAIT_OBJECT_0) {
                    return -(long)ERROR_OPERATION_ABORTED;
                }
            } else {
                Sleep(slice);
            }
        }
    }
}

static long term_read_console(HANDLE hin, void *buf, size_t bytes, int64_t microseconds, int *event)
{
    int64_t deadline = microseconds < 0 ? 0 : os_real_time() + microseconds;

    for (;;) {
        int rows = 0, cols = 0;
        HANDLE waits[2];
        DWORD nwaits = 1;
        DWORD wait_ms;
        DWORD r;

        if (os_term_size(&rows, &cols) == 0) {
            int resized = 0;

            AcquireSRWLockExclusive(&term_lock);
            if (term_raw_active && term_last_rows > 0 && term_last_cols > 0 &&
                (rows != term_last_rows || cols != term_last_cols)) {
                term_last_rows = rows;
                term_last_cols = cols;
                resized = 1;
            }
            ReleaseSRWLockExclusive(&term_lock);
            if (resized) {
                *event = OS_TERM_RESIZE;
                return 0;
            }
        }
        waits[0] = hin;
        if (my_interrupt()) {
            waits[1] = my_interrupt();
            nwaits = 2;
        }
        if (microseconds < 0) {
            wait_ms = INFINITE;
        } else if (microseconds == 0) {
            wait_ms = 0;
        } else {
            int64_t rem = deadline - os_real_time();

            if (rem <= 0) {
                wait_ms = 0;
            } else if (rem / 1000 >= INFINITE - 1) {
                wait_ms = INFINITE - 1;
            } else {
                wait_ms = (DWORD)((rem + 999) / 1000);
            }
        }
        r = WaitForMultipleObjects(nwaits, waits, FALSE, wait_ms);
        if (r == WAIT_FAILED) {
            return fail();
        }
        if (r == WAIT_TIMEOUT) {
            *event = OS_TERM_TIMEOUT;
            return 0;
        }
        if (nwaits == 2 && r == WAIT_OBJECT_0 + 1) {
            return -(long)ERROR_OPERATION_ABORTED;
        }
        /* Consume already-queued console input records under term_read_lock
         * without ever calling blocking ReadConsoleW or holding term_lock. */
        {
            wchar_t units[1025];
            DWORD got = 0;
            int have_keys = 0;
            int saw_resize = 0;

            AcquireSRWLockExclusive(&term_read_lock);
            {
                long buffered = drain_term_buffered(buf, bytes, event);

                if (buffered > 0) {
                    ReleaseSRWLockExclusive(&term_read_lock);
                    return buffered;
                }
            }
            for (;;) {
                INPUT_RECORD rec;
                DWORD count = 0;

                if (!PeekConsoleInputW(hin, &rec, 1, &count) || count == 0) {
                    break;
                }
                if (rec.EventType == WINDOW_BUFFER_SIZE_EVENT) {
                    if (have_keys) {
                        /* Deliver collected keys first; leave resize queued. */
                        break;
                    }
                    ReadConsoleInputW(hin, &rec, 1, &count);
                    saw_resize = 1;
                    break;
                }
                if (rec.EventType == KEY_EVENT && rec.Event.KeyEvent.bKeyDown &&
                    rec.Event.KeyEvent.uChar.UnicodeChar != 0) {
                    DWORD rep = rec.Event.KeyEvent.wRepeatCount ? rec.Event.KeyEvent.wRepeatCount : 1;
                    DWORD room;

                    if (have_keys && got + rep > 1024) {
                        break;
                    }
                    if (!ReadConsoleInputW(hin, &rec, 1, &count) || count == 0) {
                        break;
                    }
                    if (!have_keys) {
                        have_keys = 1;
                        if (term_held_high) {
                            units[got++] = term_held_high;
                            term_held_high = 0;
                        }
                    }
                    room = 1024 - got;
                    if (rep > room) {
                        term_repeat_char = rec.Event.KeyEvent.uChar.UnicodeChar;
                        term_repeat_left = rep - room;
                        rep = room;
                    }
                    while (rep-- > 0) {
                        units[got++] = rec.Event.KeyEvent.uChar.UnicodeChar;
                    }
                    if (term_repeat_left > 0) {
                        break;
                    }
                    continue;
                }
                /* Discard key-up, modifier-only, focus, or menu records so waits don't spin. */
                if (!ReadConsoleInputW(hin, &rec, 1, &count) || count == 0) {
                    break;
                }
            }
            if (have_keys) {
                if (got > 0 && units[got - 1] >= 0xD800 && units[got - 1] < 0xDC00) {
                    term_held_high = units[--got];
                }
                if (got > 0) {
                    term_utf8_start = 0;
                    term_utf8_end = to_wtf8(units, got, term_utf8);
                    {
                        long n = drain_term_utf8(buf, bytes, event);

                        ReleaseSRWLockExclusive(&term_read_lock);
                        return n;
                    }
                }
            }
            ReleaseSRWLockExclusive(&term_read_lock);
            if (saw_resize) {
                if (os_term_size(&rows, &cols) == 0) {
                    AcquireSRWLockExclusive(&term_lock);
                    term_last_rows = rows;
                    term_last_cols = cols;
                    ReleaseSRWLockExclusive(&term_lock);
                }
                *event = OS_TERM_RESIZE;
                return 0;
            }
        }
        if (microseconds == 0 || (microseconds > 0 && os_real_time() >= deadline)) {
            *event = OS_TERM_TIMEOUT;
            return 0;
        }
    }
}

long os_term_read(void *buf, size_t bytes, int64_t microseconds, int *event)
{
    HANDLE hin = GetStdHandle(STD_INPUT_HANDLE);
    DWORD mode;
    DWORD type;

    if (!hin || hin == INVALID_HANDLE_VALUE) {
        return -(long)ERROR_INVALID_HANDLE;
    }
    if (bytes == 0) {
        *event = OS_TERM_DATA;
        return 0;
    }
    AcquireSRWLockExclusive(&term_read_lock);
    {
        long buffered = drain_term_buffered(buf, bytes, event);

        ReleaseSRWLockExclusive(&term_read_lock);
        if (buffered > 0) {
            return buffered;
        }
    }
    type = GetFileType(hin);
    if (type == FILE_TYPE_PIPE) {
        return term_read_pipe(hin, buf, bytes, microseconds, event);
    }
    if (GetConsoleMode(hin, &mode)) {
        return term_read_console(hin, buf, bytes, microseconds, event);
    }
    {
        DWORD want = bytes > 0x40000000 ? 0x40000000 : (DWORD)bytes;
        DWORD got = 0;

        if (!ReadFile(hin, buf, want, &got, 0)) {
            if (GetLastError() == ERROR_BROKEN_PIPE) {
                *event = OS_TERM_EOF;
                return 0;
            }
            return fail();
        }
        if (got > 0) {
            *event = OS_TERM_DATA;
            return (long)got;
        }
        *event = OS_TERM_EOF;
        return 0;
    }
}

#else

typedef int os_win32_placeholder;

#endif
