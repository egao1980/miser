/* os_socket.h -- Socket helpers shared by os_posix.c and os_win32.c,
 * included after layout.h and the platform's socket headers. */

#ifndef MISER_OS_SOCKET_H
#define MISER_OS_SOCKET_H

#ifdef _WIN32
typedef ADDRINFOW os_addrinfo;
#else
typedef struct addrinfo os_addrinfo;
#endif

union address {
    struct sockaddr sa;
    struct sockaddr_in in;
    struct sockaddr_in6 in6;
    struct sockaddr_storage ss;
};

static socklen_t to_sockaddr(const struct os_address *a, union address *u)
{
    memset(u, 0, sizeof *u);
    if (a->length == 16) {
        u->in6.sin6_family = AF_INET6;
        u->in6.sin6_port = htons((unsigned short)a->port);
        memcpy(&u->in6.sin6_addr, a->bytes, 16);
        return (socklen_t)sizeof u->in6;
    }
    u->in.sin_family = AF_INET;
    u->in.sin_port = htons((unsigned short)a->port);
    memcpy(&u->in.sin_addr, a->bytes, 4);
    return (socklen_t)sizeof u->in;
}

static int from_sockaddr(const union address *u, struct os_address *a)
{
    memset(a, 0, sizeof *a);
    if (u->sa.sa_family == AF_INET6) {
        memcpy(a->bytes, &u->in6.sin6_addr, 16);
        a->length = 16;
        a->port = ntohs(u->in6.sin6_port);
        return 0;
    }
    if (u->sa.sa_family == AF_INET) {
        memcpy(a->bytes, &u->in.sin_addr, 4);
        a->length = 4;
        a->port = ntohs(u->in.sin_port);
        return 0;
    }
    return -1;
}

static int collect_addresses(const os_addrinfo *found, struct os_address **list, size_t *count)
{
    const os_addrinfo *p;
    size_t n = 0;

    for (p = found; p; p = p->ai_next) {
        n++;
    }
    *list = malloc(n * sizeof **list + 1);
    if (!*list) {
        return -1;
    }
    for (p = found; p; p = p->ai_next) {
        union address u;

        if ((p->ai_family == AF_INET || p->ai_family == AF_INET6) && p->ai_addrlen <= sizeof u) {
            memcpy(&u, p->ai_addr, p->ai_addrlen);
            if (u.sa.sa_family == AF_INET6 && u.in6.sin6_scope_id != 0) {
                continue;
            }
            if (from_sockaddr(&u, &(*list)[*count]) == 0) {
                (*count)++;
            }
        }
    }
    return 0;
}

static inline int socket_option_ids(int option, int *level, int *name)
{
    static const struct {
        int option;
        int level;
        int name;
    } table[] = {
        {MISER_SOCKET_REUSE_ADDRESS, SOL_SOCKET, SO_REUSEADDR},
        {MISER_SOCKET_NODELAY, IPPROTO_TCP, TCP_NODELAY},
        {MISER_SOCKET_KEEPALIVE, SOL_SOCKET, SO_KEEPALIVE},
        {MISER_SOCKET_BROADCAST, SOL_SOCKET, SO_BROADCAST},
        {MISER_SOCKET_IPV6_ONLY, IPPROTO_IPV6, IPV6_V6ONLY},
        {MISER_SOCKET_RECEIVE_TIMEOUT, SOL_SOCKET, SO_RCVTIMEO},
        {MISER_SOCKET_SEND_TIMEOUT, SOL_SOCKET, SO_SNDTIMEO},
        {MISER_SOCKET_RECEIVE_BUFFER, SOL_SOCKET, SO_RCVBUF},
        {MISER_SOCKET_SEND_BUFFER, SOL_SOCKET, SO_SNDBUF},
#ifdef _WIN32
        {MISER_SOCKET_EXCLUSIVE_ADDRESS, SOL_SOCKET, SO_EXCLUSIVEADDRUSE},
#endif
    };
    size_t i;

    for (i = 0; i < sizeof table / sizeof table[0]; i++) {
        if (table[i].option == option) {
            *level = table[i].level;
            *name = table[i].name;
            return 1;
        }
    }
    return 0;
}

#endif
