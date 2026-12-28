/* image.c -- Loading and saving images.
 *
 * The image is mapped copy-on-write at its preferred base, so its pages
 * are shared between processes and read only when touched. If that
 * address is taken, the image is mapped elsewhere and every pointer
 * into it is relocated. An image that a tool moved to an offset that
 * cannot be mapped is read into memory and relocated.
 *
 * A world is code that the VM trusts: loading checks the header and that the
 * sections lie within the file, and walks the objects, checking their
 * structure, on a 32-bit VM, when it must relocate them, or before
 * RUN-WORLD or --relayout commits to a world.
 *
 * Saving lays out the objects reachable from the roots in the order a
 * breadth-first traversal finds them, then writes them there, so that
 * an image depends only on its objects and not on their addresses. With
 * a profile of a session, it lays out the objects that the session used
 * first, in that order too.
 */

#include <stdio.h>
#include <stdlib.h>

#include "miser.h"

_Static_assert(MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_COUNT <= MISER_IMAGE_HEADER_WORDS,
               "the roots fit in the image header");

static int fail(const char *path, const char *problem)
{
    char text[512];

    snprintf(text, sizeof text, "miser: %s: %s\n", path, problem);
    os_write(2, text, strlen(text));
    image_unload();
    return -1;
}

/* Write all bytes to fd, continuing past partial counts and interrupts so
 * callers get the real OS error code on failure. */
static long write_all(long fd, const void *buf, size_t bytes)
{
    const char *at = buf;
    size_t done = 0;

    while (done < bytes) {
        long n = os_write(fd, at + done, bytes - done);

        if (n < 0) {
            if (os_error_kind(n) == OS_ERROR_INTERRUPTED) {
                continue;
            }
            return n;
        }
        if (n == 0) {
            return os_invalid();
        }
        done += (size_t)n;
    }
    return 0;
}

/* v moved by delta if it points into the image saved at from. */
static value relocated(value v, uint64_t from, uint64_t span, uint64_t delta)
{
    return is_pointer(v) && (v & ~(value)MISER_LOWTAG_MASK) - from < span ? v + delta : v;
}

/* Whether v, a word of the image im saved at from, whose objects start
 * at the words that the bitmap starts marks, is an immediate or points
 * to an object of the image: a cons of the cons segment, or another
 * object at its start. */
static int image_value(const struct image *im, uint64_t from, const uint64_t *starts, value v)
{
    uint64_t at = (uint64_t)(v & ~(value)MISER_LOWTAG_MASK) - from;

    if (!is_pointer(v)) {
        return 1;
    }
    if (is_cons(v)) {
        return im->conses_bytes && at >= im->conses_offset &&
               at - im->conses_offset < im->conses_bytes &&
               (at - im->conses_offset) % (2 * WORD_BYTES) == 0;
    }
    return at < im->objects_bytes && at % WORD_BYTES == 0 &&
           (starts[at / WORD_BYTES / 64] >> (at / WORD_BYTES % 64) & 1);
}

/* Check the objects of the image im, mapped at im->base and saved at
 * from: that they fill their section exactly, with sizes that their
 * length words agree with; that each card's entry of the object-start
 * table goes back to the start of the object the card starts in; that
 * every word that holds a value, in an object, a cons, or a root of the
 * header h, is an immediate or points to an object of the image; and that
 * a string's bytes in another object are in a string buffer. This makes
 * a damaged image safe to trace, not its code safe to run. */
static int check_objects(const struct image *im, uint64_t from, const uint64_t *h)
{
    value *base = (value *)im->base, *p;
    value *end = (value *)(im->base + im->objects_bytes);
    value *conses = (value *)(im->base + im->conses_offset);
    size_t words = im->objects_bytes / WORD_BYTES;
    size_t card_words = MISER_CARD_BYTES / WORD_BYTES;
    size_t card = 0, i;
    uint64_t *starts = calloc(words / 64 + 1, sizeof *starts);
    uint32_t mask;
    struct shape s;
    int ok = starts != 0;

    for (p = base; ok && p < end; p += s.words) {
        size_t at = (size_t)(p - base);

        if (!object_shape_within(p, end, &s)) {
            ok = 0;
            break;
        }
        for (; ok && card * card_words < at + s.words; card++) {
            ok = im->starts[card] == card * card_words - at;
        }
        starts[at / 64] |= (uint64_t)1 << at % 64;
    }
    for (p = base; ok && p < end; p += s.words) {
        object_shape(p, &s);
        for (mask = (s.tagged | s.weak) >> 1, i = 1; ok && mask && i < s.words; i++, mask >>= 1) {
            if (mask & 1) {
                ok = image_value(im, from, starts, p[i]);
            }
        }
        for (i = s.tail_start; ok && i < s.tail_end; i++) {
            ok = image_value(im, from, starts, p[i]);
        }
        if (ok && header_widetag(p[0]) == MISER_WIDETAG_STRING &&
            (p[0] & HEADER_FLAG(MISER_FLAG_INDIRECT))) {
            ok = is_headered(p[1]) &&
                 header_widetag(base[((p[1] & ~(value)MISER_LOWTAG_MASK) - from) / WORD_BYTES]) ==
                     MISER_WIDETAG_STRING_BUFFER;
        }
    }
    for (i = 0; ok && i < im->conses_bytes / WORD_BYTES; i++) {
        ok = image_value(im, from, starts, conses[i]);
    }
    for (i = 0; ok && i < MISER_ROOT_COUNT; i++) {
        ok = image_value(im, from, starts, h[MISER_IMAGE_HEADER_ROOTS + i]);
    }
    free(starts);
    return ok;
}

/* Relocate the image saved at from by delta. */
static void relocate(struct image *im, uint64_t from, uint64_t delta)
{
    value *p = (value *)im->base;
    value *end = (value *)(im->base + im->objects_bytes);
    value *conses = (value *)(im->base + im->conses_offset);
    uint32_t mask;
    size_t i;

    for (; p < end; p += object_words(p)) {
        struct shape s;

        object_shape(p, &s);
        for (mask = (s.tagged | s.weak) >> 1, i = 1; mask && i < s.words; i++, mask >>= 1) {
            if (mask & 1) {
                p[i] = relocated(p[i], from, im->span, delta);
            }
        }
        for (i = s.tail_start; i < s.tail_end; i++) {
            p[i] = relocated(p[i], from, im->span, delta);
        }
    }
    for (i = 0; i < im->conses_bytes / WORD_BYTES; i++) {
        conses[i] = relocated(conses[i], from, im->span, delta);
    }
}

/* Whether the bytes at offset lie within a file of size bytes. */
static int in_file(uint64_t offset, uint64_t bytes, uint64_t size)
{
    return offset <= size && bytes <= size - offset;
}

/* Map bytes at offset of the file open on fd, which need not be a
 * multiple of the system's alignment, into *map; return their address,
 * or 0 on failure. Mapping from the page before them, rather than from a
 * multiple of 64 KB, maps none of the cons segment a second time. */
static const void *map_section(long fd, uint64_t offset, size_t bytes, void **map,
                               size_t *map_bytes)
{
    uint64_t at = offset / os_map_alignment() * os_map_alignment();

    if (offset - at + bytes > PTRDIFF_MAX) {
        return 0;
    }
    *map_bytes = (size_t)(offset - at) + bytes;
    *map = os_map_file(fd, at, *map_bytes, 0);
    return *map ? (const char *)*map + (offset - at) : 0;
}

/* Map the span bytes of the objects of an image at offset of the file
 * open on fd, at want if it can; or, if offset is not a multiple of the
 * system's alignment, which a tool that strips a program can make it,
 * read them into memory, setting *copied. Return their address, or 0. */
static char *map_objects(long fd, uint64_t offset, size_t span, void *want, int *copied)
{
    char *p;

    *copied = offset % os_map_alignment() != 0;
    if (!*copied) {
        return os_map_file(fd, offset, span, want);
    }
    p = os_reserve(span, MISER_SEGMENT_ALIGNMENT);
    if (p && (os_commit(p, span) != 0 || os_read_file(fd, offset, p, span) != 0)) {
        os_release(p, span);
        p = 0;
    }
    return p;
}

/* Undo map_objects. */
static void unmap_objects(char *base, size_t span, int copied)
{
    if (copied) {
        os_release(base, span);
    } else {
        os_unmap_file(base, span);
    }
}

/* Whether path names a file. */
static int exists(const char *path)
{
    struct os_stat st;

    return os_stat(path, &st) == 0;
}

/* A new string of the first bytes of a followed by b, or 0. */
static char *concatenate(const char *a, size_t bytes, const char *b)
{
    size_t more = strlen(b) + 1;
    char *s = malloc(bytes + more);

    if (s) {
        memcpy(s, a, bytes);
        memcpy(s + bytes, b, more);
    }
    return s;
}

char *image_world_name(const char *name)
{
    const char *p;
    size_t directory = 0;
    int extension = 0;

    /* A dot that starts the last component, as in .miser, does not start
     * an extension. */
    for (p = name; *p; p++) {
        if (strchr(OS_SEPARATORS, *p)) {
            directory = (size_t)(p - name) + 1;
            extension = 0;
        } else if (*p == '.' && (size_t)(p - name) > directory) {
            extension = 1;
        }
    }
    if (!extension && !exists(name)) {
        char *world = concatenate(name, strlen(name), ".mir");

        if (!world || exists(world)) {
            return world;
        }
        free(world);
    }
    return concatenate(name, strlen(name), "");
}

/* The VM locates the embedded image from the file headers rather than
 * asking the system loader. The formats match WRITE-PROGRAM in Lisp. */

static uint32_t le16(const unsigned char *p)
{
    return (uint32_t)p[0] | (uint32_t)p[1] << 8;
}

static uint32_t le32(const unsigned char *p)
{
    return le16(p) | le16(p + 2) << 16;
}

static uint64_t le64(const unsigned char *p)
{
    return le32(p) | (uint64_t)le32(p + 4) << 32;
}

/* Read bytes at offset of the file of size bytes open on fd into a new
 * buffer, or return 0. */
static unsigned char *read_new(long fd, uint64_t size, uint64_t offset, uint64_t bytes)
{
    unsigned char *p;

    if (!in_file(offset, bytes, size) || bytes > ((uint64_t)1 << 26)) {
        return 0;
    }
    p = malloc(bytes ? (size_t)bytes : 1);
    if (p && os_read_file(fd, offset, p, (size_t)bytes) != 0) {
        free(p);
        p = 0;
    }
    return p;
}

/* PE: the bytes before the certificate table, if the file is signed. */
static int pe_section(long fd, uint64_t size, uint64_t *from, uint64_t *end)
{
    unsigned char dos[64], nt[24 + 152];
    const unsigned char *directories;
    uint64_t pe;

    if (os_read_file(fd, 0, dos, sizeof dos) != 0 || dos[0] != 'M' || dos[1] != 'Z') {
        return 0;
    }
    pe = le32(dos + 0x3C);
    if (!in_file(pe, sizeof nt, size) || os_read_file(fd, pe, nt, sizeof nt) != 0 ||
        memcmp(nt, "PE\0\0", 4) != 0 || (le16(nt + 24) != 0x10B && le16(nt + 24) != 0x20B)) {
        return 0;
    }
    directories = nt + 24 + (le16(nt + 24) == 0x10B ? 96 : 112);
    if (le32(directories - 4) <= 4 || le32(directories + 36) == 0) {
        return 0;
    }
    *from = 0;
    *end = le32(directories + 32);
    return *end <= size;
}

static uint64_t elf_word(const unsigned char *p, unsigned width)
{
    return width == 4 ? le32(p) : le64(p);
}

/* ELF: the SHT_NOTE section .note.miser. */
static int elf_section(long fd, uint64_t size, uint64_t *from, uint64_t *end)
{
    unsigned char e[64], *sh, *names = 0;
    const unsigned char *fields;
    uint64_t names_bytes = 0;
    unsigned width, stride, offset, count, i;
    int found = 0;

    if (os_read_file(fd, 0, e, sizeof e) != 0 || memcmp(e, "\177ELF", 4) != 0 ||
        (e[4] != 1 && e[4] != 2) || e[5] != 1) {
        return 0;
    }
    width = e[4] == 1 ? 4 : 8;
    stride = width == 4 ? 40 : 64;
    offset = width == 4 ? 0x10 : 0x18;  /* sh_offset, followed by sh_size */
    fields = e + (width == 4 ? 0x2E : 0x3A);  /* e_shentsize, e_shnum, e_shstrndx */
    count = le16(fields + 2);
    if (le16(fields) != stride || le16(fields + 4) >= count) {
        return 0;
    }
    sh = read_new(fd, size, elf_word(e + (width == 4 ? 0x20 : 0x28), width), count * stride);
    if (sh) {
        const unsigned char *s = sh + stride * le16(fields + 4);

        names_bytes = elf_word(s + offset + width, width);
        names = read_new(fd, size, elf_word(s + offset, width), names_bytes);
    }
    for (i = 0; names && i < count && !found; i++) {
        const unsigned char *s = sh + stride * i;
        uint64_t name = le32(s), name_end = name + sizeof ".note.miser";

        if (le32(s + 4) == 7 && name_end <= names_bytes &&
            memcmp(names + name, ".note.miser", sizeof ".note.miser") == 0) {
            uint64_t bytes = elf_word(s + offset + width, width);

            *from = elf_word(s + offset, width);
            *end = *from + bytes;
            found = in_file(*from, bytes, size);
        }
    }
    free(names);
    free(sh);
    return found;
}

/* Mach-O: the section __miser of the segment __MISER. */
static int macho_section(long fd, uint64_t size, uint64_t *from, uint64_t *end)
{
    unsigned char h[32], *commands;
    uint64_t bytes, at;
    uint32_t n;
    int found = 0;

    if (os_read_file(fd, 0, h, sizeof h) != 0 || le32(h) != 0xFEEDFACF) {
        return 0;
    }
    bytes = le32(h + 20);
    commands = read_new(fd, size, sizeof h, bytes);
    for (n = le32(h + 16), at = 0; commands && n > 0 && !found && at + 8 <= bytes; n--) {
        const unsigned char *c = commands + at;
        uint64_t length = le32(c + 4);
        uint32_t sections, i;

        if (length < 8 || length > bytes - at) {
            break;
        }
        if (le32(c) == 0x19 && length >= 72 && memcmp(c + 8, "__MISER\0", 8) == 0) {
            sections = le32(c + 64);
            for (i = 0; i < sections && 72 + 80 * (uint64_t)(i + 1) <= length && !found; i++) {
                const unsigned char *s = c + 72 + 80 * i;

                if (memcmp(s, "__miser\0", 8) == 0) {
                    *from = le32(s + 48);
                    *end = *from + le64(s + 40);
                    found = in_file(*from, le64(s + 40), size);
                }
            }
        }
        at += length;
    }
    free(commands);
    return found;
}

/* Whether a trailer ends at end, after the start of its image, which is
 * at or after from and at a multiple of 8 bytes: at a multiple of
 * SEGMENT-ALIGNMENT where Miser writes it, but a tool that strips an ELF
 * program can move its section. */
static int trailer(long fd, uint64_t from, uint64_t end, uint64_t *start)
{
    unsigned char t[MISER_PROGRAM_TRAILER_WORDS * WORD_BYTES];
    uint64_t at;

    if (end < from || end - from < sizeof t || os_read_file(fd, end - sizeof t, t, sizeof t) != 0 ||
        le64(t) != MISER_PROGRAM_MAGIC) {
        return 0;
    }
    at = end - sizeof t;
    if (le64(t + 8) > at - from || (at - le64(t + 8)) % WORD_BYTES != 0) {
        return 0;
    }
    *start = at - le64(t + 8);
    return 1;
}

int image_embedded(long fd, uint64_t *start)
{
    int64_t size = fd < 0 ? -1 : os_file_size(fd);
    uint64_t from = 0, end = 0;

    if (size < 0) {
        return 0;
    }
    if ((pe_section(fd, (uint64_t)size, &from, &end) ||
         elf_section(fd, (uint64_t)size, &from, &end) ||
         macho_section(fd, (uint64_t)size, &from, &end)) &&
        trailer(fd, from, end, start)) {
        return 1;
    }
    return trailer(fd, 0, (uint64_t)size, start);
}

/* Why the image header h cannot be loaded, in why, of size bytes, or 0. */
static const char *header_problem(const uint64_t *h, char *why, size_t bytes)
{
    if (h[MISER_IMAGE_HEADER_MAGIC] != MISER_IMAGE_MAGIC) {
        return "not a Miser image";
    }
    if (h[MISER_IMAGE_HEADER_ABI] != MISER_ABI_FINGERPRINT) {
        snprintf(why, bytes,
                 "the world was built for ABI %016llx, but this VM has ABI %016llx; "
                 "they come from different builds",
                 (unsigned long long)h[MISER_IMAGE_HEADER_ABI],
                 (unsigned long long)MISER_ABI_FINGERPRINT);
        return why;
    }
    return 0;
}

/* Where the sections of an image are in its file. */
struct extents {
    uint64_t objects, starts, cold;
};

/* Set the sizes of the sections of im and where they are in a file or
 * buffer of size bytes in *e from the header h at offset start, checking
 * every extent without overflow, since a mapping that passes the end of
 * the file faults when touched. Return why the image cannot be loaded,
 * in why, of size bytes, or 0. */
static const char *parse_header(const uint64_t *h, uint64_t size, uint64_t start,
                                struct image *im, struct extents *e, char *why, size_t bytes)
{
    const uint64_t max_span = PTRDIFF_MAX;
    uint64_t base;
    const char *problem = header_problem(h, why, bytes);

    if (problem) {
        return problem;
    }
    /* File offsets and saved addresses stay 64-bit. Byte distances
     * within each mapping must fit in ptrdiff_t. Objects and conses
     * share a single mapping. */
    if (h[MISER_IMAGE_HEADER_OBJECTS_BYTES] > max_span ||
        h[MISER_IMAGE_HEADER_CONSES_OFFSET] > max_span ||
        h[MISER_IMAGE_HEADER_CONSES_BYTES] > max_span - h[MISER_IMAGE_HEADER_CONSES_OFFSET] ||
        h[MISER_IMAGE_HEADER_CARDS_COUNT] > max_span / sizeof *im->starts ||
        h[MISER_IMAGE_HEADER_COLD_BYTES] > max_span) {
        return "image too large for this VM";
    }
    if (!valid_stack_size(h[MISER_IMAGE_HEADER_CONTROL_STACK_SIZE])) {
        return "invalid control stack size";
    }
    base = h[MISER_IMAGE_HEADER_PREFERRED_BASE];
    e->objects = start + h[MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET];
    e->starts = start + h[MISER_IMAGE_HEADER_CARDS_FILE_OFFSET];
    e->cold = start + h[MISER_IMAGE_HEADER_COLD_FILE_OFFSET];
    im->preferred_base = base;
    im->objects_bytes = (size_t)h[MISER_IMAGE_HEADER_OBJECTS_BYTES];
    im->conses_offset = (size_t)h[MISER_IMAGE_HEADER_CONSES_OFFSET];
    im->conses_bytes = (size_t)h[MISER_IMAGE_HEADER_CONSES_BYTES];
    im->starts_count = (size_t)h[MISER_IMAGE_HEADER_CARDS_COUNT];
    im->cold_bytes = (size_t)h[MISER_IMAGE_HEADER_COLD_BYTES];
    im->control_stack_bytes = (size_t)h[MISER_IMAGE_HEADER_CONTROL_STACK_SIZE] * 1024 * 1024;
    im->span = im->conses_bytes ? im->conses_offset + im->conses_bytes : im->objects_bytes;
    if (!base || base % MISER_SEGMENT_ALIGNMENT || start % WORD_BYTES ||
        h[MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET] % MISER_SEGMENT_ALIGNMENT ||
        im->conses_offset % MISER_CARD_BYTES || im->objects_bytes % WORD_BYTES ||
        im->conses_bytes % (2 * WORD_BYTES) || e->starts % 4 || !im->span ||
        (im->conses_bytes && im->conses_offset < im->objects_bytes) ||
        base + im->span < base || base > UINT64_MAX - MISER_SEGMENT_ALIGNMENT ||
        e->objects < start || e->starts < start || e->cold < start ||
        !in_file(e->objects, im->span, size) ||
        im->starts_count < ((uint64_t)im->objects_bytes + MISER_CARD_BYTES - 1) / MISER_CARD_BYTES ||
        im->starts_count > size / sizeof *im->starts ||
        !in_file(e->starts, im->starts_count * sizeof *im->starts, size) ||
        !in_file(e->cold, im->cold_bytes, size) ||
        h[MISER_IMAGE_HEADER_ROOT_COUNT] < MISER_ROOT_COUNT ||
        h[MISER_IMAGE_HEADER_ROOT_COUNT] > MISER_IMAGE_HEADER_WORDS - MISER_IMAGE_HEADER_ROOTS) {
        return "malformed image header";
    }
    return 0;
}

/* Read the header of the image at start of the file open on fd into h,
 * of MISER_IMAGE_HEADER_WORDS words, and check it with parse_header. */
static const char *read_header(long fd, uint64_t start, uint64_t *h, struct image *im,
                               struct extents *e, char *why, size_t bytes)
{
    int64_t length = fd < 0 ? -1 : os_file_size(fd);

    if (length < 0 || !in_file(start, MISER_IMAGE_HEADER_WORDS * WORD_BYTES, (uint64_t)length) ||
        os_read_file(fd, start, h, MISER_IMAGE_HEADER_WORDS * WORD_BYTES) != 0) {
        return "cannot read the image";
    }
    return parse_header(h, (uint64_t)length, start, im, e, why, bytes);
}

/* Whether v is a symbol in the object section of the image. */
static int image_symbol(const struct image *im, value v)
{
    uint64_t at = (uint64_t)(v & ~(value)MISER_LOWTAG_MASK) - (uint64_t)(uintptr_t)im->base;

    return is_headered(v) && at < im->objects_bytes &&
           layout_words(MISER_WIDETAG_SYMBOL, 0) <= (im->objects_bytes - at) / WORD_BYTES &&
           is_type(v, MISER_WIDETAG_SYMBOL);
}

int image_check(long fd, uint64_t start, char *why, size_t bytes)
{
    uint64_t h[MISER_IMAGE_HEADER_WORDS];
    struct image im = {0};
    struct extents e;
    void *starts_map = 0;
    size_t starts_map_bytes = 0;
    const char *problem = read_header(fd, start, h, &im, &e, why, bytes);

    if (!problem) {
        im.base = map_objects(fd, e.objects, im.span, 0, &im.copied);
        if (im.base && im.starts_count) {
            im.starts = map_section(fd, e.starts, im.starts_count * sizeof *im.starts,
                                    &starts_map, &starts_map_bytes);
        }
        if (!im.base || (im.starts_count && !im.starts)) {
            problem = "cannot map the image";
        } else {
            uint64_t delta = (uint64_t)(uintptr_t)im.base - im.preferred_base;

            if (!check_objects(&im, im.preferred_base, h)) {
                problem = "malformed object segment";
            } else if (!image_symbol(&im, h[MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_NIL] + delta) ||
                       !image_symbol(&im, h[MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_T] + delta)) {
                problem = "NIL or T is not a symbol of the image";
            }
        }
        if (im.base) {
            unmap_objects(im.base, im.span, im.copied);
        }
        if (starts_map) {
            os_unmap_file(starts_map, starts_map_bytes);
        }
    }
    if (problem && problem != why) {
        snprintf(why, bytes, "%s", problem);
    }
    return problem == 0;
}

int image_rebase(unsigned char *data, size_t size, uint64_t new_base, char *why, size_t bytes)
{
    uint64_t h[MISER_IMAGE_HEADER_WORDS];
    struct image im = {0};
    struct extents e = {0};
    const char *problem = 0;

    if ((uintptr_t)data % WORD_BYTES != 0 || size < sizeof h) {
        problem = "not a Miser image";
    } else {
        memcpy(h, data, sizeof h);
        problem = parse_header(h, size, 0, &im, &e, why, bytes);
    }
    if (!problem && (!new_base || new_base % MISER_SEGMENT_ALIGNMENT ||
                     new_base + im.span < new_base ||
                     new_base > UINT64_MAX - MISER_SEGMENT_ALIGNMENT)) {
        problem = "invalid preferred base";
    }
    if (!problem) {
        uint64_t from = im.preferred_base;
        uint64_t to_buf;

        im.base = (char *)(data + (size_t)e.objects);
        im.starts = (const void *)(data + (size_t)e.starts);
        to_buf = (uint64_t)(uintptr_t)im.base - from;
        if (!check_objects(&im, from, h)) {
            problem = "malformed object segment";
        } else if (!image_symbol(&im, h[MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_NIL] + to_buf) ||
                   !image_symbol(&im, h[MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_T] + to_buf)) {
            problem = "NIL or T is not a symbol of the image";
        } else if (new_base != from) {
            uint64_t delta = new_base - from;
            size_t i;

            relocate(&im, from, delta);
            h[MISER_IMAGE_HEADER_PREFERRED_BASE] = new_base;
            for (i = 0; i < MISER_ROOT_COUNT; i++) {
                h[MISER_IMAGE_HEADER_ROOTS + i] =
                    relocated(h[MISER_IMAGE_HEADER_ROOTS + i], from, im.span, delta);
            }
            memcpy(data, h, sizeof h);
        }
    }
    if (problem && problem != why) {
        snprintf(why, bytes, "%s", problem);
    }
    return problem == 0;
}

/* Profiles. A VM built with
 * MISER_PROFILE_IMAGE, when the environment variable MISER_PROFILE_IMAGE
 * names a file, records the objects of the image that the program reads
 * and the words of it that it writes, and writes them to that file when
 * the program exits: three words, PROFILE_MAGIC, the image's span, and a
 * hash of the image as loaded, then a bit per word of the image for the
 * objects read, at their first words, and one for the words written.
 * Saving with a profile of the loaded image lays out the objects written
 * first, then those read, then the others, so that a session like the
 * recorded one touches as few pages of the saved image as it can. */

#define PROFILE_MAGIC UINT64_C(0x465250524553494D)   /* "MISERPRF" */

static struct {
    uint64_t *read;
    uint64_t *written;
} profile;

static size_t profile_words(void)
{
    return (vm.image.span / WORD_BYTES + 63) / 64;
}

/* A hash of the image's words, as FNV-1a hashes bytes, so that a profile
 * lays out only the image that it was recorded with. */
static uint64_t image_hash(const value *p)
{
    uint64_t h = UINT64_C(0xCBF29CE484222325);
    size_t i;

    for (i = 0; i < vm.image.span / WORD_BYTES; i++) {
        h = (h ^ p[i]) * UINT64_C(0x100000001B3);
    }
    return h;
}

#ifdef MISER_PROFILE_IMAGE
static char *profile_path;
static value *profile_original;

static void profile_mark(uint64_t *bits, const void *p)
{
    size_t at = image_offset(p);

    if (bits && at < vm.image.span) {
        bits[at / WORD_BYTES / 64] |= (uint64_t)1 << (at / WORD_BYTES % 64);
    }
}

void image_profile_read(const void *p)
{
    profile_mark(profile.read, p);
}

void image_profile_write(const void *p)
{
    profile_mark(profile.written, p);
}

/* Count as written the words that differ from the image as loaded too,
 * which catches stores that bypass the write barrier, and write the file. */
static void profile_finish(void)
{
    const value *now = (const value *)vm.image.base;
    uint64_t h[3];
    size_t i, n = profile_words();
    long fd;
    int ok;

    if (!profile.read || !profile_path) {
        return;
    }
    for (i = 0; i < vm.image.span / WORD_BYTES; i++) {
        if (now[i] != profile_original[i]) {
            profile.written[i / 64] |= (uint64_t)1 << (i % 64);
        }
    }
    h[0] = PROFILE_MAGIC;
    h[1] = vm.image.span;
    h[2] = image_hash(profile_original);
    fd = os_open(profile_path, MISER_OPEN_OUTPUT | MISER_OPEN_CREATE | MISER_OPEN_TRUNCATE);
    ok = fd >= 0 && write_all(fd, h, sizeof h) == 0 &&
         write_all(fd, profile.read, n * 8) == 0 &&
         write_all(fd, profile.written, n * 8) == 0;
    if (fd >= 0 && os_close(fd) < 0) {
        ok = 0;
    }
    if (!ok) {
        fprintf(stderr, "miser: cannot write the profile %s\n", profile_path);
    }
}

static void profile_start(void)
{
    static int registered;
    size_t n = profile_words();

    free(profile_path);
    profile_path = os_getenv("MISER_PROFILE_IMAGE");
    if (!profile_path) {
        return;
    }
    free(profile.read);
    free(profile.written);
    free(profile_original);
    profile.read = calloc(n, 8);
    profile.written = calloc(n, 8);
    profile_original = malloc(vm.image.span);
    if (!profile.read || !profile.written || !profile_original) {
        vm_fatal("out of memory for the profile");
    }
    memcpy(profile_original, vm.image.base, vm.image.span);
    if (!registered) {
        registered = 1;
        atexit(profile_finish);
    }
}
#endif

int image_read_profile(const char *path)
{
    size_t n = profile_words();
    uint64_t h[3];
    long fd = os_open(path, MISER_OPEN_INPUT);
    int ok;

    free(profile.read);
    free(profile.written);
    profile.read = malloc(n * 8);
    profile.written = malloc(n * 8);
    ok = fd >= 0 && profile.read && profile.written && os_read_file(fd, 0, h, sizeof h) == 0 &&
         h[0] == PROFILE_MAGIC && h[1] == vm.image.span &&
         h[2] == image_hash((const value *)vm.image.base) &&
         os_read_file(fd, sizeof h, profile.read, n * 8) == 0 &&
         os_read_file(fd, sizeof h + n * 8, profile.written, n * 8) == 0;
    if (fd >= 0) {
        os_close(fd);
    }
    if (!ok) {
        free(profile.read);
        free(profile.written);
        profile.read = profile.written = 0;
        fprintf(stderr, "miser: %s: not a profile of this world\n", path);
        return -1;
    }
    return 0;
}

static int map_image(long fd, const char *path, uint64_t start)
{
    struct image *im = &vm.image;
    uint64_t h[MISER_IMAGE_HEADER_WORDS];
    uint64_t base, delta;
    struct extents e;
    size_t page = os_page_size();
    size_t i;

    image_unload();
    {
        char why[192];
        const char *problem = read_header(fd, start, h, im, &e, why, sizeof why);

        if (problem) {
            return fail(path, problem);
        }
    }
    base = im->preferred_base;
    im->base = map_objects(fd, e.objects, im->span,
                           base <= UINTPTR_MAX - (im->span - 1) ? (void *)(uintptr_t)base : 0,
                           &im->copied);
    if (!im->base) {
        return fail(path, "cannot map the image");
    }
    if (im->starts_count) {
        im->starts = map_section(fd, e.starts, im->starts_count * sizeof *im->starts,
                                 &im->starts_map, &im->starts_map_bytes);
        if (!im->starts) {
            return fail(path, "cannot map the object-start table");
        }
    }
    if (im->cold_bytes) {
        im->cold = map_section(fd, e.cold, im->cold_bytes, &im->cold_map,
                               &im->cold_map_bytes);
        if (!im->cold) {
            return fail(path, "cannot map the cold section");
        }
    }
    im->cards_count = 1 + (im->span - 1) / MISER_CARD_BYTES;
    im->cards_bytes = (im->cards_count + page - 1) / page * page;
    im->cards = (atomic_uchar *)os_reserve(im->cards_bytes, page);
    if (!im->cards || os_commit((void *)im->cards, im->cards_bytes) != 0) {
        return fail(path, "cannot allocate the card table");
    }
    if (add_cards(im->base, im->span) != 0) {
        return fail(path, "cannot allocate the card table");
    }
    clear_cards(im->base, im->span);
    delta = (uint64_t)(uintptr_t)im->base - base;
    /* A narrow VM must also check that object lengths fit its indices,
     * even for a world whose preferred address happens to be available. */
    if ((delta || sizeof(size_t) < WORD_BYTES) && !check_objects(im, base, h)) {
        return fail(path, "malformed object segment");
    }
    if (delta) {
        relocate(im, base, delta);
    }
    for (i = 0; i < MISER_ROOT_COUNT; i++) {
        vm.roots[i] = relocated(h[MISER_IMAGE_HEADER_ROOTS + i], base, im->span, delta);
    }
    vm.nil = vm.roots[MISER_ROOT_NIL];
    vm.t = vm.roots[MISER_ROOT_T];
    if (!image_symbol(im, vm.nil) || !image_symbol(im, vm.t)) {
        return fail(path, "NIL or T is not a symbol of the image");
    }
    im->relocations += delta != 0;
#ifdef MISER_PROFILE_IMAGE
    if (!delta) {
        profile_start();
    }
#endif
    return 0;
}

int image_load(long fd, const char *path, uint64_t start)
{
    int status = map_image(fd, path, start);

    if (status == 0 && os_mapping_needs_fd(fd)) {
        vm.image.backing_fd = fd;
    } else if (fd >= 0) {
        os_close(fd);
    }
    return status;
}

void image_unload(void)
{
    struct image *im = &vm.image;
    unsigned long relocations = im->relocations;

#ifdef MISER_JIT
    jit_sweep(1, 0);
#endif
    if (im->base) {
        unmap_objects(im->base, im->span, im->copied);
    }
    if (im->starts_map) {
        os_unmap_file(im->starts_map, im->starts_map_bytes);
    }
    if (im->cold_map) {
        os_unmap_file(im->cold_map, im->cold_map_bytes);
    }
    if (im->backing_fd) {
        os_close(im->backing_fd);
    }
    if (im->cards) {
        os_release((void *)im->cards, im->cards_bytes);
    }
    free(profile.read);
    free(profile.written);
    profile.read = profile.written = 0;
    memset(im, 0, sizeof *im);
    im->relocations = relocations;
}

/* The relocation counter: root RELOCATION-COUNTER, plus 1 if the image
 * was relocated. A saved image's root is 2 more than the loaded one's,
 * so the counter changes whenever objects move. */

static int64_t counter_root(void)
{
    value c = word_load(&vm.roots[MISER_ROOT_RELOCATION_COUNTER]);

    return is_fixnum(c) ? fixnum_value(c) : 0;
}

int64_t relocation_counter(void)
{
    return counter_root() + (int64_t)vm.image.relocations;
}

/* Saving. Each object reachable from the roots gets an offset in its
 * segment in the order a breadth-first traversal finds it: the roots
 * in order, then the words of each object and cons in order, objects
 * before conses. Weak objects are traced as a collection traces them.
 * A hash table keyed by the objects' addresses holds their offsets, so
 * that the heap itself does not change. */

struct list {
    value *items;
    size_t count, capacity;
};

struct byte_buf {
    unsigned char *bytes;
    size_t count, capacity;
};

struct entry {
    uintptr_t key;      /* an object's address, or 0 */
    uint64_t offset;    /* its offset in its segment of the new image */
};

/* The state of one save. */
static struct {
    value roots[MISER_ROOT_COUNT];  /* the new image's */
    uint64_t base, conses_offset, objects_bytes, conses_bytes;
    struct list objects, conses;    /* in the order laid out */
    struct list weak_vectors;       /* in the order found */
    struct list records;            /* debug-info for the cold section, in order */
    uint64_t records_bytes, records_written;
    struct byte_buf rebuilt_cold;   /* rebuilt cold section when scrubbing */
    struct list rebuilt_infos;      /* per-template debug-info values when rebuilding */
    size_t rebuilt_index;
    struct entry *table;
    size_t mask;
    value *copy;                    /* the object being written */
    size_t copy_words;
    long fd;
    uint64_t written;
    size_t buffered;
    int failed;
    long error;                     /* the system's code for the failure */
    int omit_cold;
    int omit_docstrings;
    int omit_sources;
    int omit_lambda_lists;
    int rebuild_cold;
    uint64_t control_stack_mb;
    unsigned char buffer[65536];
} sv;

/* The save fails, for the system's reason code. */
static void failure(long code)
{
    if (!sv.failed) {
        sv.error = code;
    }
    sv.failed = 1;
}

static int add(struct list *l, value v)
{
    if (l->count == l->capacity) {
        size_t n = l->capacity ? 2 * l->capacity : 1024;
        value *items = realloc(l->items, n * sizeof *items);

        if (!items) {
            return -1;
        }
        l->items = items;
        l->capacity = n;
    }
    l->items[l->count++] = v;
    return 0;
}

static size_t find(uintptr_t key)
{
    size_t i = (size_t)(((uint64_t)key >> 3) * UINT64_C(0x9E3779B97F4A7C15) >> 32) & sv.mask;

    while (sv.table[i].key && sv.table[i].key != key) {
        i = (i + 1) & sv.mask;
    }
    return i;
}

/* Keep the table at most half full with one more entry. */
static int make_room(void)
{
    struct entry *old = sv.table;
    size_t size = old ? sv.mask + 1 : 0;
    size_t i;

    if (2 * (sv.objects.count + sv.conses.count + 1) <= size) {
        return 0;
    }
    sv.table = calloc(size ? 2 * size : 4096, sizeof *sv.table);
    if (!sv.table) {
        sv.table = old;
        return -1;
    }
    sv.mask = (size ? 2 * size : 4096) - 1;
    for (i = 0; i < size; i++) {
        if (old[i].key) {
            sv.table[find(old[i].key)] = old[i];
        }
    }
    free(old);
    return 0;
}

static int placed(value v)
{
    return !is_pointer(v) || sv.table[find((uintptr_t)obj(v))].key != 0;
}

/* Lay out v if it is an object not yet laid out; return 1 if this did. */
static int place(value v)
{
    uintptr_t key = (uintptr_t)obj(v);
    struct entry *e;

    if (sv.failed || placed(v)) {
        return 0;
    }
    if (make_room() != 0 || add(is_cons(v) ? &sv.conses : &sv.objects, v) != 0) {
        sv.failed = 1;
        return 0;
    }
    e = &sv.table[find(key)];
    e->key = key;
    if (is_cons(v)) {
        e->offset = sv.conses_bytes;
        sv.conses_bytes += 2 * WORD_BYTES;
    } else {
        e->offset = sv.objects_bytes;
        sv.objects_bytes += object_words(obj(v)) * WORD_BYTES;
    }
    return 1;
}

/* The word that refers to v in the new image. */
static value moved(value v)
{
    struct entry *e;

    if (!is_pointer(v)) {
        return v;
    }
    e = &sv.table[find((uintptr_t)obj(v))];
    if (!e->key) {
        vm_fatal("saving an image: an object was not laid out");
    }
    return (sv.base + (is_cons(v) ? sv.conses_offset : 0) + e->offset) | lowtag(v);
}

/* Whether word i of the object at p, which has widetag w, is a debug-info
 * record made at run time, which goes to the cold section. */
static int record_word(const value *p, unsigned w, size_t i)
{
    return w == MISER_WIDETAG_TEMPLATE && i == MISER_TEMPLATE_DEBUG_INFO &&
           is_type(p[i], MISER_WIDETAG_U8_VECTOR);
}

static void scan_object(value *p)
{
    unsigned w = header_widetag(p[0]);
    struct shape s;
    size_t i;

    object_shape(p, &s);
    for (i = 1; i < s.words && (i < 32 || i < s.tail_end); i++) {
        if (record_word(p, w, i)) {
            if (!sv.omit_cold && !sv.rebuild_cold) {
                sv.records_bytes += header_info(obj(p[i])[0]);
                if (add(&sv.records, p[i]) != 0) {
                    sv.failed = 1;
                }
            }
        } else if (strong_word(p, &s, i)) {
            place(p[i]);
        }
    }
    if (w == MISER_WIDETAG_WEAK_VECTOR &&
        add(&sv.weak_vectors, tag_pointer(p, MISER_OBJECT_LOWTAG)) != 0) {
        sv.failed = 1;
    }
}

/* Lay out the other half of each weak pair that survives with one half
 * laid out; return 1 if that laid out anything. */
static int trace_weak(void)
{
    size_t i;
    int again = 0;

    for (i = 0; i < sv.weak_vectors.count; i++) {
        again |= weak_trace(obj(sv.weak_vectors.items[i]), placed, place);
    }
    return again;
}

static void lay_out(void)
{
    size_t i = 0, j = 0, k;

    for (k = 0; k < MISER_ROOT_COUNT; k++) {
        place(sv.roots[k]);
    }
    while (!sv.failed) {
        if (i < sv.objects.count) {
            scan_object(obj(sv.objects.items[i++]));
        } else if (j < sv.conses.count) {
            value *c = obj(sv.conses.items[j++]);

            place(c[0]);
            place(c[1]);
        } else if (!trace_weak()) {
            break;
        }
    }
}

static int profile_bit(const uint64_t *bits, size_t i)
{
    return bits[i / 64] >> (i % 64) & 1;
}

/* 2 if the profile's session wrote a word of the object of words at p,
 * 1 if it read the object, and 0 otherwise. */
static int temperature(const value *p, size_t words)
{
    size_t at = image_offset(p) / WORD_BYTES;
    size_t i;

    if (!in_image(p)) {
        return 0;
    }
    for (i = 0; i < words; i++) {
        if (profile_bit(profile.written, at + i)) {
            return 2;
        }
    }
    return profile_bit(profile.read, at);
}

/* Order the objects of l by temperature, hottest first, and otherwise as
 * they were laid out, and give them their offsets in that order. The
 * debug-info records are written in the order of their objects. */
static void order(struct list *l)
{
    value *ordered = malloc((l->count ? l->count : 1) * sizeof *ordered);
    uint64_t offset = 0;
    size_t n = 0, i;
    int t;

    if (!ordered) {
        sv.failed = 1;
        return;
    }
    for (t = 2; t >= 0; t--) {
        for (i = 0; i < l->count; i++) {
            value v = l->items[i];

            if (temperature(obj(v), is_cons(v) ? 2 : object_words(obj(v))) == t) {
                ordered[n++] = v;
            }
        }
    }
    for (i = 0; i < n; i++) {
        value *p = obj(ordered[i]);

        sv.table[find((uintptr_t)p)].offset = offset;
        if (is_cons(ordered[i])) {
            offset += 2 * WORD_BYTES;
            continue;
        }
        offset += object_words(p) * WORD_BYTES;
        if (!sv.omit_cold && !sv.rebuild_cold &&
            record_word(p, header_widetag(p[0]), MISER_TEMPLATE_DEBUG_INFO)) {
            sv.records.items[sv.records.count++] = p[MISER_TEMPLATE_DEBUG_INFO];
        }
    }
    free(l->items);
    l->items = ordered;
    l->capacity = l->count;
}

/* Rebuilding the cold section when stripping a subset of template debug-info
 * fields (docstrings, source locations, or lambda lists). Each surviving
 * template's debug-info record is parsed from the loaded image's cold section
 * or from its heap byte vector, rewritten without the omitted fields, and
 * appended to sv.rebuilt_cold; records with no kept fields become NIL. */

static int buf_reserve(struct byte_buf *b, size_t need)
{
    size_t cap;
    unsigned char *bytes;

    if (need > SIZE_MAX - b->count) {
        return 0;
    }
    if (b->count + need <= b->capacity) {
        return 1;
    }
    cap = b->capacity ? b->capacity : 4096;
    while (cap < b->count + need) {
        if (cap > SIZE_MAX / 2) {
            cap = b->count + need;
            break;
        }
        cap *= 2;
    }
    bytes = realloc(b->bytes, cap);
    if (!bytes) {
        return 0;
    }
    b->bytes = bytes;
    b->capacity = cap;
    return 1;
}

static int buf_put(struct byte_buf *b, const void *data, size_t len)
{
    if (!len) {
        return 1;
    }
    if (!buf_reserve(b, len)) {
        return 0;
    }
    memcpy(b->bytes + b->count, data, len);
    b->count += len;
    return 1;
}

static int buf_put_varint(struct byte_buf *b, uint64_t value)
{
    unsigned char tmp[10];
    size_t n = 0;

    do {
        unsigned char byte = (unsigned char)(value & 0x7F);

        value >>= 7;
        if (value) {
            byte |= 0x80;
        }
        tmp[n++] = byte;
    } while (value);
    return buf_put(b, tmp, n);
}

/* Read an unsigned LEB128 varint within [*at, end); return 1 on success. */
static int read_varint(const unsigned char *buf, size_t *at, size_t end, uint64_t *out)
{
    uint64_t value = 0;
    unsigned shift = 0;

    while (*at < end) {
        unsigned char byte = buf[(*at)++];

        if (shift >= 64 || (shift == 63 && (byte & 0x7F) > 1)) {
            return 0;
        }
        value |= (uint64_t)(byte & 0x7F) << shift;
        if (byte < 128) {
            *out = value;
            return 1;
        }
        shift += 7;
    }
    return 0;
}

/* Skip a LEB128 varint of arbitrary byte length (such as a bignum). */
static int skip_varint(const unsigned char *buf, size_t *at, size_t end)
{
    while (*at < end) {
        if (buf[(*at)++] < 128) {
            return 1;
        }
    }
    return 0;
}

/* Skip one debug-info datum starting at *at within end; return 1 on success. */
static int skip_datum(const unsigned char *buf, size_t *at, size_t end)
{
    size_t need = 1;

    while (need > 0) {
        unsigned char tag;
        uint64_t len;

        if (*at >= end) {
            return 0;
        }
        tag = buf[(*at)++];
        need--;
        switch (tag) {
        case 0: /* NIL */
        case 7: /* unrepresentable object */
            break;
        case 1: /* cons: car and cdr */
            if (need > SIZE_MAX - 2) {
                return 0;
            }
            need += 2;
            break;
        case 2: /* interned symbol: package string and symbol string */
            if (!read_varint(buf, at, end, &len) || len > end - *at) {
                return 0;
            }
            *at += (size_t)len;
            if (!read_varint(buf, at, end, &len) || len > end - *at) {
                return 0;
            }
            *at += (size_t)len;
            break;
        case 3: /* uninterned symbol: name string */
        case 5: /* string */
            if (!read_varint(buf, at, end, &len) || len > end - *at) {
                return 0;
            }
            *at += (size_t)len;
            break;
        case 4: /* signed integer (possibly bignum) */
        case 6: /* character code */
            if (!skip_varint(buf, at, end)) {
                return 0;
            }
            break;
        default:
            return 0;
        }
    }
    return 1;
}

/* Rewrite a version-1 debug-info record at src[0..src_len) into
 * sv.rebuilt_cold, dropping omitted fields, and set *out to the new cold
 * offset or vm.nil when no kept field remains. Return 1 on success. */
static int rewrite_debug_info(const unsigned char *src, size_t src_len, value *out)
{
    static const unsigned char nil_datum = 0;
    static const unsigned char object_datum = 7;
    static const unsigned char version = 1;
    size_t pos = 0, end, d_start[5], d_end[5];
    const unsigned char *part[5];
    size_t part_len[5];
    uint64_t body_len, new_body_len;
    uint64_t offset;
    int k, has_source, has_lambda_list, has_doc;

    if (!read_varint(src, &pos, src_len, &body_len) || body_len > src_len - pos) {
        failure(os_invalid());
        return 0;
    }
    end = pos + (size_t)body_len;
    if (pos >= end || src[pos++] != version) {
        failure(os_invalid());
        return 0;
    }
    for (k = 0; k < 5; k++) {
        d_start[k] = pos;
        if (!skip_datum(src, &pos, end)) {
            failure(os_invalid());
            return 0;
        }
        d_end[k] = pos;
    }
    if (pos != end) {
        failure(os_invalid());
        return 0;
    }
    has_source = !sv.omit_sources && src[d_start[1]] != 0;
    has_lambda_list = !sv.omit_lambda_lists && (src[d_start[3]] == 0 || src[d_start[3]] == 1);
    has_doc = !sv.omit_docstrings && src[d_start[4]] != 0;
    if (!has_source && !has_lambda_list && !has_doc) {
        *out = vm.nil;
        return 1;
    }
    part[0] = src + d_start[0];
    part_len[0] = d_end[0] - d_start[0];
    if (sv.omit_sources) {
        part[1] = &nil_datum;
        part_len[1] = 1;
        part[2] = &nil_datum;
        part_len[2] = 1;
    } else {
        part[1] = src + d_start[1];
        part_len[1] = d_end[1] - d_start[1];
        part[2] = src + d_start[2];
        part_len[2] = d_end[2] - d_start[2];
    }
    if (sv.omit_lambda_lists) {
        part[3] = &object_datum;
        part_len[3] = 1;
    } else {
        part[3] = src + d_start[3];
        part_len[3] = d_end[3] - d_start[3];
    }
    if (sv.omit_docstrings) {
        part[4] = &nil_datum;
        part_len[4] = 1;
    } else {
        part[4] = src + d_start[4];
        part_len[4] = d_end[4] - d_start[4];
    }
    new_body_len = 1;
    for (k = 0; k < 5; k++) {
        new_body_len += part_len[k];
    }
    offset = sv.rebuilt_cold.count;
    if (!buf_put_varint(&sv.rebuilt_cold, new_body_len) ||
        !buf_put(&sv.rebuilt_cold, &version, 1)) {
        sv.failed = 1;
        return 0;
    }
    for (k = 0; k < 5; k++) {
        if (!buf_put(&sv.rebuilt_cold, part[k], part_len[k])) {
            sv.failed = 1;
            return 0;
        }
    }
    if (offset > (uint64_t)MISER_MOST_POSITIVE_FIXNUM) {
        failure(os_invalid());
        return 0;
    }
    *out = make_fixnum((int64_t)offset);
    return 1;
}

static void build_rebuilt_cold(void)
{
    size_t i;

    for (i = 0; i < sv.objects.count && !sv.failed; i++) {
        value *p = obj(sv.objects.items[i]);
        value info, out = vm.nil;

        if (header_widetag(p[0]) != MISER_WIDETAG_TEMPLATE) {
            continue;
        }
        info = p[MISER_TEMPLATE_DEBUG_INFO];
        if (info == vm.nil) {
            out = vm.nil;
        } else if (is_fixnum(info)) {
            int64_t off = fixnum_value(info);

            if (off < 0 || (uint64_t)off >= vm.image.cold_bytes) {
                failure(os_invalid());
                return;
            }
            if (!rewrite_debug_info((const unsigned char *)vm.image.cold + (size_t)off,
                                    vm.image.cold_bytes - (size_t)off, &out)) {
                return;
            }
        } else if (is_type(info, MISER_WIDETAG_U8_VECTOR)) {
            if (!rewrite_debug_info((const unsigned char *)(obj(info) + 1),
                                    header_length(obj(info)[0]), &out)) {
                return;
            }
        } else {
            failure(os_invalid());
            return;
        }
        if (add(&sv.rebuilt_infos, out) != 0) {
            sv.failed = 1;
            return;
        }
    }
}

static void flush(void)
{
    if (sv.buffered && !sv.failed) {
        long status = write_all(sv.fd, sv.buffer, sv.buffered);

        if (status < 0) {
            failure(status);
        }
    }
    sv.buffered = 0;
}

/* Write bytes from data, or zero bytes if data is 0. */
static void put(const void *data, uint64_t bytes)
{
    const unsigned char *at = data;

    while (bytes > 0) {
        size_t n = sizeof sv.buffer - sv.buffered;

        n = n < bytes ? n : (size_t)bytes;
        if (at) {
            memcpy(sv.buffer + sv.buffered, at, n);
            at += n;
        } else {
            memset(sv.buffer + sv.buffered, 0, n);
        }
        sv.buffered += n;
        sv.written += n;
        bytes -= n;
        if (sv.buffered == sizeof sv.buffer) {
            flush();
        }
    }
}

/* Write the object at p as the new image holds it, and return its size
 * in words. Weak entries for objects not laid out are cleared, symbols
 * keep their global values, foreign pointers become invalid, and a
 * debug-info record becomes its offset in the cold section, which
 * follows the loaded image's. Objects are written in the order they
 * were scanned, so the records are found in the order of their list. */
static size_t write_object(value *p)
{
    unsigned w = header_widetag(p[0]);
    uint32_t mask;
    struct shape s;
    value *q;
    size_t i;

    object_shape(p, &s);
    if (s.words > sv.copy_words) {
        free(sv.copy);
        sv.copy = malloc(s.words * WORD_BYTES);
        sv.copy_words = sv.copy ? s.words : 0;
    }
    if (!sv.copy) {
        sv.failed = 1;
        return s.words;
    }
    q = memcpy(sv.copy, p, s.words * WORD_BYTES);
    q[0] &= ~HEADER_FLAG(MISER_FLAG_LARGE);
    if (w == MISER_WIDETAG_SYMBOL) {
        /* Bindings are in threads, and indices are given out afresh. */
        q[0] &= ~((value)0xFFFF << TLS_INDEX_SHIFT);
    } else if (w == MISER_WIDETAG_WEAK_POINTER || w == MISER_WIDETAG_WEAK_VECTOR) {
        weak_clear(q, placed);
    } else if (w == MISER_WIDETAG_FOREIGN_POINTER) {
        q[MISER_FOREIGN_POINTER_ADDRESS] = 0;
    } else if (w == MISER_WIDETAG_TEMPLATE && sv.omit_cold) {
        q[MISER_TEMPLATE_DEBUG_INFO] = vm.nil;
    } else if (w == MISER_WIDETAG_TEMPLATE && sv.rebuild_cold) {
        q[MISER_TEMPLATE_DEBUG_INFO] = sv.rebuilt_infos.items[sv.rebuilt_index++];
    } else if (record_word(p, w, MISER_TEMPLATE_DEBUG_INFO)) {
        q[MISER_TEMPLATE_DEBUG_INFO] =
            make_fixnum((int64_t)(vm.image.cold_bytes + sv.records_written));
        sv.records_written += header_info(obj(p[MISER_TEMPLATE_DEBUG_INFO])[0]);
    }
    for (mask = (s.tagged | s.weak) >> 1, i = 1; mask && i < s.words; i++, mask >>= 1) {
        if (mask & 1) {
            q[i] = moved(q[i]);
        }
    }
    for (i = s.tail_start; i < s.tail_end; i++) {
        q[i] = moved(q[i]);
    }
    put(q, s.words * WORD_BYTES);
    return s.words;
}

/* Write the header, the object segment at SEGMENT-ALIGNMENT, the cons
 * segment at conses-offset from it, the object-start table, and the
 * cold section: the loaded image's, then the new debug-info records. */
static void write_image(void)
{
    uint64_t h[MISER_IMAGE_HEADER_WORDS] = {0};
    uint64_t cards = (sv.objects_bytes + MISER_CARD_BYTES - 1) / MISER_CARD_BYTES;
    uint64_t cards_offset;
    uint32_t *starts = calloc((size_t)cards + 1, sizeof *starts);
    uint64_t at = 0, card = 0;
    size_t i;

    if (!starts) {
        sv.failed = 1;
        return;
    }
    /* Both segments share a mapping, but scan_card handles only one kind per card. */
    sv.conses_offset = cards * MISER_CARD_BYTES;
    cards_offset = MISER_SEGMENT_ALIGNMENT + sv.conses_offset + sv.conses_bytes;
    h[MISER_IMAGE_HEADER_MAGIC] = MISER_IMAGE_MAGIC;
    h[MISER_IMAGE_HEADER_ABI] = MISER_ABI_FINGERPRINT;
    h[MISER_IMAGE_HEADER_PREFERRED_BASE] = sv.base;
    h[MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET] = MISER_SEGMENT_ALIGNMENT;
    h[MISER_IMAGE_HEADER_OBJECTS_BYTES] = sv.objects_bytes;
    h[MISER_IMAGE_HEADER_CONSES_OFFSET] = sv.conses_offset;
    h[MISER_IMAGE_HEADER_CONSES_BYTES] = sv.conses_bytes;
    h[MISER_IMAGE_HEADER_CARDS_FILE_OFFSET] = cards_offset;
    h[MISER_IMAGE_HEADER_CARDS_COUNT] = cards;
    h[MISER_IMAGE_HEADER_COLD_FILE_OFFSET] = cards_offset + 4 * cards;
    h[MISER_IMAGE_HEADER_COLD_BYTES] = sv.omit_cold
                                           ? 0
                                           : sv.rebuild_cold
                                                 ? sv.rebuilt_cold.count
                                                 : vm.image.cold_bytes + sv.records_bytes;
    h[MISER_IMAGE_HEADER_CONTROL_STACK_SIZE] = sv.control_stack_mb;
    h[MISER_IMAGE_HEADER_ROOT_COUNT] = MISER_ROOT_COUNT;
    for (i = 0; i < MISER_ROOT_COUNT; i++) {
        h[MISER_IMAGE_HEADER_ROOTS + i] = moved(sv.roots[i]);
    }
    put(h, sizeof h);
    put(0, MISER_SEGMENT_ALIGNMENT - sv.written);
    for (i = 0; i < sv.objects.count; i++) {
        uint64_t end = at + write_object(obj(sv.objects.items[i])) * WORD_BYTES;

        for (; card < cards && card * MISER_CARD_BYTES < end; card++) {
            uint64_t back = (card * MISER_CARD_BYTES - at) / WORD_BYTES;

            /* A vector of more than 2^32 words cannot be described. */
            if (back > UINT32_MAX) {
                failure(os_invalid());
            }
            starts[card] = (uint32_t)back;
        }
        at = end;
    }
    put(0, MISER_SEGMENT_ALIGNMENT + sv.conses_offset - sv.written);
    for (i = 0; i < sv.conses.count; i++) {
        value *c = obj(sv.conses.items[i]);
        value words[2];

        words[0] = moved(c[0]);
        words[1] = moved(c[1]);
        put(words, sizeof words);
    }
    put(starts, cards * sizeof *starts);
    if (sv.rebuild_cold) {
        put(sv.rebuilt_cold.bytes, sv.rebuilt_cold.count);
    } else if (!sv.omit_cold) {
        put(vm.image.cold, vm.image.cold_bytes);
        for (i = 0; i < sv.records.count; i++) {
            value *r = obj(sv.records.items[i]);

            put(r + 1, header_info(r[0]));
        }
    }
    flush();
    free(starts);
}

long image_save(const char *path, value function, unsigned flags, uint64_t control_stack_mb)
{
    size_t length = strlen(path) + 32;
    char *temporary = malloc(length);
    long status;
    int attempt;

    memset(&sv, 0, sizeof sv);
    sv.fd = -1;
    sv.omit_cold = (flags & MISER_IMAGE_OMIT_COLD) != 0;
    sv.omit_docstrings = (flags & MISER_IMAGE_OMIT_DOCSTRINGS) != 0;
    sv.omit_sources = (flags & MISER_IMAGE_OMIT_SOURCES) != 0;
    sv.omit_lambda_lists = (flags & MISER_IMAGE_OMIT_LAMBDA_LISTS) != 0;
    if (sv.omit_docstrings && sv.omit_sources && sv.omit_lambda_lists) {
        sv.omit_cold = 1;
    }
    sv.rebuild_cold = !sv.omit_cold &&
                      (sv.omit_docstrings || sv.omit_sources || sv.omit_lambda_lists);
    sv.control_stack_mb = control_stack_mb;
    sv.base = vm.image.preferred_base ? vm.image.preferred_base : MISER_IMAGE_BASE;
    memcpy(sv.roots, vm.roots, sizeof sv.roots);
    sv.roots[MISER_ROOT_INITIAL_FUNCTION] = function;
    sv.roots[MISER_ROOT_RELOCATION_COUNTER] = make_fixnum(counter_root() + 2);
    if (!temporary || make_room() != 0) {
        sv.failed = 1;
    } else {
        lay_out();
        if (profile.read && !sv.failed) {
            sv.records.count = 0;
            order(&sv.objects);
            order(&sv.conses);
        }
        if (sv.rebuild_cold && !sv.failed) {
            build_rebuilt_cold();
        }
    }
    if (!sv.failed) {
        /* Write a new file and rename it, so that a failure leaves no
         * partial image, the file of a running image is not overwritten
         * while it is mapped, and processes saving to the same path do
         * not write the same file. */
        for (attempt = 0; attempt < 100; attempt++) {
            snprintf(temporary, length, "%s.%llx.tmp", path,
                     (unsigned long long)os_real_time() + (unsigned)attempt);
            sv.fd = os_open(temporary,
                            MISER_OPEN_OUTPUT | MISER_OPEN_CREATE | MISER_OPEN_EXCLUSIVE);
            if (sv.fd >= 0 || os_error_kind(sv.fd) != OS_ERROR_EXISTS) {
                break;
            }
        }
    }
    if (sv.fd < 0 && !sv.failed) {
        failure(sv.fd);
    }
    if (sv.fd >= 0) {
        long code;

        write_image();
        code = os_close(sv.fd);
        if (code != 0) {
            failure(code);
        }
        code = sv.failed ? 0 : os_rename_file(temporary, path);
        if (code != 0) {
            failure(code);
        }
        if (sv.failed) {
            os_delete_file(temporary);
        }
    }
    /* What fails without a code from the system is memory running out. */
    status = !sv.failed ? 0 : sv.error ? sv.error : os_no_memory();
    free(temporary);
    free(sv.objects.items);
    free(sv.conses.items);
    free(sv.weak_vectors.items);
    free(sv.records.items);
    free(sv.rebuilt_cold.bytes);
    free(sv.rebuilt_infos.items);
    free(sv.table);
    free(sv.copy);
    return status;
}
