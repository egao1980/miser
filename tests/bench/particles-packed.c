/* Standalone comparison for the particle demo's private columns.
 * Run with -O3 -ffp-contract=off. Only decoding uses explicit FMA. */
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#ifndef PACKED_CODES
#define PACKED_CODES 40
#endif
#ifndef PACKED_PASSES
#define PACKED_PASSES 8192
#endif

enum { n = 131072, width = 64, codes = PACKED_CODES, warmup = 32, passes = PACKED_PASSES };
_Static_assert(codes == 32 || codes == 40, "choose 32 or 40 codes per block");

#ifdef PARTICLE_IRREGULAR
enum { units = 6143, period = 65536 };
#else
enum { units = 4093, period = 2 * warmup };
#endif

static int windy(unsigned r)
{
#ifdef PARTICLE_IRREGULAR
    return (r * 40503u & 32768u) != 0;
#else
    return r / warmup % 2;
#endif
}

struct block {
    int16_t code[codes];
    float dense[width - codes];
};

struct column {
    float hi, lo, bias, pad;
    struct block blocks[n / width];
};

static void prepare(struct column *v, int wind)
{
    double step = 0.5 / units;

    v->hi = (float)step;
    v->lo = (float)(step - v->hi);
    v->bias = wind ? 0.1875f : 0.0f;
    for (size_t i = 0; i < n; i++) {
#ifdef PARTICLE_IRREGULAR
        uint32_t sample = wind ? (uint32_t)i * 1664525u + 1013904223u
                               : (uint32_t)i * 1103515245u + 12345u;
        int q = (int)(sample >> 16) - 32768;
#else
        int q = (int)((48271ULL * i) % 65521) - 32760;
#endif
        float delta = (q / (float)units + 2 * v->bias) * 0.5f;
        struct block *block = &v->blocks[i / width];
        size_t lane = i % width;

        if (lane < codes) {
            float decoded = fmaf(q, v->hi, q * v->lo) + v->bias;

            if (memcmp(&delta, &decoded, sizeof delta)) {
                abort();
            }
            block->code[lane] = (int16_t)q;
        } else {
            block->dense[lane - codes] = delta;
        }
    }
}

static inline void add_dense(float *x, const struct block *block)
{
    for (size_t j = 0; j < width - codes; j++) {
        x[codes + j] += block->dense[j];
    }
}

static void update(float *restrict x, const struct column *restrict v, size_t start, size_t end)
{
    for (size_t i = start; i < end; i += width) {
        const struct block *block = &v->blocks[i / width];

#ifdef PARTICLE_THREADS
        add_dense(x + i, block);
#endif
        for (size_t j = 0; j < codes; j++) {
            float q = block->code[j];

            x[i + j] += fmaf(q, v->hi, q * v->lo) + v->bias;
        }
#ifndef PARTICLE_THREADS
        add_dense(x + i, block);
#endif
    }
}

static void pass(float *x, const struct column *v, size_t start)
{
    update(x, v, start, n);
    if (start) {
        update(x, v, 0, start);
    }
}

static void (*volatile tick)(float *, const struct column *, size_t) = pass;

static double now(void)
{
    struct timespec t;

    timespec_get(&t, TIME_UTC);
    return t.tv_sec + t.tv_nsec * 1e-9;
}

#ifdef PARTICLE_THREADS
#include <pthread.h>
#include <stdatomic.h>

enum { workers = 4, span = n / workers };
struct progress { _Alignas(128) atomic_int done; };
struct step {
    uint16_t start, gust;
};

struct job {
    int id, wrap;
    const struct step *schedule;
    float *x;
    const struct column *calm, *wind;
    struct progress *gates;
    double elapsed;
};

static struct step command(unsigned r, int wrap)
{
    struct step step;

    step.gust = windy(r);
    step.start = wrap ? (size_t)r * (span - 14336) % span : 0;
    return step;
}

static struct step step_at(const struct job *s, unsigned r)
{
#ifdef PARTICLE_DIRECT
    return command(r, s->wrap);
#else
    return s->schedule[r % period];
#endif
}

static void *worker(void *arg)
{
    struct job *s = arg;
    size_t lo = s->id * span;
    double start = 0;

    for (int r = 0; r < passes + warmup; r++) {
        if (r == warmup) {
            start = now();
        }
        struct step current = step_at(s, r);
        const struct column *v = current.gust ? s->wind : s->calm;
        size_t cut = current.start;

        update(s->x, v, lo + cut, lo + span);
        if (cut) {
            update(s->x, v, lo, lo + cut);
        }
        atomic_store_explicit(&s->gates[s->id].done, r + 1, memory_order_release);
#ifdef PARTICLE_PREFETCH
        /* Try overlapping next-tick reads with the wait. The next update
         * still starts only after every worker has published this tick. */
        if (r + 1 < passes + warmup) {
            struct step step = step_at(s, r + 1);
            const struct column *next = step.gust ? s->wind : s->calm;
            size_t first = lo + step.start;

            for (size_t b = 0; b < 12 && step.start + b * width < span; b++) {
                __builtin_prefetch(&next->blocks[first / width + b], 0, 3);
                __builtin_prefetch(s->x + first + b * width, 1, 3);
                __builtin_prefetch(s->x + first + b * width + 32, 1, 3);
            }
        }
#endif
        for (int j = 0; j < workers; j++) {
            if (j != s->id) {
                while (atomic_load_explicit(&s->gates[j].done, memory_order_acquire) <= r) {
                }
            }
        }
    }
    s->elapsed = now() - start;
    return NULL;
}

static double parallel(float *x, const struct column *calm, const struct column *wind, int wrap)
{
    pthread_t threads[workers];
    struct progress gates[workers] = {0};
    struct job jobs[workers];
    double elapsed = 0;

    _Static_assert(period * (span - 14336) % span == 0, "wrap cycle must divide wind cycle");
#ifdef PARTICLE_DIRECT
    const struct step *schedule = NULL;
#else
    enum { count = passes + warmup < period ? passes + warmup : period };
    struct step schedule[count];

    for (int r = 0; r < count; r++) {
        schedule[r] = command(r, wrap);
    }
#endif
    for (int i = 0; i < workers; i++) {
        jobs[i] = (struct job){i, wrap, schedule, x, calm, wind, gates, 0};
        if (i && pthread_create(&threads[i], NULL, worker, &jobs[i])) {
            exit(1);
        }
    }
    worker(&jobs[0]);
    for (int i = 0; i < workers; i++) {
        if (i && pthread_join(threads[i], NULL)) {
            exit(1);
        }
        if (jobs[i].elapsed > elapsed) {
            elapsed = jobs[i].elapsed;
        }
    }
    return elapsed;
}
#endif

int main(void)
{
    float *x = malloc(n * sizeof *x), *reference = malloc(n * sizeof *x);
    struct column *calm = malloc(sizeof *calm), *wind = malloc(sizeof *wind);
    double checksum = 0;

    if (!x || !reference || !calm || !wind) {
        return 1;
    }
    prepare(calm, 0);
    prepare(wind, 1);
    for (int j = 0; j < 8; j++) {
        int wrap = "01101001"[j] == '1';
        double elapsed;

        for (int i = 0; i < n; i++) {
            x[i] = ((37 * i) % 65521 - 32760) / 127.0f;
        }
#ifdef PARTICLE_THREADS
        elapsed = parallel(x, calm, wind, wrap);
#else
        double start = 0;

        for (int r = 0; r < passes + warmup; r++) {
            if (r == warmup) {
                start = now();
            }
            tick(x, windy(r) ? wind : calm, wrap ? (size_t)r * (n - 14336) % n : 0);
        }
        elapsed = now() - start;
#endif
        printf("%c %.7f\n", wrap ? 'W' : 'F', elapsed * 1e9 / ((double)n * passes));
        if (!j) {
            for (int i = 0; i < n; i++) {
                reference[i] = ((37 * i) % 65521 - 32760) / 127.0f;
            }
            for (int r = 0; r < passes + warmup; r++) {
                tick(reference, windy(r) ? wind : calm, 0);
            }
        }
        if (memcmp(reference, x, n * sizeof *x)) {
            return 1;
        }
    }
    for (int i = 0; i < n; i++) {
        checksum += x[i];
    }
    printf("C %.6f\n", checksum);
    free(wind);
    free(calm);
    free(reference);
    free(x);
    return 0;
}
