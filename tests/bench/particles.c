/* Same x += 0.5 * vx and ordered mass scan as examples/particles.lisp. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

struct particle {
    float pos[3], vel[3], mass;
    uint32_t id;
};

_Static_assert(sizeof(struct particle) == 32, "particle stride");

static void update(float *restrict x, const float *restrict vx, size_t n)
{
    for (size_t i = 0; i < n; i++) {
        x[i] += 0.5f * vx[i];
    }
}

static void update_records(struct particle *a, size_t n)
{
    for (size_t i = 0; i < n; i++) {
        a[i].pos[0] += 0.5f * a[i].vel[0];
    }
}

static float scan(const float *mass, size_t n)
{
    float sum = 0;
    for (size_t i = 0; i < n; i++) {
        sum += mass[i];
    }
    return sum;
}

static float scan_records(const struct particle *a, size_t n)
{
    float sum = 0;
    for (size_t i = 0; i < n; i++) {
        sum += a[i].mass;
    }
    return sum;
}

static void update_wrapped(float *restrict x, const float *restrict vx, size_t n, size_t start)
{
    update(x + start, vx + start, n - start);
    if (start) {
        update(x, vx, start);
    }
}

/* Keep pass boundaries visible to the optimizer. */
static void (*volatile aos)(struct particle *, size_t) = update_records;
static void (*volatile soa)(float *, const float *, size_t) = update;
static void (*volatile wrapped)(float *, const float *, size_t, size_t) = update_wrapped;
static float (*volatile aos_sum)(const struct particle *, size_t) = scan_records;
static float (*volatile soa_sum)(const float *, size_t) = scan;

static double now(void)
{
    struct timespec t;
    timespec_get(&t, TIME_UTC);
    return t.tv_sec + t.tv_nsec * 1e-9;
}

static void benchmark(size_t n, size_t rounds)
{
    struct particle *a = calloc(n, sizeof *a);
    float *x = calloc(n, sizeof *x), *vx = malloc(n * sizeof *vx), *mass = malloc(n * sizeof *mass);
    double start, factor = 1e9 / (rounds * n);
    float sum, checksum = 0;

    if (!a || !x || !vx || !mass) {
        exit(1);
    }
    for (size_t i = 0; i < n; i++) {
        a[i].vel[0] = vx[i] = 2;
        a[i].mass = mass[i] = 1;
    }
    printf("%zu particles, %zu passes, ns/record\n", n, rounds);
    aos(a, n);
    start = now();
    for (size_t r = 0; r < rounds; r++) {
        aos(a, n);
    }
    printf("AoS %.3f", (now() - start) * factor);
    sum = aos_sum(a, n);
    start = now();
    for (size_t r = 0; r < rounds; r++) {
        sum = aos_sum(a, n);
    }
    printf(" mass %.3f\n", (now() - start) * factor);
    if (sum != n) {
        exit(1);
    }
    soa(x, vx, n);
    start = now();
    for (size_t r = 0; r < rounds; r++) {
        soa(x, vx, n);
    }
    printf("SoA %.3f", (now() - start) * factor);
    sum = soa_sum(mass, n);
    start = now();
    for (size_t r = 0; r < rounds; r++) {
        sum = soa_sum(mass, n);
    }
    printf(" mass %.3f\n", (now() - start) * factor);
    for (size_t i = 0; i < n; i++) {
        if (x[i] != a[i].pos[0] || x[i] != rounds + 1) {
            exit(1);
        }
        checksum += x[i];
    }
    if (sum != n || checksum != n * (rounds + 1)) {
        exit(1);
    }
    printf("x checksum %.0f, mass checksum %.0f\n", checksum, sum);
    free(mass);
    free(vx);
    free(x);
    free(a);
}

/* Keep each tile in registers for 32 updates. Each addition still rounds
 * separately. The reference uses the same warm-up and pass count as Lisp. */
static void batch(float *restrict x, const float *restrict vx, size_t n)
{
    enum { lanes = 32 };
    size_t i = 0;

    for (; n - i >= lanes; i += lanes) {
        float pos[lanes], delta[lanes];

        for (size_t j = 0; j < lanes; j++) {
            pos[j] = x[i + j];
            delta[j] = 0.5f * vx[i + j];
        }
        for (size_t r = 0; r < 32; r++) {
            for (size_t j = 0; j < lanes; j++) {
                pos[j] += delta[j];
            }
        }
        for (size_t j = 0; j < lanes; j++) {
            x[i + j] = pos[j];
        }
    }
    for (; i < n; i++) {
        for (size_t r = 0; r < 32; r++) {
            x[i] += 0.5f * vx[i];
        }
    }
}

static void (*volatile tiled)(float *, const float *, size_t) = batch;

static void step_comparison(void)
{
    enum { n = 131072, passes = 1024, steps = 32 };
    float *x = malloc(n * sizeof *x), *vx = malloc(n * sizeof *vx);

    if (!x || !vx) {
        exit(1);
    }
    for (size_t i = 0; i < n; i++) {
        vx[i] = 2;
    }
    for (int grouped = 0; grouped < 2; grouped++) {
        double start = 0;

        for (size_t i = 0; i < n; i++) {
            x[i] = 0;
        }
        for (int r = -steps; r < passes; r += steps) {
            if (!r) {
                start = now();
            }
            if (grouped) {
                tiled(x, vx, n);
            } else {
                for (int j = 0; j < steps; j++) {
                    soa(x, vx, n);
                }
            }
        }
        printf("SoA %s %.5f ns/record\n", grouped ? "batch" : "single",
               (now() - start) * 1e9 / (n * passes));
        for (size_t i = 0; i < n; i++) {
            if (x[i] != passes + steps) {
                exit(1);
            }
        }
    }
    printf("%d passes in groups of %d, checksum %d\n", passes, steps, n * (passes + steps));
    free(vx);
    free(x);
}

#ifdef PARTICLE_THREADS
#include <pthread.h>
#include <stdatomic.h>

/* Give each worker a separate cache line on the test machine. */
struct progress {
    _Alignas(128) atomic_int tick;
};

struct slice {
    float *x;
    const float **sources;
    struct progress *gates;
    int id;
    size_t lo, n;
    int passes, warmup, workers;
    size_t hop;
    double elapsed;
};

static void *run_slice(void *data)
{
    struct slice *s = data;
    double start = 0;

    for (int i = 0; i < s->warmup + s->passes; i++) {
        if (i == s->warmup) {
            start = now();
        }
        if (s->hop) {
            size_t cut = (size_t)i * (s->n - s->hop % s->n) % s->n;

            wrapped(s->x + s->lo, s->sources[i] + s->lo, s->n, cut);
        } else {
            soa(s->x + s->lo, s->sources[i] + s->lo, s->n);
        }
        atomic_store_explicit(&s->gates[s->id].tick, i + 1, memory_order_release);
        for (int j = 0; j < s->workers; j++) {
            if (j != s->id) {
                while (atomic_load_explicit(&s->gates[j].tick, memory_order_acquire) <= i) {
                }
            }
        }
    }
    s->elapsed = now() - start;
    return NULL;
}

static void parallel(float *x, const float **sources, size_t n, int passes, int warmup,
                     int workers, size_t hop, const char *label)
{
    pthread_t threads[3];
    struct slice slices[4];
    struct progress gates[4] = {0};
    double elapsed = 0;

    for (int i = 0; i < workers; i++) {
        size_t lo = n * i / workers, hi = n * (i + 1) / workers;

        slices[i] = (struct slice){ x, sources, gates, i, lo, hi - lo, passes,
                                    warmup, workers, hop, 0 };
        if (i && pthread_create(&threads[i - 1], NULL, run_slice, &slices[i])) {
            exit(1);
        }
    }
    run_slice(&slices[0]);
    for (int i = 0; i < workers; i++) {
        if (i && pthread_join(threads[i - 1], NULL)) {
            exit(1);
        }
        if (slices[i].elapsed > elapsed) {
            elapsed = slices[i].elapsed;
        }
    }
    printf("%s %.5f ns/record\n", label, elapsed * 1e9 / (n * passes));
}
#endif

/* Give C the same alignment prologue as the VM for moving slices. */
static void aligned_update(float *restrict x, const float *restrict vx, size_t n)
{
    size_t i = 0;

    while (i < n && ((uintptr_t)(x + i) & 15)) {
        x[i] += 0.5f * vx[i];
        i++;
    }
    update(x + i, vx + i, n - i);
}

static void (*volatile aligned_soa)(float *, const float *, size_t) = aligned_update;

static void sliding_window(float *x, const float **sources, float *expected,
                           size_t n, int passes, int warmup)
{
    size_t width = n - 3;

    for (int aligned = 0; aligned < 2; aligned++) {
        double start = 0, checksum = 0;

        for (size_t i = 0; i < n; i++) {
            x[i] = ((int)((37 * i) % 65521) - 32760) / 127.0f;
        }
        for (int r = 0; r < passes + warmup; r++) {
            if (r == warmup) {
                start = now();
            }
            size_t lo = r % 4;
            (aligned ? aligned_soa : soa)(x + lo, sources[r] + lo, width);
        }
        printf("Sliding %s %.5f ns/record\n", aligned ? "aligned" : "single",
               (now() - start) * 1e9 / (width * passes));
        for (size_t i = 0; i < n; i++) {
            if (!aligned) {
                expected[i] = x[i];
            } else if (expected[i] != x[i]) {
                exit(1);
            }
            checksum += x[i];
        }
        if (aligned) {
            printf("Sliding checksum %.6f\n", checksum);
        }
    }
}

static void varying_passes(void)
{
    enum { n = 131072, passes = 1024, steps = 32 };
    enum { SINGLE, BATCH, WRAPPED, PARALLEL, LOCAL, LOCAL_WRAPPED };
    static const char *const names[] = { "single", "batch", "wrapped" };
    float *x = calloc(n, sizeof *x), *vx = malloc(n * sizeof *vx);
    float *wind = malloc(n * sizeof *wind), *expected = malloc(n * sizeof *expected);
    const float *sources[passes + steps];
    double checksum = 0;

    if (!x || !vx || !wind || !expected) {
        exit(1);
    }
    for (size_t i = 0; i < n; i++) {
        vx[i] = 2;
    }
    for (int r = 0; r < passes + steps; r++) {
        sources[r] = vx;
    }
#ifdef PARTICLE_THREADS
    parallel(x, sources, n, passes, steps, 2, 0, "Parallel");
    for (size_t i = 0; i < n; i++) {
        if (x[i] != passes + steps) {
            exit(1);
        }
    }
#endif
    for (size_t i = 0; i < n; i++) {
        vx[i] = ((int)((48271ULL * i) % 65521) - 32760) / 4093.0f;
        wind[i] = vx[i] + 0.375f;
    }
    for (int r = 0; r < passes + steps; r++) {
        sources[r] = r / steps % 2 ? wind : vx;
    }
    for (int mode = SINGLE; mode <= LOCAL_WRAPPED; mode++) {
        for (size_t i = 0; i < n; i++) {
            x[i] = ((int)((37 * i) % 65521) - 32760) / 127.0f;
        }
        if (mode >= PARALLEL) {
#ifdef PARTICLE_THREADS
            static const char *const labels[] = { "Parallel", "Local forward", "Local wrapped" };

            parallel(x, sources, n, passes, steps, mode == PARALLEL ? 2 : 4,
                     mode == LOCAL_WRAPPED ? 14336 : 0, labels[mode - PARALLEL]);
#else
            break;
#endif
        } else {
            double start = 0;

            for (int r = 0; r < passes + steps; r += mode == BATCH ? steps : 1) {
                if (r == steps) {
                    start = now();
                }
                if (mode == WRAPPED) {
                    /* Same starting index as (mod (* r -14336) n) in Lisp. */
                    wrapped(x, sources[r], n, (size_t)r * (n - 14336) % n);
                } else {
                    (mode == BATCH ? tiled : soa)(x, sources[r], n);
                }
            }
            printf("Varying %s %.5f ns/record\n", names[mode],
                   (now() - start) * 1e9 / (n * passes));
        }
        for (size_t i = 0; i < n; i++) {
            if (mode == SINGLE) {
                expected[i] = x[i];
                checksum += x[i];
            } else if (x[i] != expected[i]) {
                exit(1);
            }
        }
    }
    printf("Varying checksum %.6f\n", checksum);
    sliding_window(x, sources, expected, n, passes, steps);
    free(expected);
    free(wind);
    free(vx);
    free(x);
}

int main(void)
{
    benchmark(4096, 128);
    benchmark(131072, 32);
    step_comparison();
    varying_passes();
    return 0;
}
