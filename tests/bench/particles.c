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

/* Keep pass boundaries visible to the optimizer. */
static void (*volatile aos)(struct particle *, size_t) = update_records;
static void (*volatile soa)(float *, const float *, size_t) = update;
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

int main(void)
{
    benchmark(4096, 128);
    benchmark(131072, 32);
    step_comparison();
    return 0;
}
