/* Standalone comparison for the particle demo's private columns.
 * Run with -O3 -ffp-contract=off. Only decoding uses explicit FMA. */
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

enum { n = 131072, width = 64, codes = 40, warmup = 32, passes = 8192 };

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
    double step = 0.5 / 4093;

    v->hi = (float)step;
    v->lo = (float)(step - v->hi);
    v->bias = wind ? 0.1875f : 0.0f;
    for (size_t i = 0; i < n; i++) {
        int q = (int)((48271ULL * i) % 65521) - 32760;
        float delta = (q / 4093.0f + 2 * v->bias) * 0.5f;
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

static void update(float *restrict x, const struct column *restrict v, size_t start, size_t end)
{
    for (size_t i = start; i < end; i += width) {
        const struct block *block = &v->blocks[i / width];

        for (size_t j = 0; j < codes; j++) {
            float q = block->code[j];

            x[i + j] += fmaf(q, v->hi, q * v->lo) + v->bias;
        }
        for (size_t j = 0; j < width - codes; j++) {
            x[i + codes + j] += block->dense[j];
        }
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
        double start = 0;

        for (int i = 0; i < n; i++) {
            x[i] = ((37 * i) % 65521 - 32760) / 127.0f;
        }
        for (int r = 0; r < passes + warmup; r++) {
            if (r == warmup) {
                start = now();
            }
            tick(x, r / warmup % 2 ? wind : calm, wrap ? (size_t)r * (n - 14336) % n : 0);
        }
        printf("%c %.7f\n", wrap ? 'W' : 'F', (now() - start) * 1e9 / ((double)n * passes));
        if (!j) {
            memcpy(reference, x, n * sizeof *x);
        } else if (memcmp(reference, x, n * sizeof *x)) {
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
