#include <features.h>
#include <limits.h>
#include <math.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <emmintrin.h>
#ifdef __GLIBC__
#error the headers are of another C library
#endif

static _Thread_local int64_t mine = 40;
static _Atomic int64_t sum;

static void *add(void *x) {
    mine += *(int64_t *)x;
    sum += mine;
    return 0;
}

int64_t part_answer(int64_t x) {
    pthread_t t;
    char text[32];
    sum = 0;
    if (pthread_create(&t, 0, add, &x) != 0) return -1;
    pthread_join(t, 0);
    snprintf(text, sizeof text, "%d", _mm_cvtsi128_si32(_mm_set1_epi32((int)sum)));
    return mine == 40 ? (int64_t)strlen(text) * 1000 + sum : -2;
}
