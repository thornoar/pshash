#include "keys.h"
#include <integer/lib.h>
#include <integer/mini-gmp.h>
#include <stdio.h>
#include <stdlib.h>

static const unsigned long rand_max_range = 1UL + (unsigned long)RAND_MAX;

// produce a random unsigned long in range [0, range-1]
// it is assumed that `range <= rand_max_range`
static unsigned long random_in_range_small (unsigned long range) {
    unsigned long limit = rand_max_range - (rand_max_range % range);
    unsigned int sample;
    do {
        sample = (unsigned int)rand();
    } while (sample >= limit);
    return (unsigned long)(sample % range);
}

// produce a random number in range [0, range-1]
static void random_in_range (mpz_t to, const mpz_t range) {
    if (mpz_cmp_ui(range, rand_max_range) <= 0) {
        mpz_set_ui(to, random_in_range_small(mpz_get_ui(range)));
        return;
    }

    mpz_new(a);
    mpz_sqrt(a, range); mpz_add_ui(a, a, 1);
    mpz_new(n1); mpz_new(n2);
    do {
        random_in_range(n1, a);
        random_in_range(n2, a);
        mpz_mul(to, n1, a);
        mpz_add(to, to, n2);
    } while (mpz_cmp(to, range) >= 0);
    mpz_clear(a); mpz_clear(n1); mpz_clear(n2);
}

void random_key (mpz_t to, const configuration* config) {
    mpz_new(range);
    key_range(range, config);
    random_in_range(to, range);
    mpz_clear(range);
}
