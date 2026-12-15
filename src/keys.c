#include "keys.h"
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

    mpz_new(a); mpz_new(b);
    mpz_closest_factors(a, b, range);
    mpz_new(to_a); mpz_new(to_b);
    random_in_range(to_a, a);
    random_in_range(to_b, b);
    mpz_mul(to, to_a, b);
    mpz_add(to, to, to_b);
    mpz_clear(a); mpz_clear(b); mpz_clear(to_a); mpz_clear(to_b);
}

void random_key (mpz_t to, const configuration* config) {
    mpz_new(range);
    key_range(range, config);
    random_in_range(to, range);
    mpz_clear(range);
}
