#include "keys.h"
#include <stdlib.h>

// produce a random num_t in range [0, range-1]
static unsigned long random_in_range (num_t range) {
    unsigned int total = (unsigned int) RAND_MAX + 1U;
    unsigned int limit = total - (total % range);
    unsigned int sample;
    do {
        sample = (unsigned int)rand();
    } while (sample >= limit);
    return (unsigned long)(sample % range);
}

// produce a random key in range from 0 to `range`
// this assumes `srand()` has been called by the caller
void random_key (mpz_t to, const configuration* config) {
    mpz_set_ui(to, 0);
    for (num_t i = 0; i < config->size; i++) {
        num_t n = config->srcs[i].len;
        for (num_t j = 0; j < config->srcs[i].amount; j++) {
            num_t range = n - j;
            unsigned long cur_digit = random_in_range(range);
            mpz_mul_ui(to, to, range);
            mpz_add_ui(to, to, cur_digit);
        }
    }
}
