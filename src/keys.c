#include "keys.h"
#include "randombytes/lib.h"
#include <stdlib.h>

// produce a random number in range [0, range-1]
static void random_in_range (mpz_t to, const mpz_t range) {
    if (mpz_sgn(range) <= 0) {
        mpz_set_ui(to, 0);
        return;
    }

    size_t bits = mpz_sizeinbase(range, 2);
    size_t nbytes = (bits + 7) / 8;
    if (nbytes > BIGNUM_MAX_BYTES) {
        nbytes = BIGNUM_MAX_BYTES;
    }

    unsigned char buf[BIGNUM_MAX_BYTES];
    unsigned char top_mask = (unsigned char)((1U << ((bits - 1) % 8 + 1)) - 1);

    do {
        randombytes(buf, nbytes);
        // for (size_t i = 0; i < nbytes; i++) {
        //     buf[i] = (unsigned char)((unsigned)rand() ^ ((unsigned)rand() << 8));
        // }
        buf[nbytes - 1] &= top_mask;
        mpz_import(to, nbytes, -1, 1, 0, 0, buf);
    } while (mpz_cmp(to, range) >= 0);
}

void random_key (mpz_t to, const configuration* config) {
    mpz_new(range);
    key_range(range, config);
    random_in_range(to, range);
    mpz_clear(range);
}
