#include "bignum-util.h"
#include <stdio.h>

void debug_print (const char* name, const mpz_t op) {
    printf("%s = ", name);
    char buf[BIGNUM_MAX_CHARS];
    mpz_get_str(buf, 10, op);
    printf("%s\n", buf);
}

void mpz_rel_fac_ui (mpz_t to, num_t n, num_t m) {
    mpz_set_ui(to, 1);
    for (num_t i = 0; i < m; i++) {
        mpz_mul_ui(to, to, n-i);
    }
}

void mpz_cnk_ui (mpz_t to, num_t n, num_t k) {
    mpz_bin_uiui(to, (unsigned long) n, (unsigned long) k);
}

void mpz_closest_factors (mpz_t a, mpz_t b, const mpz_t x) {
    mpz_t r, n;
    mpz_init(r);
    mpz_init_set(n, x);

    if (mpz_sgn(n) == 0) {
        mpz_set_ui(a, 0);
        mpz_set_ui(b, 0);
        mpz_clear(r);
        mpz_clear(n);
        return;
    }

    // int neg = mpz_sgn(n) < 0;
    // if (neg) mpz_neg(n, n);

    mpz_sqrt(a, n);
    for (;;) {
        mpz_tdiv_qr(b, r, n, a);
        if (mpz_sgn(r) == 0) break;
        mpz_sub_ui(a, a, 1);
    }

    // if (neg) mpz_neg(a, a);

    mpz_clear(r);
    mpz_clear(n);
}
