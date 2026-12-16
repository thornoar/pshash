#include "lib.h"
#include "../error.h"
#include <stdio.h>

int print (const char* name, const mpz_t op) {
    if (printf("%s = ", name) < 0) { return PRINT_FAILURE; }
    char buf[BIGNUM_MAX_CHARS];
    mpz_get_str(buf, 10, op);
    if (printf("%s\n", buf) < 0) { return PRINT_FAILURE; }
    return 0;
}

void mpz_rel_fac_ui (mpz_t to, num_t n, num_t m) {
    mpz_set_ui(to, 1);
    for (num_t i = 0; i < m; i++) {
        mpz_mul_ui(to, to, n-i);
    }
}
