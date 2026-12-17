#include <lib.h>
#include <stdio.h>

void print (const char* name, const mpz_t op) {
    printf("%s = ", name);
    char buf[BIGNUM_MAX_CHARS];
    mpz_get_str(buf, 10, op);
    printf("%s\n", buf);
}

size_t mpz_export_bytesize(const mpz_t op) {
    if (mpz_sgn(op) == 0) return 0;
    return (mpz_sizeinbase(op, 2) + 7) / 8;
}

void mpz_rel_fac_ui (mpz_t to, num_t n, num_t m) {
    mpz_set_ui(to, 1);
    for (num_t i = 0; i < m; i++) {
        mpz_mul_ui(to, to, n-i);
    }
}
