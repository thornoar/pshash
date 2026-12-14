#include "bignum-util.h"
// #include "mini-gmp.h"
// #include <stdio.h>

// // Tested
// num_t sum (const num_t arr[], const num_t size) {
//     num_t sum = 0;
//     for (int i = 0; i < size; i++) { sum += arr[i]; }
//     return sum;
// }

// // Tested
// void mpz_fac_prod (mpz_t to, const num_t arr[], const num_t size) {
//     mpz_set_ui(to, 1);
//     mpz_t curmul; mpz_init(curmul);
//     for (int i = 0; i < size; i++) {
//         mpz_fac_ui(curmul, arr[i]);
//         mpz_mul(to, to, curmul);
//     }
//     mpz_clear(curmul);
// }

// Tested
void mpz_rel_fac_ui (mpz_t to, num_t n, num_t m) {
    mpz_set_ui(to, 1);
    for (num_t i = 0; i < m; i++) {
        mpz_mul_ui(to, to, n-i);
    }
}

// Tested
void mpz_cnk_ui (mpz_t to, num_t n, num_t k) {
    mpz_t a, b;
    mpz_init(a); mpz_init(b);
    mpz_rel_fac_ui(a, n, k);
    mpz_fac_ui(b, k);
    mpz_divexact(to, a, b);
    mpz_clear(a); mpz_clear(b);
}
