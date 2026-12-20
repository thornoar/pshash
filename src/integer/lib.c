#include <lib.h>
#include <../error.h>
#include <stdarg.h>
#include <stdio.h>

int print (const char* name, const mpz_t op) {
    check_printf("%s = ", name);
    char buf[BIGNUM_MAX_CHARS];
    mpz_get_str(buf, 10, op);
    check_printf("%s\n", buf);
    return 0;
}

void mpz_rel_fac_ui (mpz_t to, num_t n, num_t m) {
    mpz_set_ui(to, 1);
    for (num_t i = 0; i < m; i++) {
        mpz_mul_ui(to, to, n-i);
    }
}

void mpz_patch (mpz_t num, const mpz_t range, unsigned long patch) {
    mpz_add_ui(num, num, patch);
    mpz_mod(num, num, range);
}

// Clear all mpz_t numbers passed as arguments, terminating with NULL.
void mpz_clears (mpz_t first, ...) {
    if (first == NULL) return;
    mpz_clear(first);
    va_list args;
    va_start(args, first);
    mpz_ptr num;
    while ((num = va_arg(args, mpz_ptr)) != NULL) {
        mpz_clear(num);
    }
    va_end(args);
}
