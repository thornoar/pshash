#ifndef _BIGNUM_UTIL_H
#define _BIGNUM_UTIL_H

#include "mini-gmp.h"

#define BIGNUM_MAX_BYTES 48
#define BIGNUM_MAX_CHARS 128
#define num_t unsigned short int

#define mpz_new(name) mpz_t name; mpz_init(name)

void debug_print(const char* name, const mpz_t op);
void mpz_rel_fac_ui (mpz_t, num_t, num_t);
void mpz_cnk_ui (mpz_t, num_t, num_t);
void mpz_closest_factors (mpz_t, mpz_t, const mpz_t);

#endif
