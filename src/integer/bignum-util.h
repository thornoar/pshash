#ifndef _BIGNUM_UTIL_H
#define _BIGNUM_UTIL_H

#include "mini-gmp.h"

#define BIGNUM_MAX_BYTES (512/8)
#define BIGNUM_MAX_CHARS 128
#define num_t unsigned short int

#define mpz_new(name) mpz_t name; mpz_init(name)

// void print (mpz_t x);
void mpz_rel_fac_ui (mpz_t, num_t, num_t);
// void mpz_cnk_ui (mpz_t, num_t, num_t);
// num_t sum (const num_t*, const num_t);
// void mpz_fac_prod (mpz_t, const num_t*, const num_t);

#endif
