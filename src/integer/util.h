#ifndef UTIL
#define UTIL

#include "mini-gmp.h"

#define MAXSIZE_SMALL 128
#define MAXSIZE_BIG 2048
#define num_t unsigned short int

#define mpz_new(name) mpz_t name; mpz_init(name)

// void print (mpz_t x);
void mpz_rel_fac_ui (mpz_t, num_t, num_t);
void mpz_cnk_ui (mpz_t, num_t, num_t);
num_t sum (const num_t*, const num_t);
void mpz_fac_prod (mpz_t, const num_t*, const num_t);

#endif
