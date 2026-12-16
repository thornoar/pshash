#ifndef _BIGNUM_UTIL_H
#define _BIGNUM_UTIL_H

#include "mini-gmp.h"

#define KEY_MAX_BYTES 46
#define BIGNUM_MAX_BYTES 2048
#define BIGNUM_MAX_CHARS 128
#define num_t unsigned short int
#define byte unsigned char

#define mpz_new(name) mpz_t name; mpz_init(name)

// print an mpz_t to the console, as `$name = $op`
int print(const char* name, const mpz_t op);

// compute the relative factorial (n|m)! = n!/(n-m)!
void mpz_rel_fac_ui (mpz_t to, num_t n, num_t m);

#endif
