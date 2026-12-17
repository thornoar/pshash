#ifndef _BIGNUM_UTIL_H
#define _BIGNUM_UTIL_H

#include "mini-gmp.h"

#define KEY_MAX_BYTES 47
#define BIGNUM_MAX_BYTES 1024
#define BIGNUM_MAX_CHARS 1024
#define num_t unsigned short int
#define byte unsigned char

#define mpz_new(name) mpz_t name; mpz_init(name)

// Print an mpz_t to the console, as `$name = $op`.
void print(const char* name, const mpz_t op);

// Compute the byte count that mpz_export(..., 1, ..., 0, ...) would produce.
size_t mpz_export_bytesize(const mpz_t op);

// Compute the relative factorial (n|m)! = n!/(n-m)!.
void mpz_rel_fac_ui (mpz_t to, num_t n, num_t m);

#endif
