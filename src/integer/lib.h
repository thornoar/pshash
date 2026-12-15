#ifndef _BIGNUM_UTIL_H
#define _BIGNUM_UTIL_H

#include "mini-gmp.h"

#define BIGNUM_MAX_BYTES 48
#define BIGNUM_MAX_CHARS 128
#define num_t unsigned short int

#define mpz_new(name) mpz_t name; mpz_init(name)

// print an mpz_t to the console, as `$name = $op`
void print(const char* name, const mpz_t op);

// compute the relative factorial (n|m)! = n!/(n-m)!
void mpz_rel_fac_ui (mpz_t to, num_t n, num_t m);

// // compute the numbers `a`, `b` that satisfy `a * b = x`,
// // such that the distance between `a` and `b` is minimal
// void mpz_closest_factors (mpz_t a, mpz_t b, const mpz_t x);

#endif
