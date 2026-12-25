#ifndef _BIGNUM_UTIL_H
#define _BIGNUM_UTIL_H

#include "mini-gmp.h"

#define BIGNUM_MAX_BYTES 1024
#define BIGNUM_MAX_CHARS 1024
#define num_t unsigned short int
#define byte unsigned char

#define mpz_new(name) mpz_t name; mpz_init(name)

// Print an mpz_t to the console, as `$name = $op`.
// Returns PRINT_FAILURE if printing fails, 0 otherwise.
int print(const char* name, const mpz_t op);

// Compute the relative factorial (n|m)! = n!/(n-m)!.
void mpz_rel_fac_ui (mpz_t to, num_t n, num_t m);

// Patch a key in range [0,range-1] by shifting it by `patch` modulo `range`.
void mpz_patch (mpz_t num, const mpz_t range, unsigned long patch);

// Wipe an `mpz_t` and return its memory to the OS
void mpz_erase(mpz_t num);

// Clear multiple mpz_t numbers at once, terminating the list with NULL.
void mpz_erase_batch(mpz_t first, ...);

#endif
