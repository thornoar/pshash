#ifndef _CIPHER_H
#define _CIPHER_H

#include "integer/lib.h"
#include <stdbool.h>

#define NUM_ROUNDS 32
// #define KEY_BYTESIZE 64
#define BLOCK_BYTESIZE 64
// #define BLAKE2_OUT_BYTESIZE 64
#define DIGEST_BYTESIZE 32
#define MAC_BYTESIZE 32

// Assuming that `m` and `k` are in range [0, range-1],
// encrypt the message `m` with key `k` and place the result in `to`,
// which will also be in range from 0 to `range-1`.
// If `decipher` is non-zero, reverse the operation (decrypt `m` into `to`).
int encrypt_number (mpz_t to, const mpz_t range, const mpz_t m, const mpz_t k, bool decipher);

#endif
