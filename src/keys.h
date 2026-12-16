#ifndef _KEYS_H
#define _KEYS_H

#include "selection.h"

#define MNEM_MAX_LEN BIGNUM_MAX_BYTES*2

// produce a random key in range from 0 to `key_range(config)`
// and place it in `to`. this assumes `srand()` has been called
// by the caller
int random_key (mpz_t to, const configuration* config);

// read a key from a mnemonic incantation, by interpreting each pair of
// characters in `mnemonic` as one byte of the key, and place the number
// in `to`. the result is reduced modulo `range`.
int read_key_mnemonic (mpz_t to, const char* mnemonic, const mpz_t range);

// read a public key (e.g. "google", "spotify", "telegram") into
// the key `to`, reducing modulo `range`
int read_public_key (mpz_t to, const char* str, const mpz_t range);

// the inverse of `read_key_mnemonic`: produce a mnemonic incantation
// from `key` and place it in `to`, inserting spaces after each 6
// characters
void show_key_mnemonic (char* to, const mpz_t key);

#endif
