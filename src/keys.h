#ifndef _KEYS_H
#define _KEYS_H

#include "selection.h"

#define MNEM_MAX_LEN BIGNUM_MAX_BYTES*2
#define PUBSTR_MAX_LEN (BIGNUM_MAX_BYTES*8)/5

extern const char public_chars[32+1];

// produce a random key in range from 0 to `range-1`
// and place it in `to`. this assumes `srand()` has been called
// by the caller
int random_key (mpz_t to, const mpz_t range);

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

// the inverse of `read_public_key`: convert `key` to a string and
// place it in `to`
void show_public_key (char* to, const mpz_t key);

// calculate the maximum length that a public keystring can have
// that guarantees the corresponding public key to be within `range`.
size_t effective_pubstr_length (const mpz_t range);

#endif
