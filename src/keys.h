#ifndef _KEYS_H
#define _KEYS_H

#include "selection.h"

#define MNEM_MAX_LEN 128
#define MAX_PUBSTR_LEN 75

#define PUBLIC_CHARS_NUM 42

extern const char public_chars[PUBLIC_CHARS_NUM+1];

// Produce a random key in range from 0 to `range-1`
// and place it in `to`. This assumes `srand()` has been called
// by the caller.
int random_key (mpz_t to, const mpz_t range);

// Read a secret key, which may be either an integer literal or
// a mnemonic incantation.
int read_secret_key (mpz_t to, const char* str, const mpz_t range);

// Read a public key (e.g. "google", "spotify", "telegram") into
// the key `to`, reducing modulo `range`.
int read_public_key (mpz_t to, const char* str, const mpz_t range);

// The inverse of `read_key_mnemonic`: produce a mnemonic incantation
// from `key` and place it in `to`, inserting spaces after each 6
// characters.
void show_key_mnemonic (char* to, const mpz_t key);

// The inverse of `read_public_key`: convert `key` to a string and
// place it in `to`.
void show_public_key (char* to, const mpz_t key);

// Calculate the maximum length that a public keystring can have
// that guarantees the corresponding public key to be within `range`.
size_t effective_pubstr_length (const mpz_t range);

#endif
