#ifndef _KEYS_H
#define _KEYS_H

#include <stdbool.h>
#include "selection.h"

#define MNEM_MAX_LEN 128
#define NUM_MAX_LEN 128
#define KEYSTR_MAX_LEN 128
#define MAX_PUBSTR_LEN 75

#define PUBLIC_CHARS_NUM 42

extern const char public_chars[PUBLIC_CHARS_NUM+1];

// Produce a random key in range from 0 to `range-1`
// and place it in `to`.
int random_key (mpz_t to, const mpz_t range);

// Read a secret key, which may be either an integer literal or
// a mnemonic incantation.
int read_secret_key (mpz_t to, const char* str, const mpz_t range);

// Read a public key (e.g. "google", "spotify", "telegram") into
// the key `to`, reducing modulo `range`.
int read_public_key (mpz_t to, const char* str, const mpz_t range);

// Read a base-10 number, returning an error on malformed input.
// The number is then reduced modulo `range` and placed into `to`.
int read_numeric_key (mpz_t to, const char* str, const mpz_t range);

// The inverse of `read_key_mnemonic`: produce a mnemonic incantation
// from `key` and place it in `to`, inserting spaces after each 6
// characters.
void show_key_mnemonic (char* to, const mpz_t key, bool insert_spaces);

// The inverse of `read_public_key`: convert `key` to a string and
// place it in `to`.
void show_public_key (char* to, const mpz_t key);

// Calculate the maximum length that a public keystring can have
// that guarantees the corresponding public key to be within `range`.
size_t effective_pubstr_length (const mpz_t range);

// Check the validity of a secret key string, returning an error code
// on invalid strings.
int valid_secret_key (const char* keystr, const configuration* config);

#endif
