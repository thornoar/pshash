#ifndef _PSHASH_H
#define _PSHASH_H

#include "selection.h"
#include "cipher.h"

// Compute the password from two keystrings, a patch value, and the
// source configuration, placing the result in `to`.
int generate_password (
    char* to,
    const char* public_str,
    const char* secret_str,
    unsigned long patch,
    const configuration* config
);

// The inverse of `generate_password`: retrieve the public key from
// the final password and the secret key. The source configuration is
// inferred from the password. An error code is returned on incorrect
// input data.
int retrieve_public_key (
    char* to,
    const char* pwd_str,
    const char* secret_str,
    unsigned long patch,
    configuration* config
);

// Compute the range of a source configuration, and the approximate
// maximum length of the public key. The range is written in base 10
// to `range_str`.
void compute_stats (
    char* range_str,
    size_t* range_bits,
    size_t* pubstr_len,
    const configuration* config
);

// Select a password from `config` based on the key stored in `keystr`,
// and place the result in `to`. This is not a cryptographically secure
// operation, so it should NOT be used by itself to produce actual
// passwords. Use `generate_password` instead.
int select_password (
    char* to,
    const char* keystr,
    const configuration* config
);

#endif
