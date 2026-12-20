#ifndef _PSHASH_H
#define _PSHASH_H

#include "selection.h"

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
    unsigned long patch
);

#endif
