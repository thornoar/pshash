#ifndef _KEYS_H
#define _KEYS_H

#include "selection.h"

// produce a random key in range from 0 to `key_range(config)`.
// this assumes `srand()` has been called by the caller
void random_key (mpz_t to, const configuration* config);

#endif
