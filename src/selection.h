#ifndef _SELECTION_H
#define _SELECTION_H

#include "integer/lib.h"

#define MAX_SRC_SIZE 128
#define MAX_SRC_COUNT 4

typedef struct source {
    const char* elts;
    const num_t len;
    const num_t amount;
} source;

typedef struct configuration {
    const source* srcs;
    const num_t size;
} configuration;

// Built-in configurations, defined in `selection.c`
extern const configuration max_config[1];
extern const configuration long_config[1];
extern const configuration medium_config[1];
extern const configuration short_config[1];
extern const configuration anlong_config[1];
extern const configuration anshort_config[1];
extern const configuration longpin_config[1];
extern const configuration mediumpin_config[1];
extern const configuration pin_config[1];

// compute the effective key range for the given source configuration
void key_range(mpz_t to, const configuration* config);

// select a password string from a given source configuration, using the `key`.
// this function should be periodic with respect to the key, with period
// `key_range(config)`.
// the `key` is consumed
void select_password (char* to, const configuration* config, mpz_t key);

#endif
