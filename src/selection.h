#ifndef _SELECTION_H
#define _SELECTION_H

#include "integer/lib.h"

// This number of bytes MUST accomodate any value that can be produced
// via `key_range(config)` for any supported `config`
#define KEY_MAX_BYTES 47

#define RANGE_MAX_CHARS 128
#define MAX_SRC_SIZE 128
#define MAX_DISTR_SIZE 32
#define SRC_COUNT 4

#define ELTS_LOWER_LEN 26
#define ELTS_UPPER_LEN 26
#define ELTS_SPECIAL_LEN 12
#define ELTS_DIGITS_LEN 10

typedef struct source {
    const char* elts;
    const num_t len;
    num_t amount;
} source;

typedef struct configuration {
    source* srcs;
    const num_t size;
} configuration;

extern const char elts_lower[];
extern const char elts_upper[];
extern const char elts_special[];
extern const char elts_digits[];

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

// Compute the effective key range for the given source configuration.
void key_range(mpz_t to, const configuration* config);

// Select a password string from a given source configuration, using the `key`.
// this function should be periodic with respect to the key, with period
// `key_range(config)`.
//
// `key` is modified
void choose_and_merge (char* to, const configuration* config, mpz_t key);

// The inverse of `choose_and_merge`: return a number that would produce
// a given password as the result of selection. An error code is returned
// if the password contains invalid characters. This function also sets
// the source configuration that would produce the specified password.
//
// `to` and `config` are output parameters.
int unchoose_and_merge (mpz_t to, configuration* config, const char* pwd);

// Place a shorthand specification of the source distribution of `config`
// in `to`. E.g. "[(26,8),(26,8),(12,5),(10,4)]"
void get_distribution_string (char* to, const configuration* config, num_t* pwd_len);

#endif
