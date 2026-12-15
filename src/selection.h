#ifndef _SELECTION_H
#define _SELECTION_H

#include "integer/lib.h"

#define MAX_SRC_SIZE 128

typedef struct source {
    const char* elts;
    const num_t len;
    const num_t amount;
} source;

typedef struct configuration {
    const source* srcs;
    const num_t size;
} configuration;

extern const configuration max_config[1];
extern const configuration long_config[1];
extern const configuration medium_config[1];
extern const configuration short_config[1];
extern const configuration anlong_config[1];
extern const configuration anshort_config[1];
extern const configuration longpin_config[1];
extern const configuration mediumpin_config[1];
extern const configuration pin_config[1];

// void choose_ordered (char*, const struct source, mpz_t);
// void multi_choose_ordered (char**, const struct source*, num_t, mpz_t);
// void shuffleList (char*, const char*, mpz_t);
// void merge_two_lists (char*, const char*, const char*, mpz_t);
// void merge_lists (char*, char**, num_t, mpz_t);
void select_password (char* to, const configuration* config, mpz_t key);
// void parse_private_key (mpz_t, const char*);
// void parse_public_key (mpz_t, const char*);

#endif
