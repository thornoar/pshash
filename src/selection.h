#ifndef _SELECTION_H
#define _SELECTION_H

#include "integer/bignum-util.h"
#include <string.h>
#include <stdlib.h>

#define MAX_SRC_SIZE 128

typedef struct source {
    char* elts;
    num_t len;
    num_t amount;
} source;

typedef struct configuration {
    struct source* srcs;
    num_t size;
} configuration;

// void choose_ordered (char*, const struct source, mpz_t);
// void multi_choose_ordered (char**, const struct source*, num_t, mpz_t);
// void shuffleList (char*, const char*, mpz_t);
// void merge_two_lists (char*, const char*, const char*, mpz_t);
// void merge_lists (char*, char**, num_t, mpz_t);
void select_password (char* to, const configuration* config, mpz_t key);
void random_key (mpz_t to, const configuration* config);
// void parse_private_key (mpz_t, const char*);
// void parse_public_key (mpz_t, const char*);

#endif
