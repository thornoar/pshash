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

static const char elts_lower[] = "ckapzfitqdxnwehrolmbyvsujg";
static const char elts_upper[] = "RQLIANBKJYVWPTEMCZSFDOGUHX";
static const char elts_special[] = "=!*@?$%#&-+^";
static const char elts_digits[] = "1952074386";

static const source max_srcs[] = {
    { elts_lower, 26, 26 },
    { elts_upper, 26, 26 },
    { elts_special, 12, 12 },
    { elts_digits, 10, 10 },
};
static const configuration max_config = { max_srcs, 4 };

// void choose_ordered (char*, const struct source, mpz_t);
// void multi_choose_ordered (char**, const struct source*, num_t, mpz_t);
// void shuffleList (char*, const char*, mpz_t);
// void merge_two_lists (char*, const char*, const char*, mpz_t);
// void merge_lists (char*, char**, num_t, mpz_t);
void select_password (char* to, const configuration* config, mpz_t key);
// void parse_private_key (mpz_t, const char*);
// void parse_public_key (mpz_t, const char*);

#endif
