#include "selection.h"
#include "integer/bignum-util.h"
#include <integer/mini-gmp.h>
#include <stdlib.h>
#include <string.h>

// the spread of `choose_ordered`
static void choose_ordered_spr (mpz_t to, const source* src) {
    mpz_rel_fac_ui(to, src->len, src->amount);
}

// make an ordered selection from a source, and place it in `to`
static void choose_ordered (char* to, const source* src, mpz_t key) {
    // int i = 0;
    char elts_mut[MAX_SRC_SIZE] = {};
    strcpy(elts_mut, src->elts);
    num_t amount_mut = src->amount;
    num_t rem = 0;
    num_t len = src->len;
    while (amount_mut > 0) {
        rem = mpz_fdiv_q_ui(key, key, len);
        *to = elts_mut[rem];
        memmove(elts_mut + rem, elts_mut + rem + 1, len - rem);
        len -= 1;
        amount_mut -= 1;
        to++;
    }
    *to = '\0';
}

// make selections from multiple sources and store them in `to`
// `key` is consumed
static void multi_choose_ordered (char** to, const source* srcs, num_t size, mpz_t key) {
    mpz_new(key_mod); mpz_new(spr);
    for (int i = 0; i < size; i++) {
        choose_ordered_spr(spr, srcs+i);
        mpz_fdiv_qr(key, key_mod, key, spr);
        choose_ordered(to[i], srcs+i, key_mod);
    }
    mpz_clear(key_mod); mpz_clear(spr); mpz_clear(key);
}

// merge two lists, preseving order, and put the result in `to`
// `key` is consumed
static void merge_two_lists (char* to, const char* lst1, const char* lst2, mpz_t key) {
    num_t n = strlen(lst1), m = strlen(lst2), L = n + m;
    mpz_new(spr1);   // C(L-1, n-1)
    mpz_new(sum);    // C(L,   n) = spr1 + spr2
    if (n && m) {
        mpz_bin_uiui(spr1, L - 1, n - 1);
        mpz_bin_uiui(sum,  L,     n);
    }
    char early = 0;
    while (n + m > 0) {
        if (n == 0) { strcpy(to, lst2); early = 1; break; }
        if (m == 0) { strcpy(to, lst1); early = 1; break; }
        mpz_mod(key, key, sum);
        if (mpz_cmp(key, spr1) < 0) {
            *to++ = *lst1++;
            mpz_swap(sum, spr1);
            mpz_mul_ui(spr1, sum, n - 1);
            mpz_divexact_ui(spr1, spr1, n + m - 1);
            n--;
        } else {
            *to++ = *lst2++;
            mpz_sub(key, key, spr1);
            mpz_sub(sum, sum, spr1);
            mpz_mul_ui(spr1, spr1, m);
            mpz_divexact_ui(spr1, spr1, n + m - 1);
            m--;
        }
    }
    if (!early) {
        *to = '\0';
    }
    mpz_clear(spr1); mpz_clear(sum); mpz_clear(key);
}

// spread of `merge_lists`
static void merge_lists_spr (mpz_t to, char** lsts, const num_t size) {
    mpz_set_ui(to, 1);
    mpz_new(num); mpz_new(den);
    num_t s = 0;
    for (num_t i = 0; i < size; i++) {
        num_t n = strlen(lsts[i]);
        s += n;
        if (i == 0 || n == 0) { continue; }
        num_t k = (n <= s - n) ? n : s - n;
        if (k == 0) { continue; }
        if (k == 1) { mpz_mul_ui(to, to, s); continue; }
        mpz_set_ui(num, 1);
        for (num_t j = 0; j < k; j++) { mpz_mul_ui(num, num, s - j); }
        mpz_fac_ui(den, k);
        mpz_divexact(num, num, den);
        mpz_mul(to, to, num);
    }
    mpz_clear(num); mpz_clear(den);
}

// merge multiple lists into one, preserving order
// `key` is consumed
static void merge_lists (char* to, char** lsts, const num_t size, mpz_t key) {
    if (size == 0) { *to = '\0'; mpz_clear(key); return; }
    if (size == 1) { strcpy(to, lsts[0]); mpz_clear(key); return; }
    if (size == 2) { merge_two_lists(to, lsts[0], lsts[1], key); return; }
    mpz_new(spr);
    merge_lists_spr(spr, lsts+1, size-1);
    mpz_new(key_mod);
    mpz_fdiv_qr(key, key_mod, key, spr);
    char to2[MAX_SRC_SIZE];
    merge_lists(to2, lsts+1, size-1, key_mod);
    merge_two_lists(to, lsts[0], to2, key);
    mpz_clear(spr);
}

// select a password string from a given source configuration, and put it in `to`.
// `key` is consumed
void select_password (char* to, const configuration* config, mpz_t key) {
    char buf[config->size][MAX_SRC_SIZE];
    char* selections[config->size];
    for (num_t i = 0; i < config->size; i++) { selections[i] = buf[i]; }
    mpz_new(spr); mpz_set_ui(spr, 1);
    mpz_new(curfactor);
    for (num_t i = 0; i < config->size; i++) {
        mpz_rel_fac_ui(curfactor, config->srcs[i].len, config->srcs[i].amount);
        mpz_mul(spr, spr, curfactor);
    }
    mpz_new(key_mod);
    mpz_fdiv_qr(key, key_mod, key, spr);
    multi_choose_ordered(selections, config->srcs, config->size, key_mod);
    merge_lists(to, selections, config->size, key);
    mpz_clear(spr); mpz_clear(curfactor);
}

// produce a random num_t in range [0, range-1]
static unsigned long random_in_range (num_t range) {
    unsigned int total = (unsigned int) RAND_MAX + 1U;
    unsigned int limit = total - (total % range);
    unsigned int sample;
    do {
        sample = (unsigned int)rand();
    } while (sample >= limit);
    return (unsigned long)(sample % range);
}

// produce a random key in range from 0 to `range`
// this assumes `srand()` has been called by the caller
void random_key (mpz_t to, const configuration* config) {
    mpz_set_ui(to, 0);
    for (num_t i = 0; i < config->size; i++) {
        num_t n = config->srcs[i].len;
        for (num_t j = 0; j < config->srcs[i].amount; j++) {
            num_t range = n - j;
            unsigned long cur_digit = random_in_range(range);
            mpz_mul_ui(to, to, range);
            mpz_add_ui(to, to, cur_digit);
        }
    }
}
