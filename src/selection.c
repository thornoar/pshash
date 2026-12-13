#include "selection.h"
#include <integer/util.h>
#include <string.h>

// the spread of `choose_ordered`
static void choose_ordered_spr (mpz_t to, const source* src) {
    mpz_rel_fac_ui(to, src->len, src->amount);
}

// make an ordered selection from a source, and place it in `to`
static void choose_ordered (char* to, const source* src, mpz_t key) {
    // int i = 0;
    char elts_mut[MAXSIZE_SMALL] = {};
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
static void multi_choose_ordered (char** to, const source* srcs, num_t size, mpz_t key) {
    mpz_new(key_mod); mpz_new(spr);
    for (int i = 0; i < size; i++) {
        choose_ordered_spr(spr, srcs+i);
        mpz_fdiv_qr(key, key_mod, key, spr);
        choose_ordered(to[i], srcs+i, key_mod);
    }
    mpz_clear(key_mod); mpz_clear(spr);
}

// merge two lists, preseving order, and put the result in `to`
static void merge_two_lists (char* to, const char* lst1, const char* lst2, mpz_t key) {
    num_t n = strlen(lst1), m = strlen(lst2), L = n + m;
    mpz_new(spr1);   // C(L-1, n-1)
    mpz_new(sum);    // C(L,   n) = spr1 + spr2
    if (n && m) {
        mpz_cnk_ui(spr1, L - 1, n - 1);
        mpz_cnk_ui(sum,  L,     n);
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
    mpz_clear(spr1); mpz_clear(sum);
}

// spread of `merge_lists`
static void merge_lists_spr (mpz_t to, char** lsts, const num_t size) {
    num_t arr[MAXSIZE_SMALL] = {};
    for (num_t i = 0; i < size; i++) { arr[i] = strlen(lsts[i]); }
    num_t cursum = sum(arr, size);
    mpz_new(a);
    mpz_fac_ui(a, cursum);
    mpz_new(b);
    mpz_fac_prod(b, arr, size);
    mpz_divexact(to, a, b);
    mpz_clear(a); mpz_clear(b);
}

// merge multiple lists into one, preserving order
static void merge_lists (char* to, char** lsts, num_t size, mpz_t key) {
    if (size == 0) { *to = '\0'; return; }
    if (size == 1) { strcpy(to, lsts[0]); return; }
    if (size == 2) { merge_two_lists(to, lsts[0], lsts[1], key); return; }
    mpz_new(spr);
    merge_lists_spr(spr, lsts+1, size-1);
    mpz_new(key_mod);
    mpz_fdiv_qr(key, key_mod, key, spr);
    char to2[MAXSIZE_SMALL];
    merge_lists(to2, lsts+1, size-1, key_mod);
    merge_two_lists(to, lsts[0], to2, key);
    mpz_clear(spr); mpz_clear(key_mod);
}

// Tested
void select_password (char* to, const configuration* config, mpz_t key) {
    char buf[config->size][MAXSIZE_SMALL];
    char* selections[config->size];
    for (num_t i = 0; i < config->size; i++) { selections[i] = buf[i]; }
    mpz_new(spr); mpz_set_ui(spr, 1);
    mpz_new(curprod);
    for (int i = 0; i < config->size; i++) {
        mpz_rel_fac_ui(curprod, config->srcs[i].len, config->srcs[i].amount);
        mpz_mul(spr, spr, curprod);
    }
    mpz_new(key_mod);
    mpz_fdiv_qr(key, key_mod, key, spr);
    multi_choose_ordered(selections, config->srcs, config->size, key_mod);
    merge_lists(to, selections, config->size, key);
    mpz_clear(spr); mpz_clear(curprod); mpz_clear(key_mod);
}
