#include "selection.h"
#include <integer/util.h>

// delete an element from an array
void exclude (char* arr) {
    while (*arr != '\0') { *arr = *(arr+1); arr++; }
}

// the spread of `choose_ordered`
void choose_ordered_spr (mpz_t to, const source* src) {
    mpz_rel_fac_ui(to, strlen(src->elts), src->amount);
}

// make an ordered selection from a source, and place it in `to`
void choose_ordered (char* to, const source* src, mpz_t key) {
    // int i = 0;
    char elts_mut[MAXSIZE_SMALL] = {};
    strcpy(elts_mut, src->elts);
    num_t amount_mut = src->amount;
    num_t rem = 0;
    num_t len = strlen(elts_mut);
    while (amount_mut > 0) {
        rem = mpz_fdiv_q_ui(key, key, len);
        *to = elts_mut[rem];
        exclude(elts_mut + rem);
        len -= 1;
        amount_mut -= 1;
        to++;
    }
    *to = '\0';
}

// make selections from multiple sources and store them in `to`
void multi_choose_ordered (char** to, const source* srcs, num_t size, mpz_t key) {
    mpz_new(key_mod); mpz_new(spr);
    for (int i = 0; i < size; i++) {
        choose_ordered_spr(spr, srcs+i);
        mpz_fdiv_qr(key, key_mod, key, spr);
        choose_ordered(to[i], srcs+i, key_mod);
    }
    mpz_clear(key_mod); mpz_clear(spr);
}

// the spread of `merge_two_lists`
void merge_two_lists_spr (mpz_t to, num_t n, num_t m) {
    mpz_new(a); mpz_new(b); mpz_new(c);
    mpz_fac_ui(a, n + m);
    mpz_fac_ui(b, n);
    mpz_fac_ui(c, m);
    mpz_mul(b, b, c);
    mpz_divexact(to, a, b);
    mpz_clear(a); mpz_clear(b); mpz_clear(c);
}

// merge two lists, preseving order, and put the result in `to`
void merge_two_lists (char* to, const char* lst1, const char* lst2, mpz_t key) {
    num_t len1 = strlen(lst1), len2 = strlen(lst2);
    mpz_new(spr1);
    mpz_new(spr2);
    mpz_new(sum);
    while (len1 + len2 > 0) {
        if (len1 == 0) { strcpy(to, lst2); return; }
        if (len2 == 0) { strcpy(to, lst1); return; }
        merge_two_lists_spr(spr1, len1 - 1, len2);
        merge_two_lists_spr(spr2, len1, len2 - 1);
        mpz_add(sum, spr1, spr2);
        mpz_mod(key, key, sum);
        if (mpz_cmp(key, spr1) < 0) {
            mpz_add_ui(key, key, *lst1);
            *to = *lst1;
            lst1 += 1;
            len1 -= 1;
        } else {
            mpz_sub(key, key, spr1);
            mpz_add_ui(key, key, *lst2);
            *to = *lst2;
            lst2 += 1;
            len2 -= 1;
        }
        to++;
    }
    mpz_clear(spr1); mpz_clear(spr2); mpz_clear(sum);
    *to = '\0';
}

// spread of `merge_lists`
void merge_lists_spr (mpz_t to, char** lsts, const num_t size) {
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
void merge_lists (char* to, char** lsts, num_t size, mpz_t key) {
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
    char selections[config->size][MAXSIZE_SMALL];
    mpz_new(spr); mpz_set_ui(spr, 1);
    mpz_new(curprod);
    for (int i = 0; i < config->size; i++) {
        mpz_rel_fac_ui(curprod, strlen(config->srcs[i].elts), config->srcs[i].amount);
        mpz_mul(spr, spr, curprod);
    }
    mpz_new(key_mod);
    mpz_fdiv_qr(key, key_mod, key, spr);
    multi_choose_ordered((char**)selections, config->srcs, config->size, key_mod);
    merge_lists(to, (char**)selections, config->size, key);
    mpz_clear(spr); mpz_clear(curprod); mpz_clear(key_mod);
}
