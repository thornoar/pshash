#include <error.h>
#include <selection.h>
#include <string.h>

// Constant definitions

const char elts_lower[] = "ckapzfitqdxnwehrolmbyvsujg";
const char elts_upper[] = "RQLIANBKJYVWPTEMCZSFDOGUHX";
const char elts_special[] = "=!*@?$%#&-+^";
const char elts_digits[] = "1952074386";

static source max_srcs[] = {
    { elts_lower, ELTS_LOWER_LEN, 26 },
    { elts_upper, ELTS_UPPER_LEN, 26 },
    { elts_special, ELTS_SPECIAL_LEN, 12 },
    { elts_digits, ELTS_DIGITS_LEN, 10 },
};
const configuration max_config[1] = {{ max_srcs, 4 }};

static source long_srcs[] = {
    { elts_lower, ELTS_LOWER_LEN, 8 },
    { elts_upper, ELTS_UPPER_LEN, 8 },
    { elts_special, ELTS_SPECIAL_LEN, 5 },
    { elts_digits, ELTS_DIGITS_LEN, 4 },
};
const configuration long_config[1] = {{ long_srcs, 4 }};

static source medium_srcs[] = {
    { elts_lower, ELTS_LOWER_LEN, 5 },
    { elts_upper, ELTS_UPPER_LEN, 5 },
    { elts_special, ELTS_SPECIAL_LEN, 5 },
    { elts_digits, ELTS_DIGITS_LEN, 5 },
};
const configuration medium_config[1] = {{ medium_srcs, 4 }};

static source short_srcs[] = {
    { elts_lower, ELTS_LOWER_LEN, 4 },
    { elts_upper, ELTS_UPPER_LEN, 4 },
    { elts_special, ELTS_SPECIAL_LEN, 4 },
    { elts_digits, ELTS_DIGITS_LEN, 4 },
};
const configuration short_config[1] = {{ short_srcs, 4 }};

static source anlong_srcs[] = {
    { elts_lower, ELTS_LOWER_LEN, 7 },
    { elts_upper, ELTS_UPPER_LEN, 7 },
    { elts_digits, ELTS_DIGITS_LEN, 7 },
};
const configuration anlong_config[1] = {{ anlong_srcs, 3 }};

static source anshort_srcs[] = {
    { elts_lower, ELTS_LOWER_LEN, 4 },
    { elts_upper, ELTS_UPPER_LEN, 4 },
    { elts_digits, ELTS_DIGITS_LEN, 4 },
};
const configuration anshort_config[1] = {{ anshort_srcs, 3 }};

static source pin_srcs[] = {
    { elts_digits, ELTS_DIGITS_LEN, 4 },
};
const configuration pin_config[1] = {{ pin_srcs, 1 }};

static source mediumpin_srcs[] = {
    { elts_digits, ELTS_DIGITS_LEN, 6 },
};
const configuration mediumpin_config[1] = {{ mediumpin_srcs, 1 }};

static source longpin_srcs[] = {
    { elts_digits, ELTS_DIGITS_LEN, 8 },
};
const configuration longpin_config[1] = {{ longpin_srcs, 1 }};

// Functions

// the spread of `choose_ordered`
static void choose_ordered_spr (mpz_t to, const source* src) {
    mpz_rel_fac_ui(to, src->len, src->amount);
}

// make an ordered selection from a source, and place it in `to`
static void choose_ordered (char* to, const source* src, mpz_t key) {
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

// recover the key that would produce `pwd` via `choose_ordered` from `src`
// (inverse of `choose_ordered`). The result is placed in `to`.
static void unchoose_ordered (mpz_t to, const source* src, const char* pwd) {
    char elts_mut[MAX_SRC_SIZE] = {};
    strcpy(elts_mut, src->elts);
    num_t len = src->len;
    mpz_set_ui(to, 0);
    mpz_new(factor); mpz_set_ui(factor, 1);
    mpz_new(term);
    for (num_t j = 0; j < src->amount; j++) {
        num_t rem = 0;
        while (rem < len && elts_mut[rem] != pwd[j]) {
            rem++;
        }
        mpz_set_ui(term, rem);
        mpz_mul(term, term, factor);
        mpz_add(to, to, term);
        mpz_mul_ui(factor, factor, len);
        memmove(elts_mut + rem, elts_mut + rem + 1, len - rem);
        len--;
    }
    mpz_clears(factor, term, NULL);
}

// make selections from multiple sources and store them in `to`
// `key` is modified
static void multi_choose_ordered (char** to, const source* srcs, num_t size, mpz_t key) {
    mpz_new(key_mod); mpz_new(spr);
    for (int i = 0; i < size; i++) {
        choose_ordered_spr(spr, srcs+i);
        mpz_fdiv_qr(key, key_mod, key, spr);
        choose_ordered(to[i], srcs+i, key_mod);
    }
    mpz_clears(key_mod, spr, NULL);
}

// recover the key that would produce `lsts` via `multi_choose_ordered`
// (inverse of `multi_choose_ordered`). The result is placed in `to`.
static void unmulti_choose_ordered (mpz_t to, char** lsts, const source* srcs, num_t size) {
    mpz_set_ui(to, 0);
    mpz_new(factor); mpz_set_ui(factor, 1);
    mpz_new(spr);
    mpz_new(key_i);
    for (num_t i = 0; i < size; i++) {
        unchoose_ordered(key_i, srcs + i, lsts[i]);
        mpz_mul(key_i, key_i, factor);
        mpz_add(to, to, key_i);
        choose_ordered_spr(spr, srcs + i);
        mpz_mul(factor, factor, spr);
    }
    mpz_clears(factor, spr, key_i, NULL);
}

// compute the key range of `multi_choose_ordered` from `config`, and place it in `to`
static void multi_choose_spr (mpz_t to, const configuration* config) {
    mpz_set_ui(to, 1);
    mpz_new(curfactor);
    for (num_t i = 0; i < config->size; i++) {
        mpz_rel_fac_ui(curfactor, config->srcs[i].len, config->srcs[i].amount);
        mpz_mul(to, to, curfactor);
    }
    mpz_clear(curfactor);
}

// merge two lists, preseving order, and put the result in `to`
// `key` is modified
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
    mpz_clears(spr1, sum, NULL);
}

// Recover the key that would interleave `lst1` and `lst2` into `merged`
// (inverse of `merge_two_lists`). The result is placed in `to`.
static void unmerge_two_lists (mpz_t to, const char* lst1, const char* lst2, const char* merged) {
    num_t n = strlen(lst1), m = strlen(lst2);
    mpz_set_ui(to, 0);
    mpz_new(spr1);
    mpz_new(sum);
    if (n > 0 && m > 0) {
        mpz_bin_uiui(spr1, n + m - 1, n - 1);
        mpz_bin_uiui(sum,  n + m,     n);
    }
    while (n > 0 && m > 0) {
        if (*merged == *lst1) {
            // the next character came from lst1
            merged++; lst1++;
            mpz_swap(sum, spr1);
            mpz_mul_ui(spr1, sum, n - 1);
            mpz_divexact_ui(spr1, spr1, n + m - 1);
            n--;
        } else {
            // the next character came from lst2
            mpz_add(to, to, spr1);
            merged++; lst2++;
            mpz_sub(sum, sum, spr1);
            mpz_mul_ui(spr1, spr1, m);
            mpz_divexact_ui(spr1, spr1, n + m - 1);
            m--;
        }
    }
    mpz_clears(spr1, sum, NULL);
}

// spread of `merge_lists`
static void merge_lists_spr (mpz_t to, const num_t* lstsizes, const num_t size) {
    mpz_set_ui(to, 1);
    mpz_new(num); mpz_new(den);
    num_t s = 0;
    for (num_t i = 0; i < size; i++) {
        num_t n = lstsizes[i];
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
    mpz_clears(num, den, NULL);
}

// merge multiple lists into one, preserving order
// `key` is modified
static void merge_lists (char* to, char** lsts, const num_t* lstsizes, const num_t size, mpz_t key) {
    if (size == 0) { *to = '\0'; return; }
    if (size == 1) { strcpy(to, lsts[0]); return; }
    if (size == 2) { merge_two_lists(to, lsts[0], lsts[1], key); return; }
    mpz_new(spr);
    merge_lists_spr(spr, lstsizes+1, size-1);
    mpz_new(key_mod);
    mpz_fdiv_qr(key, key_mod, key, spr);
    char to2[MAX_SRC_SIZE];
    merge_lists(to2, lsts+1, lstsizes+1, size-1, key_mod);
    merge_two_lists(to, lsts[0], to2, key);
    mpz_clears(spr, key_mod, NULL);
}

// Recover the key that would merge `lsts` into `merged` (inverse of `merge_lists`).
// `srcs` and `lstsizes` describe the `size` lists in `lsts`. The result is placed in `to`.
static void unmerge_lists_rec (mpz_t to, char** lsts, const source* srcs, const num_t* lstsizes, const num_t size, const char* merged) {
    if (size == 0) { mpz_set_ui(to, 0); return; }
    if (size == 1) { mpz_set_ui(to, 0); return; }
    if (size == 2) { unmerge_two_lists(to, lsts[0], lsts[1], merged); return; }

    // remove characters belonging to the first source to obtain the tail merge
    char tail_merged[MAX_SRC_SIZE];
    char* o = tail_merged;
    for (const char* p = merged; *p != '\0'; p++) {
        if (strchr(srcs[0].elts, *p) == NULL) {
            *o++ = *p;
        }
    }
    *o = '\0';

    mpz_new(spr);
    merge_lists_spr(spr, lstsizes + 1, size - 1);

    // key_q encodes merging lsts[0] with the tail; key_r encodes merging the tail
    mpz_new(key_q);
    unmerge_two_lists(key_q, lsts[0], tail_merged, merged);

    mpz_new(key_r);
    unmerge_lists_rec(key_r, lsts + 1, srcs + 1, lstsizes + 1, size - 1, tail_merged);

    // original key = key_q * spr + key_r, matching merge_lists' decomposition
    mpz_mul(to, key_q, spr);
    mpz_add(to, to, key_r);

    mpz_clears(spr, key_q, key_r, NULL);
}

// Split `pwd` into per-source lists in `lsts` (preserving order) and recover the
// key that would produce `pwd` via `merge_lists`.
// Sets `config->srcs[i].amount` for each source. Returns INVALID_PWD_CHAR if a
// character is not found in any source. Assumes `lsts` has length `config->size`.
static int unmerge_lists (mpz_t to, configuration* config, char** lsts, const char* pwd) {
    for (num_t i = 0; i < config->size; i++) {
        config->srcs[i].amount = 0;
        lsts[i][0] = '\0';
    }

    for (const char* p = pwd; *p != '\0'; p++) {
        num_t found = 0;
        for (num_t i = 0; i < config->size; i++) {
            if (strchr(config->srcs[i].elts, *p) != NULL) {
                num_t pos = config->srcs[i].amount++;
                lsts[i][pos] = *p;
                lsts[i][pos + 1] = '\0';
                found = 1;
                break;
            }
        }
        if (!found) {
            copy_errbuf(errmsg, pwd);
            erraux[0] = *p;
            return INVALID_PWD_CHAR;
        }
    }

    num_t lstsizes[config->size];
    for (num_t i = 0; i < config->size; i++) {
        lstsizes[i] = config->srcs[i].amount;
    }

    unmerge_lists_rec(to, lsts, config->srcs, lstsizes, config->size, pwd);
    return 0;
}

// select a password string from a given source configuration, and put it in `to`.
// `key` is modified
void select_password (char* to, const configuration* config, mpz_t key) {
    char buf[config->size][MAX_SRC_SIZE];
    char* selections[config->size];
    for (num_t i = 0; i < config->size; i++) { selections[i] = buf[i]; }
    mpz_new(spr);
    multi_choose_spr(spr, config);
    mpz_new(key_mod);
    mpz_fdiv_qr(key, key_mod, key, spr);
    multi_choose_ordered(selections, config->srcs, config->size, key_mod);
    num_t sel_sizes[SRC_COUNT];
    for (num_t i = 0; i < config->size; i++) {
        sel_sizes[i] = config->srcs[i].amount;
    }
    merge_lists(to, selections, sel_sizes, config->size, key);
    mpz_clears(spr, key_mod, NULL);
}

// compute the key range of a given configuration, and place it in `to`
void key_range (mpz_t to, const configuration* config) {
    // mpz_set_ui(to, 1);
    mpz_new(merge_range);
    multi_choose_spr(to, config);
    num_t sel_sizes[SRC_COUNT];
    for (num_t i = 0; i < config->size; i++) {
        sel_sizes[i] = config->srcs[i].amount;
    }
    merge_lists_spr(merge_range, sel_sizes, config->size);
    mpz_mul(to, to, merge_range);
    mpz_clear(merge_range);
}

// static int infer_config (configuration* config, const char* pwd) {
//     for (num_t i = 0; i < config->size; i++) {
//         config->srcs[i].amount = 0;
//     }
//
//     const char* ptr = pwd;
//     while (*ptr != '\0') {
//         num_t found = 0;
//         for (num_t i = 0; i < config->size; i++) {
//             if (strchr(config->srcs[i].elts, *ptr) != NULL) {
//                 found = 1;
//                 config->srcs[i].amount++;
//                 break;
//             }
//         }
//         if (!found) {
//             copy_errbuf(errmsg, pwd);
//             erraux[0] = *ptr;
//             return INVALID_PWD_CHAR;
//         }
//
//         ptr++;
//     }
//
//     return 0;
// }

char repeating (const char* str) {
    unsigned char seen_before[128] = {};
    while (*str != '\0') {
        if (seen_before[(unsigned char)*str])
            return *str;
        seen_before[(unsigned char)*str] = 1;
        str++;
    }

    return 0;
}

int unselect_password (mpz_t to, configuration* config, const char* pwd) {
    char c = repeating(pwd);
    if (c != 0) {
        copy_errbuf(errmsg, pwd);
        erraux[0] = c;
        return REPEATING_PWD_CHAR;
    }

    char buf[config->size][MAX_SRC_SIZE];
    char* selections[config->size];
    for (num_t i = 0; i < config->size; i++) { selections[i] = buf[i]; }

    mpz_new(to_q); mpz_new(to_r);
    int err = unmerge_lists(to_q, config, selections, pwd);
    if (err) { mpz_clears(to_q, to_r, NULL); return err; }

    unmulti_choose_ordered(to_r, selections, config->srcs, config->size);

    mpz_new(spr);
    multi_choose_spr(spr, config);
    mpz_mul(to, to_q, spr);
    mpz_add(to, to, to_r);

    mpz_clears(to_q, to_r, spr, NULL);
    return 0;
}

void get_distribution_string (char* to, const configuration* config, num_t* pwd_len) {
    *pwd_len = 0;
    char cur_distr[15];
    char* ptr = to;
    for (num_t i = 0; i < config->size; i++) {
        sprintf(cur_distr, (i == 0) ? "(%d,%d)" : ",(%d,%d)", config->srcs[i].len, config->srcs[i].amount);
        strcpy(ptr, cur_distr);
        ptr += strlen(cur_distr);
        *pwd_len += config->srcs[i].amount;
    }
}
