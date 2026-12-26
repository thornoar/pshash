#include <stdbool.h>
#include "lib.h"
#include <cipher.h>
#include <error.h>
#include <integer/mini-gmp.h>
#include <keys.h>
#include <selection.h>

int generate_password (
    char* to,
    const char* public_str,
    const char* secret_str,
    unsigned long patch,
    const configuration* config
) {
    mpz_new(range); key_range(range, config);
    mpz_new(p); check_clear_return(read_public_key(p, public_str), range, p);
    mpz_mod(p, p, range);
    mpz_new(k); check_clear_return(read_secret_key(k, secret_str), range, p, k);
    mpz_patch(k, range, patch);
    mpz_new(sel_key); check_clear_return(encrypt_number(sel_key, range, p, k, 0), range, p, k, sel_key);
    choose_and_merge(to, config, sel_key);
    mpz_erase_batch(range, p, k, sel_key, NULL);

    return 0;
}

int retrieve_public_key (
    char* to,
    const char* pwd_str,
    const char* secret_str,
    unsigned long patch,
    configuration* config
) {
    mpz_new(sel_key); check_clear_return(unchoose_and_merge(sel_key, config, pwd_str), sel_key);
    mpz_new(range); key_range(range, config);
    mpz_new(k); check_clear_return(read_secret_key(k, secret_str), sel_key, range, k);
    mpz_patch(k, range, patch);
    mpz_new(p); check_clear_return(encrypt_number(p, range, sel_key, k, 1), sel_key, range, k, p);
    show_public_key(to, p);
    mpz_erase_batch(sel_key, range, k, p, NULL);

    return 0;
}

void compute_stats (
    char* range_str,
    size_t* range_bits,
    size_t* pubstr_len,
    const configuration* config
) {
    mpz_new(range); key_range(range, config);
    mpz_get_str(range_str, 10, range);
    *range_bits = mpz_sizeinbase(range, 2) - 1;
    *pubstr_len = mpz_sizeinbase(range, PUBLIC_CHARS_NUM);
    mpz_clear(range);
}

int select_password (
    char* to,
    const char* keystr,
    const configuration* config
) {
    mpz_new(k); check_clear_return(read_secret_key(k, keystr), k);
    choose_and_merge(to, config, k);
    mpz_erase(k);

    return 0;
}
