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
    mpz_new(p); check_clear(read_public_key(p, public_str, range), range, p);
    mpz_new(k); check_clear(read_secret_key(k, secret_str, range), range, p, k);
    mpz_patch(k, range, patch);
    mpz_new(k_enc); check_clear(encrypt_number(k_enc, range, p, k, 0), range, p, k, k_enc);
    multiselect(to, config, k_enc);
    mpz_clears(range, p, k, k_enc, NULL);

    return 0;
}

int retrieve_public_key (
    char* to,
    const char* pwd_str,
    const char* secret_str,
    unsigned long patch,
    configuration* config
) {
    mpz_new(k_enc); check_clear(unmultiselect(k_enc, config, pwd_str), k_enc);
    mpz_new(range); key_range(range, config);
    mpz_new(k); check_clear(read_secret_key(k, secret_str, range), k_enc, range, k);
    mpz_patch(k, range, patch);
    mpz_new(p); check_clear(encrypt_number(p, range, k_enc, k, 1), k_enc, range, k, p);
    show_public_key(to, p);
    mpz_clears(k_enc, range, k, p, NULL);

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
}

int select_password (
    char* to,
    const char* keystr,
    const configuration* config
) {
    mpz_new(range); key_range(range, config);
    mpz_new(k); check_clear(read_secret_key(k, keystr, range), k, range);
    multiselect(to, config, k);
    mpz_clears(k, range, NULL);

    return 0;
}
