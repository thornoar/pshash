#include "lib.h"
#include <cipher.h>
#include <error.h>
#include <keys.h>

int generate_password (
    char* to,
    const char* public_str,
    const char* secret_str,
    unsigned long patch,
    const configuration* config
) {
    mpz_new(range); key_range(range, config);
    mpz_new(p); check(read_public_key(p, public_str, range), range, p);
    mpz_new(k); check(read_secret_key(k, secret_str, range), range, p, k);
    mpz_patch(k, range, patch);
    mpz_new(k_enc); check(encrypt_number(k_enc, range, p, k, 0), range, p, k, k_enc);
    select_password(to, config, k_enc);
    mpz_clear(range); mpz_clear(p); mpz_clear(k); mpz_clear(k_enc);
    return 0;
}

int retrieve_public_key (
    char* to,
    const char* pwd_str,
    const char* secret_str,
    unsigned long patch
) {
    source cur_srcs[] = {
        { elts_lower, 26, 0 },
        { elts_upper, 26, 0 },
        { elts_special, 12, 0 },
        { elts_digits, 10, 0 },
    };
    configuration cur_config[1] = {{ cur_srcs, 4 }};
    mpz_new(k_enc); check(unselect_password(k_enc, cur_config, pwd_str), k_enc);
    mpz_new(range); key_range(range, cur_config);
    mpz_new(k); check(read_secret_key(k, secret_str, range), k_enc, range, k);
    mpz_patch(k, range, patch);
    mpz_new(p); check(encrypt_number(p, range, k_enc, k, 1), k_enc, range, k, p);
    show_public_key(to, p);
    mpz_clears(k_enc, range, k, p);

    return 0;
}
