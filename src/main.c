#include <cipher.h>
#include <integer/lib.h>
#include <operation_state.h>
#include <parse_args.h>
#include <error.h>
#include <keys.h>
#include <selection.h>

int main (int argc, char** argv) {
    // Parsing command-line arguments
    operation_mode mode;
    assert(parse_args(&mode, argc, argv));

    if (mode == GEN_PASSWORD) {
        mpz_new(range); key_range(range, config);
        mpz_new(p); assert(read_public_key(p, args[0], range));
        mpz_new(k); assert(read_secret_key(k, args[1], range));
        mpz_patch(k, range, patch);
        mpz_new(k_enc); assert(encrypt_number(k_enc, range, p, k, 0));
        char pwd[MAX_SRC_SIZE];
        select_password(pwd, config, k_enc);
        mpz_clear(range); mpz_clear(p); mpz_clear(k); mpz_clear(k_enc);
        check_printf("%s\n", pwd);
    } else if (mode == GET_PUBLIC) {
        source cur_srcs[] = {
            { elts_lower, 26, 0 },
            { elts_upper, 26, 0 },
            { elts_special, 12, 0 },
            { elts_digits, 10, 0 },
        };
        configuration cur_config[1] = {{ cur_srcs, 4 }};
        mpz_new(k_enc); assert(unselect_password(k_enc, cur_config, args[0]));
        mpz_new(range); key_range(range, cur_config);
        mpz_new(k); assert(read_secret_key(k, args[1], range));
        mpz_patch(k, range, patch);
        mpz_new(p); assert(encrypt_number(p, range, k_enc, k, 1));
        char pubstr[MAX_PUBSTR_LEN];
        show_public_key(pubstr, p);
        check_printf("%s\n", pubstr);
    } else if (mode == PRINT_HELP) {
        check_printf("%s", help_msg);
    } else if (mode == PRINT_VERSION) {
        check_printf(plain_opt ? "%s\n" : "The pshash hash-based password generator, version %s\n", version_str);
    } else if (mode == PRINT_STATS) {
    } else if (mode == PRINT_CONFIG) {
    } else if (mode == ENTER_LOOP) {
    } else if (mode == GEN_KEY) {
    } else if (mode == GEN_SPELL) {
    } else if (mode == GEN_NUM) {
    } else if (mode == GEN_MOD) {
    } else if (mode == PARSE_STRING) {
    } else if (mode == GEN_STRING) {
    } else if (mode == ENCRYPT) {
    } else if (mode == DECRYPT) {
    } else if (mode == SELECT) {
    } else if (mode == UNSELECT) {
    } else if (mode == ENCRYPT_NUMBER) {
    } else if (mode == DECRYPT_NUMBER) {
    } else if (mode == BLAKE2_HASH) {
    }



    return 0;
}
