#include <cipher.h>
#include <operation_state.h>
#include <parse_args.h>
#include <error.h>
#include <keys.h>
#include <selection.h>
#include <stdio.h>

int main (int argc, char** argv) {
    // Parsing command-line arguments
    operation_mode mode;
    assert(parse_args(&mode, argc, argv));

    if (mode == GEN_PASSWORD) {
        mpz_new(range); key_range(range, config);
        mpz_new(p); assert(read_public_key(p, args[0], range));
        mpz_new(k); assert(read_secret_key(k, args[1], range));
        mpz_add_ui(k, k, patch);
        mpz_mod(k, k, range);
        mpz_new(k_enc); assert(encrypt_number(k_enc, range, p, k, 0));
        char pwd[MAX_SRC_SIZE];
        select_password(pwd, config, k_enc);
        mpz_clear(range); mpz_clear(p); mpz_clear(k); mpz_clear(k_enc);
        check_printf("%s\n", pwd);
    } else if (mode == PRINT_HELP) {
        check_printf("%s", help_msg);
    } else if (mode == PRINT_VERSION) {
        check_printf(plain_opt ? "%s\n" : "The pshash hash-based password generator, version %s\n", version_str);
    }



    return 0;
}
