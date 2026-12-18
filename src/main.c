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
        int print_res = printf("%s\n", pwd) < 0 ? PRINT_FAILURE : 0;
        mpz_clear(range); mpz_clear(p); mpz_clear(k); mpz_clear(k_enc);
        return print_res;
    } else if (mode == PRINT_HELP) {
        if (printf("%s", help_msg) < 0) { return PRINT_FAILURE; }
    }

    // TODO

    return 0;
}
