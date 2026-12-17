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
        mpz_new(keyrange); key_range(keyrange, config);
        mpz_new(public_key); assert(read_public_key(public_key, args[0], keyrange));
        mpz_new(private_key); assert(read_private_key(private_key, args[1], keyrange));
        assert(encrypt_number(private_key, keyrange, public_key, private_key, 0));
        char pwd[MAX_SRC_SIZE];
        select_password(pwd, config, private_key);
        printf("%s\n", pwd);
    } else if (mode == PRINT_HELP) {
        printf("%s", help_msg);
    }

    return 0;
}
