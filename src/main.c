#include <cipher.h>
#include <integer/lib.h>
#include <lib.h>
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
        char pwd[MAX_SRC_SIZE];
        assert(generate_password(pwd, args[0], args[1], patch, config));
        check_printf("%s\n", pwd);
    } else if (mode == GET_PUBLIC) {
        char pubstr[MAX_PUBSTR_LEN];
        assert(retrieve_public_key(pubstr, args[0], args[1], patch));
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
