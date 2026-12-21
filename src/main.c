#include <cipher.h>
#include <config_file.h>
#include <integer/lib.h>
#include <lib.h>
#include <operation_state.h>
#include <parse_args.h>
#include <error.h>
#include <keys.h>
#include <selection.h>
#include <stdio.h>
#include <string.h>

int main (int argc, char** argv) {
    assert(parse_args(argc, argv, true));

    if (mode == GEN_PASSWORD) {
        if (!pure_opt) {
            char* config_filepath = find_config_file();
            if (config_filepath != NULL) {
                assert(parse_config_file_args(args[0], config_filepath));
            }
        }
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
        char range_str[RANGE_MAX_CHARS];
        size_t range_bits;
        size_t pubstr_len;
        compute_stats(range_str, &range_bits, &pubstr_len, config);
        char sym_distr[8 * config->size];
        char cur_distr[15];
        char* ptr = sym_distr;
        num_t pwd_len = 0;
        for (num_t i = 0; i < config->size; i++) {
            sprintf(cur_distr, (i == 0) ? "(%d,%d)" : ",(%d,%d)", config->srcs[i].len, config->srcs[i].amount);
            strcpy(ptr, cur_distr);
            ptr += strlen(cur_distr);
            pwd_len += config->srcs[i].amount;
        }
        check_printf(
            "\n"
            "   symbol distribution : [%s]\n"
            "       password length : %u symbols\n\n"
            "             key space : %s > 2^%zu\n"
            " max public key length : %zu symbols\n\n",
            sym_distr, pwd_len, range_str, range_bits, pubstr_len
        );
    } else if (mode == PRINT_CONFIG) {
        char* config_filepath = find_config_file();
        if (config_filepath == NULL) halt(CONFIG_NOT_FOUND);
        assert(print_config_file(config_filepath));
    } else if (mode == ENTER_LOOP) {
        mpz_new(range); key_range(range, config);
        mpz_new(k); assert(read_secret_key(k, args[0], range));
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
