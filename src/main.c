#include <cipher.h>
#include <clipboard.h>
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
#include <linenoise/lib.h>

int output (char* str) {
    if (clip_opt) {
        return set_clipboard(str);
    } else {
        check_printf("%s\n", str);
    }
    return 0;
}

#define assert_output(...) \
    do { \
        sprintf(output_buffer, __VA_ARGS__); \
        assert(output(output_buffer)); \
    } while (0)

int main (int argc, char** argv) {
    assert(parse_args(argc, argv, true));

    if (mode == GEN_PASSWORD) {
        char* config_filepath;
        if (!pure_opt && (config_filepath = find_config_file()) != NULL) {
            assert(parse_config_file_args(args[0], config_filepath));
        }
        char pwd[MAX_SRC_SIZE];
        assert(generate_password(pwd, args[0], args[1], patch, config));
        assert(output(pwd));
    } else if (mode == GET_PUBLIC) {
        source cur_srcs[] = {
            { elts_lower, ELTS_LOWER_LEN, 0 },
            { elts_upper, ELTS_UPPER_LEN, 0 },
            { elts_special, ELTS_SPECIAL_LEN, 0 },
            { elts_digits, ELTS_DIGITS_LEN, 0 },
        };
        configuration cur_config[1] = {{ cur_srcs, SRC_COUNT }};
        char pubstr[MAX_PUBSTR_LEN];
        assert(retrieve_public_key(pubstr, args[0], args[1], patch, cur_config));
        char sym_distr[8 * config->size];
        num_t pwd_len;
        get_distribution_string(sym_distr, cur_config, &pwd_len);
        if (plain_opt) { assert(output(pubstr)); }
        else assert_output("\n"
            " symbol distribution : [%s]\n"
            "          public key : %s\n\n",
            sym_distr, pubstr
        );
    } else if (mode == PRINT_HELP) {
        assert_printf("%s", help_msg);
    } else if (mode == PRINT_VERSION) {
        assert_output(
            plain_opt ? "%s" : "The pshash hash-based password generator, version %s",
            version_str
        );
    } else if (mode == PRINT_STATS) {
        char range_str[RANGE_MAX_CHARS];
        size_t range_bits;
        size_t pubstr_len;
        compute_stats(range_str, &range_bits, &pubstr_len, config);
        char sym_distr[8 * config->size];
        num_t pwd_len;
        get_distribution_string(sym_distr, config, &pwd_len);
        if (plain_opt) { assert(output(range_str)); }
        else assert_output("\n"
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
        assert_fprintf(stderr, "\n"
            " Private keys were pre-supplied.\n"
            " Enter the public key and additional arguments to generate passwords.\n"
            " Type \"+exit\" to leave the loop.\n\n"
        );
        // char input_buffer[INPUT_MAX_LEN];
        char* input;
        char argv_buf[MAX_TOTAL_ARG_COUNT][MAX_ARG_LEN+1];
        char* argv[MAX_TOTAL_ARG_COUNT];
        int argc;
        while ((input = linenoise("> ")) != NULL) {
            int res = parse_argv(input, argv, &argc, argv_buf);
            if (res != 0) {
                print_error(res, false, true);
                continue;
            }
        }
        // for (;;) {
        //     assert_fprintf(stderr, "> ");
        //     if (fgets(input_buffer, INPUT_MAX_LEN, stdin) == NULL) {
        //         return 0;
        //     }
        //
        //     size_t len = strlen(input_buffer);
        //     if (len == 0) continue;
        //     if (input_buffer[len - 1] != '\n') {
        //         copy_errbuf(errmsg, input_buffer);
        //         print_error(INPUT_LINE_TOO_LONG, true, true);
        //         continue;
        //     }
        //     input_buffer[len - 1] = '\0';
        //
        //
        // }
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
