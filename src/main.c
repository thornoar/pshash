#include <integer/mini-gmp.h>
#include <selection.h>
#include <signal.h>
#include <time.h>
#include <stdbool.h>
#include <cipher.h>
#include <clipboard.h>
#include <config_file.h>
#include <integer/lib.h>
#include <lib.h>
#include <parse_args.h>
#include <error.h>
#include <keys.h>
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

int print_key (const mpz_t k, const mpz_t range) {
    char range_str[NUM_MAX_LEN];
    char k_num_str[NUM_MAX_LEN];
    mpz_get_str(range_str, 10, range);
    mpz_get_str(k_num_str, 10, k);
    if (plain_opt) { check(output(k_num_str)); }
    else {
        char k_mnem_str[MNEM_MAX_LEN];
        show_key_mnemonic(k_mnem_str, k, true);
        sprintf(output_buffer, "\n"
            "            key range : %s\n"
            "    key numeric value : %s\n"
            " mnemonic incantation : %s\n",
        range_str, k_num_str, k_mnem_str);
        check(output(output_buffer));
    }

    return 0;
}

#define check_output(...) \
    do { \
        sprintf(output_buffer, __VA_ARGS__); \
        check(output(output_buffer)); \
    } while (0)

#define check_continue(expr) \
    res = (expr); \
    if (res != 0) { print_error(res, true, true); continue; }

int execute () {
    if (mode == GEN_PASSWORD) {
        char* config_filepath;
        if (!pure_opt && (config_filepath = find_config_file()) != NULL) {
            check(parse_config_file_args(args[0], config_filepath));
        }
        char pwd[MAX_SRC_SIZE];
        check(generate_password(pwd, args[0], args[1], patch, config));
        check(output(pwd));
    } else if (mode == GET_PUBLIC) {
        source cur_srcs[] = {
            { elts_lower, ELTS_LOWER_LEN, 0 },
            { elts_upper, ELTS_UPPER_LEN, 0 },
            { elts_special, ELTS_SPECIAL_LEN, 0 },
            { elts_digits, ELTS_DIGITS_LEN, 0 },
        };
        configuration cur_config[1] = {{ cur_srcs, SRC_COUNT }};
        char pubstr[MAX_PUBSTR_LEN];
        check(retrieve_public_key(pubstr, args[0], args[1], patch, cur_config));
        char sym_distr[MAX_DISTR_SIZE];
        num_t pwd_len;
        get_distribution_string(sym_distr, cur_config, &pwd_len);
        if (plain_opt) { check(output(pubstr)); }
        else check_output("\n"
            " symbol distribution : [%s]\n"
            "          public key : %s\n\n",
            sym_distr, pubstr
        );
    } else if (mode == PRINT_HELP) {
        check_printf("%s", help_msg);
    } else if (mode == PRINT_VERSION) {
        check_output(
            plain_opt ? "%s" : "The pshash hash-based password generator, version %s",
            version_str
        );
    } else if (mode == PRINT_STATS) {
        char range_str[RANGE_MAX_CHARS];
        size_t range_bits;
        size_t pubstr_len;
        compute_stats(range_str, &range_bits, &pubstr_len, config);
        char sym_distr[MAX_DISTR_SIZE];
        num_t pwd_len;
        get_distribution_string(sym_distr, config, &pwd_len);
        if (plain_opt) { check(output(range_str)); }
        else check_output("\n"
            " symbol distribution : [%s]\n"
            "     password length : %u symbols\n\n"
            "           key space : %s > 2^%zu\n"
            "   public key length : at most %zu symbols\n",
            sym_distr, pwd_len, range_str, range_bits, pubstr_len
        );
    } else if (mode == PRINT_CONFIG) {
        char* config_filepath = find_config_file();
        if (config_filepath == NULL) return CONFIG_NOT_FOUND;
        check(print_config_file(config_filepath));
    } else if (mode == ENTER_LOOP) {
        check(valid_secret_key(args[0], config));
        char secret_buf[MAX_ARG_LEN];
        strcpy(secret_buf, args[0]);

        check_fprintf(stderr, "\n"
            " The secret key was pre-supplied.\n"
            " Enter additional arguments to determine the mode of operation.\n\n"
            " Type \":exit\" to leave the loop.\n\n"
            " The secret key can be re-entered by passing the `--loop`\n"
            " option again.\n\n"
        );

        char* input;
        char argv_buf[MAX_TOTAL_ARG_COUNT][MAX_ARG_LEN+1];
        char* argv[MAX_TOTAL_ARG_COUNT];
        int argc;
        int res;
        num_t num_args;

        mode = GEN_PASSWORD;
        save_state();
        linenoiseHistorySetMaxLen(100);

        for (;;) {
        // while ((input = linenoise("pshash> ")) != NULL) {
            input = linenoise("pshash> ");
            if (input == NULL) continue;
            if (*input == '\0') continue;
            if (!strcmp(input, ":exit")) break;
            linenoiseHistoryAdd(input);

            check_continue(parse_argv(input, argv, &argc, argv_buf));

            restore_state();
            check_continue(parse_args(argc, argv, true, &num_args));
            if (mode == ENTER_LOOP) {
                check_continue(valid_secret_key(args[0], config));
                strcpy(secret_buf, args[0]);
                mode = GEN_PASSWORD;
                save_state();
                check_fprintf(stderr, "\n The secret key and arguments were updated.\n\n");
                continue;
            }
            if (supports_secret()) {
                strcpy(args[num_args], secret_buf);
            }

            char* config_filepath;
            if (!pure_opt && (config_filepath = find_config_file()) != NULL) {
                check_continue(parse_config_file_args(args[0], config_filepath));
            }

            check_continue(execute());
            linenoiseFree(input);
        }
    } else if (mode == GEN_KEY) {
        mpz_new(range); key_range(range, config);
        mpz_new(k); check_clear(random_key(k, range), range, k);
        check_clear(print_key(k, range), k, range);
    } else if (mode == GEN_MOD) {
        mpz_new(range); key_range(range, config);
        mpz_new(k); check_clear(read_secret_key(k, args[0], range), range, k);
        check_clear(print_key(k, range), k, range);
    } else if (mode == SELECT) {
        char buf[MAX_SRC_SIZE];
        select_password(buf, args[0], config);
        if (plain_opt) { check(output(buf)); }
        else {
            char sym_distr[MAX_DISTR_SIZE];
            num_t pwd_len;
            get_distribution_string(sym_distr, config, &pwd_len);
            check_output("\n"
                " symbol distribution : [%s]\n"
                "       string length : %u symbols\n"
                "     selected string : %s\n",
                sym_distr, pwd_len, buf
            );
        }
    } else if (mode == UNSELECT) {
        source cur_srcs[] = {
            { elts_lower, ELTS_LOWER_LEN, 0 },
            { elts_upper, ELTS_UPPER_LEN, 0 },
            { elts_special, ELTS_SPECIAL_LEN, 0 },
            { elts_digits, ELTS_DIGITS_LEN, 0 },
        };
        configuration cur_config[1] = {{ cur_srcs, SRC_COUNT }};
        mpz_new(k); check_clear(unmultiselect(k, cur_config, args[0]), k);
        char k_num_str[NUM_MAX_LEN];
        mpz_get_str(k_num_str, 10, k);
        if (plain_opt) { check_clear(output(k_num_str), k); }
        else {
            char k_mnem_str[MNEM_MAX_LEN];
            show_key_mnemonic(k_mnem_str, k, true);
            char sym_distr[MAX_DISTR_SIZE];
            num_t pwd_len;
            get_distribution_string(sym_distr, cur_config, &pwd_len);
            sprintf(output_buffer, "\n"
                "  symbol distribution : [%s]\n"
                "      selected string : %s\n\n"
                "    corresponding key : %s\n"
                " mnemonic incantation : %s\n",
                sym_distr, args[0], k_num_str, k_mnem_str
            );
            check_clear(output(output_buffer), k);
        }
    } else if (mode == PARSE_STRING) {
    } else if (mode == GEN_STRING) {
    } else if (mode == ENCRYPT) {
    } else if (mode == DECRYPT) {
    } else if (mode == ENCRYPT_NUMBER) {
    } else if (mode == DECRYPT_NUMBER) {
    } else if (mode == BLAKE2_HASH) {
    }

    return 0;
}

// void ignore (int _signo) {
//     signal(SIGINT, ignore);
//     return;
// }

int main (int argc, char** argv) {
    signal(SIGINT, SIG_IGN);
    num_t num_args;
    ensure(parse_args(argc, argv, false, &num_args));
    ensure(execute());
}
