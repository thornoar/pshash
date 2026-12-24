#include <BLAKE2/blake2.h>
#include <integer/mini-gmp.h>
#include <operation_state.h>
#include <selection.h>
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

int print_secret_key (const mpz_t k, const mpz_t range) {
    char k_num_str[NUM_MAX_LEN];
    mpz_get_str(k_num_str, 10, k);
    if (plain_opt) { check(output(k_num_str)); }
    else {
        char range_str[NUM_MAX_LEN];
        mpz_get_str(range_str, 10, range);
        char k_mnem_str[MNEM_MAX_LEN];
        show_key_mnemonic(k_mnem_str, k, true);
        sprintf(output_buffer, "\n"
            "            key range : %s\n\n"
            " result numeric value : %s\n"
            " mnemonic incantation : %s\n",
        range_str, k_num_str, k_mnem_str);
        check(output(output_buffer));
    }

    return 0;
}

int print_public_key (const mpz_t p, const mpz_t range, bool numeric) {
    char p_str[MNEM_MAX_LEN];
    if (plain_opt) {
        if (numeric) { mpz_get_str(p_str, 10, p); }
        else { show_public_key(p_str, p); }
        check(output(p_str));
    }
    else {
        char range_str[NUM_MAX_LEN];
        char p_num_str[NUM_MAX_LEN];
        mpz_get_str(range_str, 10, range);
        mpz_get_str(p_num_str, 10, p);
        show_public_key(p_str, p);
        sprintf(output_buffer, "\n"
            "             key range : %s\n\n"
            "  result numeric value : %s\n"
            " string representation : %s\n",
        range_str, p_num_str, p_str);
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
        if (plain_opt) { check_printf("%s", usage_msg); }
        else { check_printf("%s%s", usage_msg, help_msg); }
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
        check_clear(print_secret_key(k, range), k, range);
    } else if (mode == GEN_MOD) {
        mpz_new(range); key_range(range, config);
        mpz_new(k); check_clear(read_secret_key(k, args[0], range), range, k);
        check_clear(print_secret_key(k, range), k, range);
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
    } else if (mode == ENCRYPT_NUMBER || mode == DECRYPT_NUMBER) {
        mpz_new(range); key_range(range, config);
        mpz_new(m); check_clear(read_secret_key(m, args[0], range), range, m);
        mpz_new(k); check_clear(read_secret_key(k, args[1], range), range, m, k);
        mpz_new(c); check_clear(encrypt_number(c, range, m, k, (mode == ENCRYPT_NUMBER) ? 0 : 1), range, m, k, c);
        check_clear(print_public_key(c, range, true), range, m, k, c);
    } else if (mode == PARSE_PUBLIC_STRING || mode == GEN_PUBLIC_STRING) {
        mpz_new(range); key_range(range, config);
        mpz_new(p);
        int errcode =
            (mode == PARSE_PUBLIC_STRING)
            ? read_public_key(p, args[0], range)
            : read_numeric_key(p, args[0], range);
        check_clear(errcode, p, range);
        check_clear(print_public_key(p, range, mode == PARSE_PUBLIC_STRING), p, range);
    } else if (mode == ENCRYPT || mode == DECRYPT) {
        mpz_new(range); key_range(range, config);
        mpz_new(k); check_clear(read_secret_key(k, args[2], range), k, range);
        check_clear(encrypt_file(args[1], args[0], k, mode == DECRYPT), k, range);
    } else if (mode == BLAKE2_HASH) {
        byte hash[DIGEST_BYTESIZE];
        check(blake2b(hash, DIGEST_BYTESIZE, args[0], strlen(args[0]), NULL, 0));
        for (num_t i = 0; i < DIGEST_BYTESIZE; i++) {
            sprintf(output_buffer + 2*i, "%02x", hash[i]);
        }
        output_buffer[2*DIGEST_BYTESIZE] = '\0';
        check(output(output_buffer));
    }

    return 0;
}

int main (int argc, char** argv) {
    num_t num_args;
    ensure(parse_args(argc, argv, false, &num_args));
    ensure(execute());
}
