#include <BLAKE2/blake2-impl.h>
#include <BLAKE2/blake2.h>
#include <integer/mini-gmp.h>
#include <operation_state.h>
#include <selection.h>
#include <stdlib.h>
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
    int res = 0;

    char k_num_str[NUM_MAX_LEN];
    mpz_get_str(k_num_str, 10, k);
    if (plain_opt) { res = output(k_num_str); }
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
        res = output(output_buffer);
        secure_zero_memory(k_mnem_str, sizeof k_mnem_str);
    }

    secure_zero_memory(k_num_str, sizeof k_num_str);
    return res;
}

int print_public_key (const mpz_t p, const mpz_t range, bool numeric) {
    int res = 0;

    char p_str[MNEM_MAX_LEN];
    if (plain_opt) {
        if (numeric) { mpz_get_str(p_str, 10, p); }
        else { show_public_key(p_str, p); }
        res = output(p_str);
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
        res = output(output_buffer);
        secure_zero_memory(p_num_str, sizeof p_num_str);
    }

    secure_zero_memory(p_str, sizeof p_str);
    return res;
}

#define check_output_return(...) \
    do { \
        sprintf(output_buffer, __VA_ARGS__); \
        check_return(output(output_buffer)); \
    } while (0)

#define check_continue(expr) \
    if ((res = (expr)) != 0) { print_error(res, true, true); linenoiseFree(input); continue; }

int dispatch () {
    if (mode == GEN_PASSWORD) {
        char* config_filepath;
        if (!pure_opt && (config_filepath = find_config_file()) != NULL) {
            check_return(parse_config_file_args(args[0], config_filepath));
        }

        int res = 0;
        char pwd[MAX_SRC_SIZE];
        res = generate_password(pwd, args[0], args[1], patch, config);
        if (res == 0) res = output(pwd);

        secure_zero_memory(pwd, sizeof pwd);
        return res;
    } else if (mode == GET_PUBLIC) {
        source cur_srcs[] = {
            { elts_lower, ELTS_LOWER_LEN, 0 },
            { elts_upper, ELTS_UPPER_LEN, 0 },
            { elts_special, ELTS_SPECIAL_LEN, 0 },
            { elts_digits, ELTS_DIGITS_LEN, 0 },
        };
        configuration cur_config[1] = {{ cur_srcs, SRC_COUNT }};
        char pubstr[MAX_PUBSTR_LEN];
        check_return(retrieve_public_key(pubstr, args[0], args[1], patch, cur_config));
        char sym_distr[MAX_DISTR_SIZE];
        num_t pwd_len;
        get_distribution_string(sym_distr, cur_config, &pwd_len);
        if (plain_opt) { check_return(output(pubstr)); }
        else check_output_return("\n"
            " symbol distribution : [%s]\n"
            "          public key : %s\n\n",
            sym_distr, pubstr
        );
    } else if (mode == PRINT_HELP) {
        if (plain_opt) { check_printf("%s", usage_msg); }
        else { check_printf("%s%s", usage_msg, help_msg); }
    } else if (mode == PRINT_VERSION) {
        check_output_return(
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
        if (plain_opt) { check_return(output(range_str)); }
        else check_output_return("\n"
            " symbol distribution : [%s]\n"
            "     password length : %u symbols\n\n"
            "           key space : %s > 2^%zu\n"
            "   public key length : at most %zu symbols\n",
            sym_distr, pwd_len, range_str, range_bits, pubstr_len
        );
    } else if (mode == PRINT_CONFIG) {
        char* config_filepath = find_config_file();
        if (config_filepath == NULL) return CONFIG_NOT_FOUND;
        check_return(print_config_file(config_filepath));
    } else if (mode == ENTER_LOOP) {
        check_return(valid_secret_key(args[0]));

        char secret_buf[MAX_ARG_LEN];
        strcpy(secret_buf, args[0]);

        if (fprintf(stderr, "\n"
            " The secret key was pre-supplied.\n"
            " Enter additional arguments to determine the mode of operation.\n\n"
            " Type \":exit\" to leave the loop.\n\n"
            " The secret key can be re-entered by passing the `--loop`\n"
            " option again.\n\n"
        ) < 0) {
            secure_zero_memory(secret_buf, sizeof secret_buf);
            return PRINT_FAILURE;
        };

        char* input;
        char argv_buf[MAX_TOTAL_ARG_COUNT][MAX_ARG_LEN+1];
        char* argv[MAX_TOTAL_ARG_COUNT];
        int argc;
        num_t num_args;
        int res;

        mode = GEN_PASSWORD;
        save_state();
        linenoiseHistorySetMaxLen(100);

        for (;;) {
            input = linenoise("pshash> ");
            if (input == NULL) continue;
            if (*input == '\0') continue;
            if (!strcmp(input, ":exit")) { linenoiseFree(input); break; }
            linenoiseHistoryAdd(input);

            check_continue(parse_argv(input, argv, &argc, argv_buf));

            cleanup_state();
            restore_state();
            check_continue(parse_args(argc, argv, true, &num_args));
            if (mode == ENTER_LOOP) {
                check_continue(valid_secret_key(args[0]));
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

            check_continue(dispatch());
            linenoiseFree(input);
        }

        secure_zero_memory(secret_buf, sizeof secret_buf);
        secure_zero_memory(argv_buf, sizeof argv_buf);
    } else if (mode == GEN_KEY) {
        mpz_new(range); key_range(range, config);
        mpz_new(k); check_clear_return(random_key(k, range), k, range);
        check_clear_return(print_secret_key(k, range), k, range);
        mpz_erase_batch(range, k, NULL);
    } else if (mode == GEN_MOD) {
        mpz_new(k); check_clear_return(read_secret_key(k, args[0]), k);
        mpz_new(range); key_range(range, config);
        mpz_mod(k, k, range);
        check_clear_return(print_secret_key(k, range), k, range);
        mpz_erase_batch(range, k, NULL);
    } else if (mode == SELECT) {
        int res = 0;
        char buf[MAX_SRC_SIZE];
        check_return(select_password(buf, args[0], config));
        if (plain_opt) { res = output(buf); }
        else {
            char sym_distr[MAX_DISTR_SIZE];
            num_t pwd_len;
            get_distribution_string(sym_distr, config, &pwd_len);
            sprintf(output_buffer, "\n"
                " symbol distribution : [%s]\n"
                "       string length : %u symbols\n"
                "     selected string : %s\n",
                sym_distr, pwd_len, buf
            );
            res = output(output_buffer);
        }
        secure_zero_memory(buf, sizeof buf);
        return res;
    } else if (mode == UNSELECT) {
        int res = 0;
        source cur_srcs[] = {
            { elts_lower, ELTS_LOWER_LEN, 0 },
            { elts_upper, ELTS_UPPER_LEN, 0 },
            { elts_special, ELTS_SPECIAL_LEN, 0 },
            { elts_digits, ELTS_DIGITS_LEN, 0 },
        };
        configuration cur_config[1] = {{ cur_srcs, SRC_COUNT }};
        mpz_new(k); check_clear_return(unchoose_and_merge(k, cur_config, args[0]), k);
        char k_num_str[NUM_MAX_LEN];
        mpz_get_str(k_num_str, 10, k);
        if (plain_opt) { res = output(k_num_str); }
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
            res = output(output_buffer);
            secure_zero_memory(k_mnem_str, sizeof k_mnem_str);
        }
        secure_zero_memory(k_num_str, sizeof k_num_str);
        mpz_erase(k);
        return res;
    } else if (mode == ENCRYPT_NUMBER || mode == DECRYPT_NUMBER) {
        mpz_new(m); check_clear_return(read_secret_key(m, args[0]), m);
        mpz_new(k); check_clear_return(read_secret_key(k, args[1]), m, k);
        mpz_new(range); key_range(range, config);
        mpz_mod(m, m, range); mpz_mod(k, k, range);
        mpz_new(c); check_clear_return(encrypt_number(c, range, m, k, mode == DECRYPT_NUMBER), m, k, range, c);
        check_clear_return(print_public_key(c, range, true), m, k, range, c);
        mpz_erase_batch(m, k, range, c, NULL);
    } else if (mode == PARSE_PUBLIC_STRING || mode == GEN_PUBLIC_STRING) {
        mpz_new(p);
        int res =
            (mode == PARSE_PUBLIC_STRING)
            ? read_public_key(p, args[0])
            : read_numeric_key(p, args[0]);
        if (res != 0) { mpz_erase(p); return res; }
        mpz_new(range); key_range(range, config);
        mpz_mod(p, p, range);
        res = print_public_key(p, range, mode == PARSE_PUBLIC_STRING);
        mpz_erase_batch(p, range, NULL);
        return res;
    } else if (mode == ENCRYPT || mode == DECRYPT) {
        int res = 0;
        mpz_new(k); res = read_secret_key(k, args[2]);
        if (res == 0) res = encrypt_file(args[1], args[0], k, mode == DECRYPT);
        mpz_erase(k);
        return res;
    } else if (mode == BLAKE2_HASH) {
        byte hash[DIGEST_BYTESIZE];
        check_return(blake2b(hash, DIGEST_BYTESIZE, args[0], strlen(args[0]), NULL, 0));
        for (num_t i = 0; i < DIGEST_BYTESIZE; i++) {
            sprintf(output_buffer + 2*i, "%02x", hash[i]);
        }
        output_buffer[2*DIGEST_BYTESIZE] = '\0';
        check_return(output(output_buffer));
    }

    return 0;
}

int main (int argc, char** argv) {
    int res = 0;
    num_t num_args;
    res = parse_args(argc, argv, false, &num_args);
    if (res == 0) res = dispatch();

    if (res != 0) print_error(res, true, false);
    cleanup_state();
    return res;
}
