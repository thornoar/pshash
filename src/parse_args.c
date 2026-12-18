#include <parse_args.h>
#include <error.h>
#include <errno.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <termios.h>
#include <unistd.h>

static source custom_srcs[] = {
    { elts_lower, 26, 26 },
    { elts_upper, 26, 26 },
    { elts_special, 12, 12 },
    { elts_digits, 10, 10 },
};
static configuration custom_config[1] = {{ custom_srcs, 4 }};

// Set according to whether stdin is a terminal. Non-interactive input skips
// terminal setup and the prompt/echo output meant for a human at a TTY.
static bool interactive = true;

static num_t pos_arg_count (operation_mode mode) {
    switch (mode) {
        case PRINT_HELP:
        case PRINT_VERSION:
        case PRINT_STATS:
        case PRINT_CONFIG:
        case GEN_KEY:
            return 0;
        case ENTER_LOOP:
        case GEN_SPELL:
        case GEN_NUM:
        case GEN_MOD:
        case SELECT:
        case UNSELECT:
        case BLAKE2_HASH:
        case PARSE_STRING:
        case GEN_STRING:
            return 1;
        case GEN_PASSWORD:
        case ENCRYPT_NUMBER:
        case DECRYPT_NUMBER:
        case GET_PUBLIC:
            return 2;
        case ENCRYPT:
        case DECRYPT:
            return 3;
    }

    return 0;
}

static int read_string (char* to, bool show) {
    num_t cc = 0;
    const int del = 127;
    const int esc = 27;

    for (;;) {
        if (cc >= MAX_ARG_LEN) break;
        if (!plain_opt && interactive && !show) {
            if (fprintf(stderr, "[%03d]", cc) < 0) {
                to[cc] = '\0';
                return PRINT_FAILURE;
            }
        }
        int cur = getchar();

        while ((cc == 0 && cur == del) || cur == esc){
            cur = getchar();
        }

        if (!plain_opt && interactive && !show) {
            if (fprintf(stderr, "\b\b\b\b\b") < 0) {
                to[cc] = '\0';
                return PRINT_FAILURE;
            }
        }

        if (cur == EOF) {
            break;
        }
        if (cur == del) {
            if (cc > 0) {
                if (show && interactive) {
                    if (fprintf(stderr, "\b \b") < 0) {
                        to[cc] = '\0';
                        return PRINT_FAILURE;
                    }
                }
                cc--;
            }
            continue;
        }
        if (cur == '\n' || cur == '\r') {
            break;
        }

        if (show && interactive) {
            if (fprintf(stderr, "%c", cur) < 0) {
                to[cc] = '\0';
                return PRINT_FAILURE;
            }
        }
        to[cc++] = (char)cur;
    }

    to[cc] = '\0';
    if (interactive && fprintf(stderr, "\n") < 0) {
        return PRINT_FAILURE;
    }
    return 0;
}

int read_arg (char* to, num_t argidx, operation_mode mode) {
    bool secret = false;

    switch (mode) {
        case ENTER_LOOP:
            if (argidx == 0) secret = true; break;
        case GEN_PASSWORD:
        case GET_PUBLIC:
        case ENCRYPT_NUMBER:
        case DECRYPT_NUMBER:
            if (argidx == 1) secret = true; break;
        case ENCRYPT:
        case DECRYPT:
            if (argidx == 2) secret = true; break;
        case GEN_SPELL:
        case GEN_NUM:
        case GEN_MOD:
        case SELECT:
        case UNSELECT:
        case BLAKE2_HASH:
        case PARSE_STRING:
        case GEN_STRING:
        case PRINT_HELP:
        case PRINT_VERSION:
        case PRINT_STATS:
        case PRINT_CONFIG:
        case GEN_KEY:
            break;
    }

    char* prompt = "";
    if (!plain_opt && interactive) switch (mode) {
        case ENTER_LOOP: prompt = "SECRET KEY: "; break;
        case GEN_SPELL: prompt = "NUMERIC KEY: "; break;
        case GEN_NUM: prompt = "MNEMONIC KEY: "; break;
        case GEN_MOD: prompt = "SECRET KEY: "; break;
        case SELECT: prompt = "KEY: "; break;
        case UNSELECT: prompt = "PASSWORD STRING: "; break;
        case BLAKE2_HASH: prompt = "MESSAGE: "; break;
        case PARSE_STRING: prompt = "PUBLIC KEYSTRING: "; break;
        case GEN_STRING: prompt = "NUMERIC KEY: "; break;
        case GEN_PASSWORD:
            switch (argidx) {
                case 0: prompt = "PUBLIC KEY: "; break;
                case 1: prompt = "SECRET KEY: "; break;
                default: break;
            }
            break;
        case GET_PUBLIC:
            switch (argidx) {
                case 0: prompt = "PASSWORD STRING: "; break;
                case 1: prompt = "SECRET KEY: "; break;
                default: break;
            }
            break;
        case ENCRYPT_NUMBER:
            switch (argidx) {
                case 0: prompt = "NUMBER: "; break;
                case 1: prompt = "SECRET KEY: "; break;
                default: break;
            }
            break;
        case DECRYPT_NUMBER:
            switch (argidx) {
                case 0: prompt = "NUMBER: "; break;
                case 1: prompt = "SECRET KEY: "; break;
                default: break;
            }
            break;
        case ENCRYPT:
        case DECRYPT:
            switch (argidx) {
                case 0: prompt = "INPUT FILE: "; break;
                case 1: prompt = "OUTPUT FILE: "; break;
                case 2: prompt = "SECRET KEY: "; break;
                default: break;
            }
        case PRINT_HELP:
        case PRINT_VERSION:
        case PRINT_STATS:
        case PRINT_CONFIG:
        case GEN_KEY:
            break;
    }


    char* repeat_prompt = "                (repeat): ";
    if (!plain_opt && interactive) {
        repeat_prompt += 26 - strlen(prompt);
    }

    int res;
    bool cur_show = show_opt || (!secret);
    if (repeat_opt) {
        char buf[MAX_ARG_LEN+1];
        for (;;) {
            if (!plain_opt && interactive) {
                if (fprintf(stderr, "%s", prompt) < 0) { return PRINT_FAILURE; }
            }
            if ((res = read_string(to, cur_show)) != 0) { return res; }
            if (!plain_opt && interactive) {
                if (fprintf(stderr, "%s", repeat_prompt) < 0) { return PRINT_FAILURE; }
            }
            if ((res = read_string(buf, cur_show)) != 0) { return res; }
            if (!strcmp(to, buf)) break;
            if (!plain_opt && interactive) {
                if (fprintf(stderr, "Inputs do not match. Try again.\n") < 0) {
                    return PRINT_FAILURE;
                }
            }
        }
    } else {
        if (!plain_opt && interactive) {
            if (fprintf(stderr, "%s", prompt) < 0) { return PRINT_FAILURE; }
        }
        if ((res = read_string(to, cur_show)) != 0) { return res; }
    }
    return 0;
}

static int parse_args_internal (operation_mode* mode, int argc, char** argv) {
    *mode = GEN_PASSWORD;

    num_t argidx = 0;
    for (num_t i = 1; i < argc; i++) {
        char* cur_arg = argv[i];
        if (*cur_arg == '-') {
            cur_arg++;
            if (*cur_arg == '-') {
                cur_arg++;
                if (!strcmp(cur_arg, "help")) { *mode = PRINT_HELP; continue; }
                if (!strcmp(cur_arg, "version")) { *mode = PRINT_VERSION; continue; }
                if (!strcmp(cur_arg, "stats")) { *mode = PRINT_STATS; continue; }
                if (!strcmp(cur_arg, "inspect")) { *mode = PRINT_CONFIG; continue; }
                if (!strcmp(cur_arg, "gen-key")) { *mode = GEN_KEY; continue; }

                if (!strcmp(cur_arg, "loop")) { *mode = ENTER_LOOP; continue; }
                if (!strcmp(cur_arg, "gen-spell")) { *mode = GEN_SPELL; continue; }
                if (!strcmp(cur_arg, "gen-num")) { *mode = GEN_NUM; continue; }
                if (!strcmp(cur_arg, "gen-mod")) { *mode = GEN_MOD; continue; }
                if (!strcmp(cur_arg, "select")) { *mode = SELECT; continue; }
                if (!strcmp(cur_arg, "unselect")) { *mode = UNSELECT; continue; }
                if (!strcmp(cur_arg, "blake2")) { *mode = BLAKE2_HASH; continue; }
                if (!strcmp(cur_arg, "parse-string")) { *mode = PARSE_STRING; continue; }
                if (!strcmp(cur_arg, "gen-string")) { *mode = GEN_STRING; continue; }

                if (!strcmp(cur_arg, "gen-password")) { *mode = GEN_PASSWORD; continue; }
                if (!strcmp(cur_arg, "enc-num")) { *mode = ENCRYPT_NUMBER; continue; }
                if (!strcmp(cur_arg, "dec-num")) { *mode = DECRYPT_NUMBER; continue; }
                if (!strcmp(cur_arg, "get-public")) { *mode = GET_PUBLIC; continue; }

                if (!strcmp(cur_arg, "encrypt")) { *mode = ENCRYPT; continue; }
                if (!strcmp(cur_arg, "decrypt")) { *mode = DECRYPT; continue; }
                bool new_opt_val = true;
                if (strlen(cur_arg) >= 3 && *cur_arg == 'n' && *(cur_arg+1) == 'o' && *(cur_arg+2) == '-') {
                    cur_arg += 3;
                    new_opt_val = false;
                }
                if (!strcmp(cur_arg, "clip")) { clip_opt = new_opt_val; continue; }
                if (!strcmp(cur_arg, "ask-repeat")) { repeat_opt = new_opt_val; continue; }
                if (!strcmp(cur_arg, "show")) { show_opt = new_opt_val; continue; }
                if (!strcmp(cur_arg, "plain")) { plain_opt = new_opt_val; continue; }
                if (!strcmp(cur_arg, "pure")) { pure_opt = new_opt_val; continue; }

                copy_errbuf(errmsg, (new_opt_val == true) ? cur_arg : (cur_arg - 3));
                return UNREC_LONG_OPT;
            }

            size_t len = strlen(cur_arg);
            if (len == 0) { return MISSING_SHORT_OPT; }
            if (len > 1) {
                copy_errbuf(errmsg, cur_arg);
                return INVALID_SHORT_OPT;
            }

            i++;
            if (i == argc) {
                erraux[0] = *cur_arg;
                return MISSING_SHORT_OPT_ARG;
            }
            char* opt_arg = argv[i];

            if (*cur_arg == 'k') {
                if (!strcmp(opt_arg, "max")) { config = max_config; continue; }
                if (!strcmp(opt_arg, "long")) { config = long_config; continue; }
                if (!strcmp(opt_arg, "medium")) { config = medium_config; continue; }
                if (!strcmp(opt_arg, "short")) { config = short_config; continue; }
                if (!strcmp(opt_arg, "anlong")) { config = anlong_config; continue; }
                if (!strcmp(opt_arg, "anshort")) { config = anshort_config; continue; }
                if (!strcmp(opt_arg, "longpin")) { config = longpin_config; continue; }
                if (!strcmp(opt_arg, "mediumpin")) { config = mediumpin_config; continue; }
                if (!strcmp(opt_arg, "pin")) { config = pin_config; continue; }

                copy_errbuf(errmsg, opt_arg);
                return UNKNOWN_CONFIG_KEYWORD;
            }

            if (*cur_arg == 'n') {
                num_t spec[4];
                num_t idx = 0;
                char* start = opt_arg;
                char* finish = start;
                bool end = false;
                for (;;) {
                    if (idx >= 4) {
                        copy_errbuf(errmsg, opt_arg);
                        return SPEC_TOO_MANY_NUMBERS;
                    }
                    while (*finish != ',' && *finish != '\0') finish++;
                    if (start == finish) { copy_errbuf(errmsg, opt_arg); return SPEC_EMPTY_NUMBER; }
                    if (*finish == '\0') end = true;
                    // else *finish = '\0';

                    char* first_invalid = NULL;
                    long tmp = strtol(start, &first_invalid, 10);

                    int err_code = 0;
                    if (*first_invalid != '\0' && *first_invalid != ',') { err_code = SPEC_PARSE_ERROR; }
                    if (tmp < 0) { err_code = SPEC_NEGATIVE_NUMBER; }
                    if (tmp > custom_config->srcs[idx].len) { err_code = SPEC_NUMBER_OVERFLOW; }
                    if (err_code > 0) {
                        copy_errbuf(errmsg, opt_arg);
                        *finish = '\0';
                        copy_errbuf(erraux, start);
                        return err_code;
                    }

                    spec[idx++] = (num_t)tmp;
                    start = finish;
                    if (end) break;
                    else { start++; finish++; }
                }

                if (idx < 4) {
                    copy_errbuf(errmsg, opt_arg);
                    return SPEC_TOO_FEW_NUMBERS;
                }

                for (idx = 0; idx < 4; idx++) {
                    custom_config->srcs[idx].amount = spec[idx];
                }

                config = custom_config;
                continue;
            }

            if (*cur_arg == 'f') {
                config_filepath = opt_arg;
                continue;
            }

            if (*cur_arg == 'p') {
                char* first_invalid;
                long tmp = strtol(opt_arg, &first_invalid, 10);
                int err_code = 0;
                if (*first_invalid != '\0') { err_code = PATCH_PARSE_ERROR; }
                else if (tmp < 0) { err_code = PATCH_NEGATIVE_NUMBER; }
                else if (tmp == LONG_MAX && errno == ERANGE) { err_code = PATCH_OVERFLOW; }
                if (err_code > 0) {
                    copy_errbuf(errmsg, opt_arg);
                    return err_code;
                }

                patch = (unsigned long)tmp;
                continue;
            }

            erraux[0] = *cur_arg;
            return UNREC_SHORT_OPT;
        }

        if (argidx >= MAX_ARG_COUNT) {
            copy_errbuf(errmsg, cur_arg);
            return POS_ARG_COUNT_OVERFLOW;
        }

        size_t arg_len = strlen(cur_arg);
        if (arg_len > MAX_ARG_LEN) {
            copy_errbuf(errmsg, cur_arg);
            return ARG_TOO_LONG;
        }
        strcpy(args[argidx], cur_arg);
        args[argidx][arg_len] = '\0';
        argidx++;
    }

    num_t cur_arg_count = pos_arg_count(*mode);
    if (argidx > cur_arg_count) {
        copy_errbuf(errmsg, args[cur_arg_count]);
        erraux[0] = (char)(*mode);
        erraux[1] = (char)cur_arg_count;
        return EXTRA_POS_ARG;
    }

    while (argidx < cur_arg_count) {
        int res = read_arg(args[argidx], argidx, *mode);
        if (res != 0) { return res; }
        argidx++;
    }

    return 0;
}

int parse_args (operation_mode* mode, int argc, char** argv) {
    struct termios old_ts;
    bool term_modified = false;

    interactive = isatty(STDIN_FILENO) ? true : false;
    if (interactive) {
        if (tcgetattr(STDIN_FILENO, &old_ts) != 0) {
            return TERMINAL_FAILURE;
        }
        struct termios temp_ts = old_ts;
        temp_ts.c_lflag &= (~ICANON & ~ECHO);
        if (tcsetattr(STDIN_FILENO, TCSANOW, &temp_ts) != 0) {
            return TERMINAL_FAILURE;
        }
        term_modified = true;
    }

    int res = parse_args_internal(mode, argc, argv);

    if (term_modified) {
        if (tcsetattr(STDIN_FILENO, TCSANOW, &old_ts) != 0 && res == 0) {
            res = TERMINAL_FAILURE;
        }
    }

    return res;
}
