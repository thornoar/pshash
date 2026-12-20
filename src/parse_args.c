#include <parse_args.h>
#include <error.h>
#include <errno.h>
#include <limits.h>
#include <pwd.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <termios.h>
#include <unistd.h>

#ifndef PATH_MAX
#define PATH_MAX 4096
#endif

#define set(i, ovr, var, value) \
    if ((ovr) || !modified[(i)]) { \
        var = (value); \
        modified[(i)] = 1; \
    }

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

// static num_t pos_arg_count (operation_mode mode) {
//     switch (mode) {
//         case PRINT_HELP:
//         case PRINT_VERSION:
//         case PRINT_STATS:
//         case PRINT_CONFIG:
//         case GEN_KEY:
//             return 0;
//         case ENTER_LOOP:
//         case GEN_SPELL:
//         case GEN_NUM:
//         case GEN_MOD:
//         case SELECT:
//         case UNSELECT:
//         case BLAKE2_HASH:
//         case PARSE_STRING:
//         case GEN_STRING:
//             return 1;
//         case GEN_PASSWORD:
//         case ENCRYPT_NUMBER:
//         case DECRYPT_NUMBER:
//         case GET_PUBLIC:
//             return 2;
//         case ENCRYPT:
//         case DECRYPT:
//             return 3;
//     }
//
//     return 0;
// }

static int read_string (char* to, bool show) {
    num_t cc = 0;
    const int del = 127;
    const int esc = 27;

    for (;;) {
        if (cc >= MAX_ARG_LEN) {
            copy_errbuf(errmsg, to);
            return ARG_TOO_LONG;
        }
        if (!plain_opt && interactive && !show) {
            check_fprintf(stderr, "[%03d]", cc);
        }
        int cur = getchar();

        while ((cc == 0 && cur == del) || cur == esc) cur = getchar();

        if (cur == EOF) {
            if (ferror(stdin)) { return READ_FAILURE; }
            break;
        }

        if (!plain_opt && interactive && !show) {
            check_fprintf(stderr, "\b\b\b\b\b");
        }
        if (cur == del) {
            if (cc > 0) {
                if (show && interactive) {
                    check_fprintf(stderr, "\b \b");
                }
                cc--;
            }
            continue;
        }
        if (cur == '\n' || cur == '\r') break;

        if (show && interactive) {
            check_fprintf(stderr, "%c", cur);
        }
        to[cc++] = (char)cur;
    }

    to[cc] = '\0';
    if (interactive) {
        check_fprintf(stderr, "\n");
    }
    return 0;
}

int read_arg (char* to, num_t argidx, operation_mode mode) {
    bool secret = false;
    bool display = !plain_opt && interactive;

    switch (mode) {
        case ENTER_LOOP:
            if (argidx == 0) secret = true;
            break;
        case GEN_PASSWORD:
        case GET_PUBLIC:
        case ENCRYPT_NUMBER:
        case DECRYPT_NUMBER:
            if (argidx == 1) secret = true;
            break;
        case ENCRYPT:
        case DECRYPT:
            if (argidx == 2) secret = true;
            break;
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
    if (display) switch (mode) {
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
    if (display) {
        repeat_prompt += 26 - strlen(prompt);
    }

    int res;
    bool cur_show = show_opt || (!secret);
    if (repeat_opt) {
        char buf[MAX_ARG_LEN+1];
        for (;;) {
            if (display) {
                check_fprintf(stderr, "%s", prompt);
            }
            if ((res = read_string(to, cur_show)) != 0) { return res; }
            if (display) {
                check_fprintf(stderr, "%s", repeat_prompt);
            }
            if ((res = read_string(buf, cur_show)) != 0) { return res; }
            if (!strcmp(to, buf)) break;
            if (display) {
                check_fprintf(stderr, "Inputs do not match. Try again.\n");
            }
        }
    } else {
        if (display) {
            check_fprintf(stderr, "%s", prompt);
        }
        if ((res = read_string(to, cur_show)) != 0) { return res; }
    }
    return 0;
}

static int parse_args_internal (int argc, char** argv, bool ovr, bool read_pos_args) {
    for (num_t i = 1; i < argc; i++) {
        char* cur_arg = argv[i];
        if (*cur_arg == '-') {
            cur_arg++;
            if (*cur_arg == '-') {
                cur_arg++;
                if (!strcmp(cur_arg, "help")) { set(0, ovr, mode, PRINT_HELP); continue; }
                if (!strcmp(cur_arg, "version")) { set(0, ovr, mode, PRINT_VERSION); continue; }
                if (!strcmp(cur_arg, "stats")) { set(0, ovr, mode, PRINT_STATS); continue; }
                if (!strcmp(cur_arg, "inspect")) { set(0, ovr, mode, PRINT_CONFIG); continue; }
                if (!strcmp(cur_arg, "gen-key")) { set(0, ovr, mode, GEN_KEY); continue; }

                if (!strcmp(cur_arg, "loop")) { set(0, ovr, mode, ENTER_LOOP); continue; }
                if (!strcmp(cur_arg, "gen-spell")) { set(0, ovr, mode, GEN_SPELL); continue; }
                if (!strcmp(cur_arg, "gen-num")) { set(0, ovr, mode, GEN_NUM); continue; }
                if (!strcmp(cur_arg, "gen-mod")) { set(0, ovr, mode, GEN_MOD); continue; }
                if (!strcmp(cur_arg, "select")) { set(0, ovr, mode, SELECT); continue; }
                if (!strcmp(cur_arg, "unselect")) { set(0, ovr, mode, UNSELECT); continue; }
                if (!strcmp(cur_arg, "blake2")) { set(0, ovr, mode, BLAKE2_HASH); continue; }
                if (!strcmp(cur_arg, "parse-string")) { set(0, ovr, mode, PARSE_STRING); continue; }
                if (!strcmp(cur_arg, "gen-string")) { set(0, ovr, mode, GEN_STRING); continue; }

                if (!strcmp(cur_arg, "gen-password")) { set(0, ovr, mode, GEN_PASSWORD); continue; }
                if (!strcmp(cur_arg, "enc-num")) { set(0, ovr, mode, ENCRYPT_NUMBER); continue; }
                if (!strcmp(cur_arg, "dec-num")) { set(0, ovr, mode, DECRYPT_NUMBER); continue; }
                if (!strcmp(cur_arg, "get-public")) { set(0, ovr, mode, GET_PUBLIC); continue; }

                if (!strcmp(cur_arg, "encrypt")) { set(0, ovr, mode, ENCRYPT); continue; }
                if (!strcmp(cur_arg, "decrypt")) { set(0, ovr, mode, DECRYPT); continue; }
                bool new_opt_val = true;
                if (strlen(cur_arg) >= 3 && *cur_arg == 'n' && *(cur_arg+1) == 'o' && *(cur_arg+2) == '-') {
                    cur_arg += 3;
                    new_opt_val = false;
                }
                if (!strcmp(cur_arg, "clip")) { set(1, ovr, clip_opt, new_opt_val); continue; }
                if (!strcmp(cur_arg, "ask-repeat")) { set(2, ovr, repeat_opt, new_opt_val); continue; }
                if (!strcmp(cur_arg, "show")) { set(3, ovr, show_opt, new_opt_val); continue; }
                if (!strcmp(cur_arg, "plain")) { set(4, ovr, plain_opt, new_opt_val); continue; }
                if (!strcmp(cur_arg, "pure")) { set(5, ovr, pure_opt, new_opt_val); continue; }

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
                if (!strcmp(opt_arg, "max")) { set(6, ovr, config, max_config); continue; }
                if (!strcmp(opt_arg, "long")) { set(6, ovr, config, long_config); continue; }
                if (!strcmp(opt_arg, "medium")) { set(6, ovr, config, medium_config); continue; }
                if (!strcmp(opt_arg, "short")) { set(6, ovr, config, short_config); continue; }
                if (!strcmp(opt_arg, "anlong")) { set(6, ovr, config, anlong_config); continue; }
                if (!strcmp(opt_arg, "anshort")) { set(6, ovr, config, anshort_config); continue; }
                if (!strcmp(opt_arg, "longpin")) { set(6, ovr, config, longpin_config); continue; }
                if (!strcmp(opt_arg, "mediumpin")) { set(6, ovr, config, mediumpin_config); continue; }
                if (!strcmp(opt_arg, "pin")) { set(6, ovr, config, pin_config); continue; }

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

                set(6, ovr, config, custom_config);
                continue;
            }

            if (*cur_arg == 'f') {
                set(7, ovr, config_filepath, opt_arg);
                continue;
            }

            if (*cur_arg == 'p') {
                char* first_invalid;
                errno = 0;
                long tmp = strtol(opt_arg, &first_invalid, 10);
                int err_code = 0;
                if (*first_invalid != '\0') { err_code = PATCH_PARSE_ERROR; }
                else if (tmp < 0) { err_code = PATCH_NEGATIVE_NUMBER; }
                else if (tmp == LONG_MAX && errno == ERANGE) { err_code = PATCH_OVERFLOW; }
                if (err_code > 0) {
                    copy_errbuf(errmsg, opt_arg);
                    return err_code;
                }

                set(8, ovr, patch, (unsigned long)tmp);
                continue;
            }

            erraux[0] = *cur_arg;
            return UNREC_SHORT_OPT;
        }

        if (read_pos_args) {
            if (num_args >= MAX_ARG_COUNT) {
                copy_errbuf(errmsg, cur_arg);
                return POS_ARG_COUNT_OVERFLOW;
            }

            size_t arg_len = strlen(cur_arg);
            if (arg_len > MAX_ARG_LEN) {
                copy_errbuf(errmsg, cur_arg);
                return ARG_TOO_LONG;
            }
            strcpy(args[num_args], cur_arg);
            args[num_args][arg_len] = '\0';
            num_args++;
        }
    }

    if (read_pos_args) {
        num_t cur_arg_count = arg_count[mode];
        if (num_args > cur_arg_count) {
            copy_errbuf(errmsg, args[cur_arg_count]);
            erraux[0] = (char)(mode);
            erraux[1] = (char)cur_arg_count;
            return EXTRA_POS_ARG;
        }

        while (num_args < cur_arg_count) {
            int res = read_arg(args[num_args], num_args, mode);
            if (res != 0) { return res; }
            num_args++;
        }
    }

    return 0;
}

int parse_args (int argc, char** argv, bool ovr) {
    struct termios old_ts;
    bool term_modified = false;

    interactive = isatty(STDIN_FILENO) ? true : false;
    if (interactive && tcgetattr(STDIN_FILENO, &old_ts) != 0) {
        return TERMINAL_FAILURE;
    }
    if (interactive) {
        struct termios temp_ts = old_ts;
        temp_ts.c_lflag &= (~ICANON & ~ECHO);
        if (tcsetattr(STDIN_FILENO, TCSANOW, &temp_ts) != 0) {
            return TERMINAL_FAILURE;
        }
        term_modified = true;
    }

    int res = parse_args_internal(argc, argv, ovr, true);

    if (term_modified && tcsetattr(STDIN_FILENO, TCSANOW, &old_ts) != 0) {
        if (res != 0) print_error(res);
        res = TERMINAL_FAILURE;
    }

    return res;
}

static bool is_space (char c) {
    return c == ' ' || c == '\t' || c == '\r' || c == '\n';
}

// Skip leading/trailing ASCII whitespace in-place. Returns the trimmed string.
static char* trim (char* str) {
    while (is_space(*str)) { str++; }
    char* end = str + strlen(str);
    while (end > str && is_space(end[-1])) {
        end--;
    }
    *end = '\0';
    return str;
}

// Parse the public-key list on the left of the colon. Returns 1 if `pubstr`
// is listed (or `+all` is listed), 0 otherwise, and a negative value on a
// malformed list.
static int match_pubkeys (char* keys, const char* pubstr) {
    bool match = false;
    char* cur = keys;
    for (;;) {
        char* comma = strchr(cur, ',');
        if (comma) { *comma = '\0'; }
        char* key = trim(cur);
        if (*key == '\0') { return -1; }
        if (!strcmp(key, "+all") || !strcmp(key, pubstr)) { match = true; }
        if (!comma) { break; }
        cur = comma + 1;
    }
    return match ? 1 : 0;
}

// Split the argument text on the right of the colon into an argv-style array.
// Returns 0 on success, or a positive error code on failure. `argv[0]` is a
// dummy program name; the parsed arguments start at `argv[1]`. Tokens are
// stored in caller-owned `buf`.
static int parse_argv (char* text, char** argv, int* argc, char (*buf)[MAX_ARG_LEN+1]) {
    *argc = 1;
    argv[0] = "";
    num_t argidx = 0;
    char* cur = text;
    while (*cur != '\0') {
        while (is_space(*cur)) { cur++; }
        if (*cur == '\0') { break; }
        if (*argc >= MAX_TOTAL_ARG_COUNT) {
            copy_errbuf(errmsg, text);
            return TOO_MANY_ARGS;
        }
        char* start = cur;
        while (*cur != '\0' && !is_space(*cur)) { cur++; }
        if (*cur != '\0') { *cur++ = '\0'; }
        size_t len = strlen(start);
        if (len > MAX_ARG_LEN) {
            copy_errbuf(errmsg, start);
            return ARG_TOO_LONG;
        }
        strcpy(buf[argidx], start);
        argv[*argc] = buf[argidx];
        (*argc)++;
        argidx++;
    }
    return 0;
}

int parse_config_file_args (const char* pubstr, const char* filepath) {
    FILE* file = fopen(filepath, "r");
    if (!file) {
        char* open_err = strerror(errno);
        copy_errbuf(errmsg, filepath);
        copy_errbuf(erraux, open_err);
        return CONFIG_FILE_OPEN_FAILURE;
    }

    char line[MAX_ARG_LEN * MAX_TOTAL_ARG_COUNT + 2];
    // operation_mode mode;
    while (fgets(line, sizeof(line), file) != NULL) {
        size_t len = strlen(line);
        if (len > 0 && line[len-1] == '\n') {
            line[len-1] = '\0';
        } else if (!feof(file)) {
            copy_errbuf(errmsg, filepath);
            fclose(file);
            return CONFIG_FILE_LINE_TOO_LONG;
        }

        char* content = trim(line);
        if (*content == '\0' || *content == '#') { continue; }

        char* colon = strchr(content, ':');
        if (!colon) {
            copy_errbuf(errmsg, content);
            fclose(file);
            return CONFIG_FILE_FORMAT_ERROR;
        }
        *colon = '\0';

        int match = match_pubkeys(content, pubstr);
        if (match < 0) {
            copy_errbuf(errmsg, content);
            fclose(file);
            return CONFIG_FILE_FORMAT_ERROR;
        }
        if (!match) { continue; }

        char argv_buf[MAX_TOTAL_ARG_COUNT][MAX_ARG_LEN+1];
        char* argv[MAX_TOTAL_ARG_COUNT];
        int argc;
        int res = parse_argv(colon + 1, argv, &argc, argv_buf);
        if (res != 0) { fclose(file); return res; }

        res = parse_args_internal(argc, argv, false, false);
        fclose(file);
        return res;
    }

    if (ferror(file)) {
        copy_errbuf(errmsg, filepath);
        fclose(file);
        return CONFIG_FILE_READ_FAILURE;
    }
    fclose(file);
    return 0;
}

static char resolved_config_path[PATH_MAX];

// Expand a leading `~` to the current user's home directory. The result is
// written to `to`; returns false if the path is too long or home is unknown.
static bool resolve_config_path (const char* path, char* to, size_t size) {
    if (path[0] != '~') {
        int written = snprintf(to, size, "%s", path);
        return written >= 0 && (size_t)written < size;
    }

    const char* home = getenv("HOME");
    if (home == NULL || *home == '\0') {
        struct passwd* pw = getpwuid(getuid());
        if (pw != NULL) { home = pw->pw_dir; }
    }
    if (home == NULL || *home == '\0') { return false; }

    const char* rest = path + 1;
    if (*rest == '/') { rest++; }

    int written;
    if (*rest == '\0') {
        written = snprintf(to, size, "%s", home);
    } else {
        size_t home_len = strlen(home);
        const char* sep = (home_len > 0 && home[home_len - 1] == '/') ? "" : "/";
        written = snprintf(to, size, "%s%s%s", home, sep, rest);
    }
    return written >= 0 && (size_t)written < size;
}

char* find_config_file (void) {
    if (config_filepath != NULL) { return config_filepath; }

    for (size_t i = 0; i < sizeof(default_config_files) / sizeof(default_config_files[0]); i++) {
        if (!resolve_config_path(default_config_files[i], resolved_config_path, sizeof(resolved_config_path))) {
            continue;
        }
        struct stat st;
        if (stat(resolved_config_path, &st) == 0 && S_ISREG(st.st_mode)) {
            return resolved_config_path;
        }
    }

    return NULL;
}
