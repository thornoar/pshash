#ifndef _ERROR_H
#define _ERROR_H

#include <stdbool.h>
#include <stdio.h>

#define ERROR_MSG_LEN 70
#define ERROR_AUX_LEN 70

typedef enum error_code {
    PRINT_FAILURE = 1,
    FGETS_FAILURE,
    BLAKE2_FAILURE,
    RANDOM_FAILURE,
    INVALID_NUM,
    MNEMO_UNREC,
    MNEMO_UNFIN,
    MNEMO_TOO_BIG,
    PUBLIC_UNREC_CHAR,
    PUBLIC_TOO_BIG,
    PUBLIC_MALFORMED,
    UNREC_LONG_OPT,
    UNREC_SHORT_OPT,
    MISSING_SHORT_OPT,
    MISSING_SHORT_OPT_ARG,
    INVALID_SHORT_OPT,
    UNKNOWN_CONFIG_KEYWORD,
    SPEC_TOO_MANY_NUMBERS,
    SPEC_TOO_FEW_NUMBERS,
    SPEC_PARSE_ERROR,
    SPEC_EMPTY_NUMBER,
    SPEC_NEGATIVE_NUMBER,
    SPEC_NUMBER_OVERFLOW,
    PATCH_PARSE_ERROR,
    PATCH_NEGATIVE_NUMBER,
    PATCH_OVERFLOW,
    POS_ARG_COUNT_OVERFLOW,
    EXTRA_POS_ARG,
    TOO_MANY_ARGS,
    ARG_TOO_LONG,
    TERMINAL_FAILURE,
    READ_FAILURE,
    INVALID_PWD_CHAR,
    REPEATING_PWD_CHAR,
    CONFIG_FILE_OPEN_FAILURE,
    CONFIG_FILE_READ_FAILURE,
    CONFIG_FILE_FORMAT_ERROR,
    CONFIG_FILE_LINE_TOO_LONG,
    CONFIG_FILE_DOUBLE_ASTERISK,
    CONFIG_NOT_FOUND,
    CONFIG_FILE_INVALID_PUBKEY_CHAR,
    CONFIG_FILE_GENERIC_ERROR,
    CLIPBOARD_EXEC_FAILURE,
    CLIPBOARD_LINUX_UNSUPPORTED,
    FORK_FAILURE,
    NESTED_LOOP,
    ENC_KEY_TOO_BIG,
    ENC_FILE_OPEN_ERROR,
    ENC_NONCE_READ_FAILURE,
    ENC_WRITE_FAILURE,
    ENC_READ_FAILURE,
    ENC_CLOSE_FAILURE,
    ENC_AUTH_FAILURE,
    ENC_TAG_MISMATCH,
    ENC_TMP_PATH_ALLOC_FAILURE,
    ENC_TMP_FILE_CREATE_FAILURE,
    ENC_TMP_FILE_RENAME_FAILURE,
} error_code;

// Return PRINT_FAILURE from the calling function if a printf-family call fails.
// #define CHECK_PRINT(expr) do { if ((expr) < 0) { return PRINT_FAILURE; } } while (0)

#define check_clear_return(expr, ...) do { int __res = expr; if (__res != 0) { mpz_erase_batch(__VA_ARGS__, NULL); return __res; } } while (0)
#define check_return(expr) do { int __res = expr; if (__res != 0) { return __res; } } while (0)

#define check_printf(...) if (printf(__VA_ARGS__) < 0) { return PRINT_FAILURE; }
#define check_fprintf(...) if (fprintf(__VA_ARGS__) < 0) { return PRINT_FAILURE; }

extern char errmsg[ERROR_MSG_LEN];
extern char erraux[ERROR_MSG_LEN];
extern char errchar1;
extern char errchar2;

// Copy src into a fixed error buffer (ERROR_MSG_LEN / ERROR_AUX_LEN are equal).
// If src is too long, keep the first ERROR_MSG_LEN-4 bytes and append "...".
void copy_errbuf(char* dst, const char* src);

// Print an error message corresponding to `errcode`.
// Returns PRINT_FAILURE if printing to stderr fails, 0 otherwise.
int print_error (error_code errcode, bool last, bool force_full);

#endif
