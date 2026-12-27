#include <operation_state.h>
#include <cipher.h>
#include <keys.h>
#include <stdlib.h>
#include <string.h>
#include <error.h>

char errmsg[ERROR_MSG_LEN] = {};
char erraux[ERROR_AUX_LEN] = {};
char errchar1 = '\0';
char errchar2 = '\0';

bool error_printed = false;

void copy_errbuf(char* dst, const char* src) {
    if (src == NULL) {
        dst[0] = '\0';
        return;
    }

    size_t n = strlen(src);
    if (n < ERROR_MSG_LEN) {
        memcpy(dst, src, n + 1);
    } else {
        memcpy(dst, src, ERROR_MSG_LEN - 4);
        memcpy(dst + ERROR_MSG_LEN - 4, "...", 4);
    }
}

static char* mode_name (operation_mode mode) {
    switch (mode) {
        case PRINT_HELP: return "help";
        case PRINT_VERSION: return "version";
        case PRINT_STATS: return "stat printing";
        case PRINT_CONFIG: return "config printing";
        case GEN_KEY: return "key generation";
        case ENTER_LOOP: return "loop";
        case GEN_MOD: return "secret key reduction";
        case SELECT: return "password selection";
        case UNSELECT: return "selection reversal";
        case BLAKE2_HASH: return "hash generation";
        case PARSE_PUBLIC_STRING: return "public keystring parsing";
        case GEN_PUBLIC_STRING: return "public keystring generation";
        case GEN_PASSWORD: return "password generation";
        case ENCRYPT_NUMBER: return "number encryption";
        case DECRYPT_NUMBER: return "number decryption";
        case GET_PUBLIC: return "public key retrieval";
        case ENCRYPT: return "file encryption";
        case DECRYPT: return "file decryption";
    }

    return "unhandled";
}

int print_error (error_code errcode, bool last, bool force_full) {
    char msgbuf[512];
    char* msg = msgbuf;
    switch (errcode) {
        case PRINT_FAILURE:
            msg = " \e[33m|\e[0m The `printf` funtion returned a non-zero code.";
            break;
        case FGETS_FAILURE:
            msg = " \e[33m|\e[0m The `fgets` funtion returned NULL.";
            break;
        case BLAKE2_FAILURE:
            msg = " \e[33m|\e[0m BLAKE2 hash function returned a non-zero code.";
            break;
        case RANDOM_FAILURE:
            msg = " \e[33m|\e[0m Random byte generation returned a non-zero code.";
            break;
        case MISSING_SHORT_OPT:
            msg = " \e[33m|\e[0m A single dash must be followed by a character.";
            break;
        case TERMINAL_FAILURE:
            msg = " \e[33m|\e[0m Terminal settings could not be applied.";
            break;
        case READ_FAILURE:
            msg = " \e[33m|\e[0m Failed to read from standard input.";
            break;
        case CLIPBOARD_LINUX_UNSUPPORTED:
            msg = " \e[33m|\e[0m Clipboard copying on Linux requires Wayland (`wl-copy`) or X11 (`xclip`).";
            break;
        case FORK_FAILURE:
            msg = " \e[33m|\e[0m Failed to fork the main process.";
            break;
        case CONFIG_NOT_FOUND:
            msg = " \e[33m|\e[0m No configuration file was found. Try passing a path with `-f`.";
            break;
        case NESTED_LOOP:
            msg = " \e[33m|\e[0m Nested loops are not allowed.";
            break;
        case ENC_KEY_TOO_BIG:
            sprintf(msgbuf,
                " \e[33m|\e[0m Secret keys used in encryption must be at most %d bytes.",
            BLOCK_BYTESIZE - 1);
            break;
        case UNREC_LONG_OPT:
            sprintf(msgbuf,
                " \e[33m|\e[0m Unrecognized long option: `--%s`. See `pshash --help`.",
            errmsg);
            break;
        case UNREC_SHORT_OPT:
            sprintf(msgbuf,
                " \e[33m|\e[0m Unrecognized short option: `-%c`. See `pshash --help`.",
            errchar1);
            break;
        case INVALID_SHORT_OPT:
            sprintf(msgbuf,
                " \e[33m|\e[0m Invalid short option: `-%s`. See `pshash --help`.",
            errmsg);
            break;
        case MISSING_SHORT_OPT_ARG:
            sprintf(msgbuf,
                " \e[33m|\e[0m Missing argument for the short option `-%c`.",
            errchar1);
            break;
        case UNKNOWN_CONFIG_KEYWORD:
            sprintf(msgbuf,
                " \e[33m|\e[0m Unrecognized config keyword: `%s`.",
            errmsg);
            break;
        case SPEC_TOO_MANY_NUMBERS:
            sprintf(msgbuf,
                " \e[33m|\e[0m Too many numbers in spec `%s` (expected 4).",
            errmsg);
            break;
        case SPEC_TOO_FEW_NUMBERS:
            sprintf(msgbuf,
                " \e[33m|\e[0m Too few numbers in spec `%s` (expected 4).",
            errmsg);
            break;
        case SPEC_PARSE_ERROR:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not parse number `%s` in spec `%s`.",
            erraux, errmsg);
            break;
        case SPEC_EMPTY_NUMBER:
            sprintf(msgbuf,
                " \e[33m|\e[0m Expected a number in spec `%s`, found an empty string.",
            errmsg);
            break;
        case SPEC_NEGATIVE_NUMBER:
            sprintf(msgbuf,
                " \e[33m|\e[0m Negative number `%s` in spec `%s`.",
            erraux, errmsg);
            break;
        case SPEC_NUMBER_OVERFLOW:
            sprintf(msgbuf,
                " \e[33m|\e[0m Number `%s` in spec `%s` exceeds source length.",
            erraux, errmsg);
            break;
        case PATCH_PARSE_ERROR:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not parse patch value: `%s`.",
            errmsg);
            break;
        case PATCH_NEGATIVE_NUMBER:
            sprintf(msgbuf,
                " \e[33m|\e[0m Patch value must not be negative: found `%s`.",
            errmsg);
            break;
        case PATCH_OVERFLOW:
            sprintf(msgbuf,
                " \e[33m|\e[0m Patch value out of bounds: `%s`.",
            errmsg);
            break;
        case INVALID_NUM:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not parse the following numeric key:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m It is not a valid integer literal.",
            errmsg);
            break;
        case MNEMO_UNREC:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not parse the secret keystring.\n"
                " \e[33m|\e[0m It is not a valid integer literal.\n"
                " \e[33m|\e[0m Unrecognized mnemonic syllable: `%c%c`.",
            errchar1, errchar2);
            break;
        case MNEMO_UNFIN:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not parse the secret keystring.\n"
                " \e[33m|\e[0m It is not a valid integer literal.\n"
                " \e[33m|\e[0m Expected a character after `%c` to complete a mnemonic incantation.",
            errchar1);
            break;
        case MNEMO_TOO_BIG:
            msg =
                " \e[33m|\e[0m Could not parse the secret keystring.\n"
                " \e[33m|\e[0m It is not a valid integer literal.\n"
                " \e[33m|\e[0m As a mnemonic incantation it is too large.";
            break;
        case PUBLIC_UNREC_CHAR:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not parse the following public keystring:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m Unrecognized character: `%c`. Available characters:\n"
                " \e[33m|>\e[0m \"%s\"",
            errmsg, errchar1, public_chars);
            break;
        case PUBLIC_TOO_BIG:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not parse the following public keystring:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m Public keystring is too large.",
            errmsg);
            break;
        case PUBLIC_MALFORMED:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not parse the following public keystring:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m The keystring is not a valid base-32 number.",
            errmsg);
            break;
        case POS_ARG_COUNT_OVERFLOW:
            sprintf(msgbuf,
                " \e[33m|\e[0m Unexpected positional argument: `%s`.\n"
                " \e[33m|\e[0m The maximum number of positional arguments is %d.",
            errmsg, MAX_POS_ARG_COUNT);
            break;
        case CLIPBOARD_EXEC_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not set the system clipboard.\n"
                " \e[33m|\e[0m The `%s` program was not found.",
            errmsg);
            break;
        case EXTRA_POS_ARG:
            sprintf(msgbuf,
                " \e[33m|\e[0m Unexpected positional argument: `%s`.\n"
                " \e[33m|\e[0m The selected mode (%s) requires at most %u arguments.",
            errmsg, mode_name(errchar1), (byte)errchar2);
            break;
        case ARG_TOO_LONG:
            sprintf(msgbuf,
                " \e[33m|\e[0m Argument is too long (max %d chars):\n"
                " \e[33m|>\e[0m `%s`",
            (int)MAX_ARG_LEN, errmsg);
            break;
        case INVALID_PWD_CHAR:
            sprintf(msgbuf,
                " \e[33m|\e[0m Invalid character in the following password string:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m The character `%c` does not belong to any of the\n"
                " \e[33m|\e[0m specified categories of lower-case, upper-case, special\n"
                " \e[33m|\e[0m characters or digits. See `pshash --help`.",
            errmsg, errchar1);
            break;
        case REPEATING_PWD_CHAR:
            sprintf(msgbuf,
                " \e[33m|\e[0m Repeating characters in the following password string:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m The character `%c` is found in the string more than once.",
            errmsg, errchar1);
            break;
        case CONFIG_FILE_OPEN_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not open configuration file:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|>\e[0m %s",
            errmsg, erraux);
            break;
        case ENC_FILE_OPEN_ERROR:
            sprintf(msgbuf,
                " \e[33m|\e[0m Could not open file for encryption/decryption:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|>\e[0m %s",
            errmsg, erraux);
            break;
        case ENC_WRITE_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m While writing bytes to the following file:\n"
                " \e[33m|>\e[0m `%s`",
            errmsg);
            break;
        case ENC_READ_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m While reading bytes from the following file:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|>\e[0m `%s`",
            errmsg, erraux);
            break;
        case ENC_CLOSE_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m Failed to close the following file:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|>\e[0m `%s`",
            errmsg, erraux);
            break;
        case CONFIG_FILE_READ_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m Failed while reading configuration file:\n"
                " \e[33m|>\e[0m `%s`",
            errmsg);
            break;
        case ENC_NONCE_READ_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m Failed to read nonce while decrypting this file:"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m The file must be at least %d bytes long.",
            errmsg, BLOCK_BYTESIZE + MAC_BYTESIZE);
            break;
        case ENC_AUTH_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m Failed to authenticate this file:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m The file is too short or its tag could not be read.",
            errmsg);
            break;
        case ENC_TAG_MISMATCH:
            sprintf(msgbuf,
                " \e[33m|\e[0m Authentication tag mismatch for this file:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m The file is altered, or the secret key is wrong.",
            errmsg);
            break;
        case ENC_TMP_PATH_ALLOC_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m Failed to allocate a temporary filename for this file:\n"
                " \e[33m|>\e[0m `%s`",
            errmsg);
            break;
        case ENC_TMP_FILE_CREATE_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m Failed to create a temporary file for this output:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|>\e[0m %s",
            errmsg, erraux);
            break;
        case ENC_TMP_FILE_RENAME_FAILURE:
            sprintf(msgbuf,
                " \e[33m|\e[0m Failed to move the temporary file into place:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|>\e[0m %s",
            errmsg, erraux);
            break;
        case CONFIG_FILE_FORMAT_ERROR:
            sprintf(msgbuf,
                " \e[33m|\e[0m Malformed configuration file line:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m Expected `PUBLIC_1, PUBLIC_2, ... : ARGS`.\n"
                " \e[33m|\e[0m Found in file `%s`.",
            errmsg, erraux);
            break;
        case CONFIG_FILE_DOUBLE_ASTERISK:
            sprintf(msgbuf,
                " \e[33m|\e[0m Invalid public key in configuration file:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m The `*` wildcard can only occur once in a public key.\n"
                " \e[33m|\e[0m Found in file `%s`.",
            errmsg, erraux);
            break;
        case CONFIG_FILE_INVALID_PUBKEY_CHAR:
            sprintf(msgbuf,
                " \e[33m|\e[0m Invalid public key in configuration file:\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m Unrecognized character: `%c`. Allowed characters:\n"
                " \e[33m|>\e[0m \"%s*\"\n"
                " \e[33m|\e[0m Found in file `%s`.",
            errmsg, errchar1, public_chars, erraux);
            break;
        case TOO_MANY_ARGS:
            sprintf(msgbuf,
                " \e[33m|\e[0m Too many arguments (max %d):\n"
                " \e[33m|>\e[0m `%s`",
            (int)MAX_TOTAL_ARG_COUNT, errmsg);
            break;
        case CONFIG_FILE_LINE_TOO_LONG:
            sprintf(msgbuf,
                " \e[33m|\e[0m Configuration file line is too long (max %d chars):\n"
                " \e[33m|>\e[0m `%s`\n"
                " \e[33m|\e[0m Found in file `%s`.",
            (int)(MAX_ARG_LEN * MAX_TOTAL_ARG_COUNT), errmsg, erraux);
            break;
        case CONFIG_FILE_GENERIC_ERROR:
            sprintf(msgbuf,
                " \e[33m|\e[0m Error occured while reading this configuration file:\n"
                " \e[33m|>\e[0m `%s`",
            errmsg);
            break;
    }

    if (error_printed && !force_full) { check_fprintf(stderr, "%s\n%s", msg, last ? "\n" : ""); }
    else { check_fprintf(stderr, "\n \e[31;1mError:\e[0m\n%s\n%s", msg, last ? "\n" : ""); }
    error_printed = true;
    return 0;
}
