#ifndef _OPERATION_STATE_H
#define _OPERATION_STATE_H

#include "selection.h"

#define bool unsigned char
#define true 1
#define false 0

// Maximum number of positional arguments; this is not an argv length limit.
#define MAX_ARG_COUNT 3
// Maximum number of argv entries (including argv[0]) for parsed argument lists.
#define MAX_TOTAL_ARG_COUNT 32
#define MAX_ARG_LEN BIGNUM_MAX_BYTES*2

#define STATE_VARS_COUNT 9

typedef enum operation_mode {
    GEN_PASSWORD,
    GET_PUBLIC,
    PRINT_HELP,
    PRINT_VERSION,
    PRINT_STATS,
    PRINT_CONFIG,
    ENTER_LOOP,
    GEN_KEY,
    GEN_SPELL,
    GEN_NUM,
    GEN_MOD,
    PARSE_STRING,
    GEN_STRING,
    ENCRYPT,
    DECRYPT,
    SELECT,
    UNSELECT,
    ENCRYPT_NUMBER,
    DECRYPT_NUMBER,
    BLAKE2_HASH,
} operation_mode;

// State variables

extern char args[MAX_ARG_COUNT][MAX_ARG_LEN+1];
extern num_t num_args;
extern num_t arg_count[20];

extern operation_mode mode;

extern const configuration* config;

extern char* config_filepath;
extern unsigned long patch;

extern bool clip_opt;
extern bool show_opt;
extern bool plain_opt;
extern bool repeat_opt;
extern bool pure_opt;

extern bool modified[STATE_VARS_COUNT];

// Constants

extern const char* help_msg;
extern const char* version_str;

extern const char* default_config_files[6];

#endif
