#ifndef _OPERATION_STATE_H
#define _OPERATION_STATE_H

#include "selection.h"

#define bool unsigned char
#define true 1
#define false 0

#define MAX_ARG_COUNT 3
#define MAX_ARG_LEN BIGNUM_MAX_BYTES*2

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

extern const configuration* config;

extern char args[MAX_ARG_COUNT][MAX_ARG_LEN+1];

extern char* config_filepath;

extern unsigned long patch;

extern bool clip_opt;
extern bool show_opt;
extern bool plain_opt;
extern bool repeat_opt;
extern bool pure_opt;

// Constants

extern const char* help_msg;
extern const char* version_str;

#endif
