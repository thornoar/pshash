#ifndef _OPERATION_STATE_H
#define _OPERATION_STATE_H

#include "selection.h"

#define bool unsigned char
#define true 1
#define false 0

#define MAX_ARG_COUNT 3
#define MAX_ARG_LEN 128

typedef enum operation_mode {
    GEN_PASSWORD,
    PRINT_HELP,
    PRINT_VERSION,
    PRINT_STATS,
    PRINT_CONFIG,
    ENTER_LOOP,
    GEN_KEY,
    GEN_SPELL,
    GEN_NUM,
    GEN_MOD,
    ENCRYPT,
    DECRYPT,
} operation_mode;

extern const configuration* config;

extern char args[MAX_ARG_COUNT][MAX_ARG_LEN+1];

extern char* config_filepath;

extern char* encryption_path;

extern unsigned long patch;

extern bool clip_opt;
extern bool show_opt;
extern bool plain_opt;
extern bool repeat_opt;
extern bool pure_opt;

#endif
