#ifndef _PARSE_ARGS_H
#define _PARSE_ARGS_H

#include "selection.h"

#define bool unsigned char
#define true 1
#define false 0

#define ARG_COUNT 2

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

extern char* args[ARG_COUNT];

extern char* config_filepath;

extern char* encryption_path;

extern unsigned long patch;

extern bool clip_opt;
extern bool show_opt;
extern bool plain_opt;
extern bool repeat_opt;
extern bool pure_opt;

// parse command-line arguments, setting `mode`
// and potentially setting `cur_config`, `arg1`, and `arg2`.
// an error code may be returned, in which case the values of
// `*mode`, `config`, `arg1`, and `arg2` can be considered garbage.
int parse_args (operation_mode* mode, int argc, char** argv);

#endif
