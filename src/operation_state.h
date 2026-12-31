#ifndef _OPERATION_STATE_H
#define _OPERATION_STATE_H

#include <stdbool.h>
#include "selection.h"

// Maximum number of positional arguments; this is not an argv length limit.
#define MAX_POS_ARG_COUNT 3
// Maximum number of argv entries (including argv[0]) for parsed argument lists.
#define MAX_TOTAL_ARG_COUNT 32
#define MAX_ARG_LEN 2048
#define OUTPUT_MAX_LEN 4096

#define CONFIG_KEYS_SIZE 4096
#define CONFIG_LINE_SIZE (MAX_ARG_LEN * MAX_TOTAL_ARG_COUNT + CONFIG_KEYS_SIZE)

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
    GEN_MOD,
    PARSE_PUBLIC_STRING,
    GEN_PUBLIC_STRING,
    // ENCRYPT,
    // DECRYPT,
    SELECT,
    UNSELECT,
    ENCRYPT_NUMBER,
    DECRYPT_NUMBER,
    BLAKE2_HASH,
} operation_mode;

// Functions

// Check if the current mode of operation requires a secret key.
bool supports_secret ();

// Save current state
void save_state ();

// Restore from saved state
void restore_state ();

// Wipe sensitive data from the state variables
void cleanup_state ();

// Input/output buffers

extern char args[MAX_POS_ARG_COUNT][MAX_ARG_LEN+1];
// extern num_t num_args;
extern const num_t arg_count[16];

extern char output_buffer[OUTPUT_MAX_LEN];

// State variables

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
extern const char* usage_msg;
extern const char* version_str;

extern const char* default_config_files[6];

#endif
