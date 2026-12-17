#include <operation_state.h>

const configuration* config = long_config;

char args[MAX_ARG_COUNT][MAX_ARG_LEN+1] = {};

char* config_filepath = NULL;
unsigned long patch = 0;

bool clip_opt = false;
bool show_opt = false;
bool plain_opt = false;
bool repeat_opt = false;
bool pure_opt = false;

const char* help_msg =
"usage: pshash [ --help | --version | --inspect | --loop | --stats ]\n"
"              [ --gen-key | --gen-spell | --gen-num | --gen-mod ]\n"
"              [ --encrypt | --decrypt ]\n"
"              [ --(no-)ask-repeat | --(no-)show | --(no-)plain ]\n"
"              [ --(no-)pure | --(no-)clip ]\n"
"              [ -k|n|f|p ARG ]\n"
"              [ ..ARGS ]\n";

const char* version_str = "1.0.0";
