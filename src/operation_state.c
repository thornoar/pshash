#include "operation_state.h"

const configuration* config = long_config;

char args[MAX_ARG_COUNT][MAX_ARG_LEN+1] = {};

char* config_filepath = NULL;
char* encryption_path;
unsigned long patch = 0;

bool clip_opt = false;
bool show_opt = false;
bool plain_opt = false;
bool repeat_opt = false;
bool pure_opt = false;
