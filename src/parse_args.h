#ifndef _PARSE_ARGS_H
#define _PARSE_ARGS_H

#include "operation_state.h"

// Parse command-line arguments, setting global variables.
// An error code may be returned, in which case the values of
// the above global variables should be considered garbage.
int parse_args (int argc, char** argv, bool ovr);

// Read a configuration file and apply the arguments of the first line whose
// public-key list contains `pubstr` (or `+all`). An error code is returned on
// malformed lines or file access failures.
int parse_config_file_args (const char* pubstr, const char* filepath);

#endif
