#ifndef _PARSE_ARGS_H
#define _PARSE_ARGS_H

#include "operation_state.h"

// Parse command-line arguments, setting global variables.
// An error code may be returned, in which case the values of
// the above global variables should be considered garbage.
int parse_args (int argc, char** argv, bool skip_secret, num_t* num_args);

// Read a configuration file and apply the arguments of the first line whose
// public-key list matches `pubstr`. An error code is returned on
// malformed lines or file access failures.
int parse_config_file_args (const char* pubstr, const char* filepath);

// Split the argument text into an argv-style array.
// Returns 0 on success, or a positive error code on failure. `argv[0]` is set
// to the empty string; the parsed arguments start at `argv[1]`. Tokens are
// stored in caller-owned `buf`.
int parse_argv (char* text, char** argv, int* argc, char (*buf)[MAX_ARG_LEN+1]);

#endif
