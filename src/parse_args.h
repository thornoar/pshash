#ifndef _PARSE_ARGS_H
#define _PARSE_ARGS_H

#include "operation_state.h"

// Parse command-line arguments, setting global variables.
// An error code may be returned, in which case the values of
// the above global variables should be considered garbage.
int parse_args (operation_mode* mode, int argc, char** argv);

#endif
