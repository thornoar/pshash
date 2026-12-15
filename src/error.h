#ifndef _ERROR_H
#define _ERROR_H

#include <errno.h>

enum ERROR_CODES {
    PRINT_ERROR = 1,
    BLAKE2_ERROR,
    RANDOM_ERROR,
    CUSTOM_ERROR
};

extern char* errmsg;

#endif
