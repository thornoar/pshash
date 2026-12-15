#ifndef _ERROR_H
#define _ERROR_H

enum ERROR_CODES {
    PRINT_ERROR = 1,
    BLAKE2_ERROR,
    RANDOM_ERROR,
    CUSTOM_ERROR
};

extern char* errmsg;

// print an error message corresponding to `errcode`
void print_error (int errcode);

// print an error message and terminate the process
void halt (int errcode);

#endif
