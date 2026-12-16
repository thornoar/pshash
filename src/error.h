#ifndef _ERROR_H
#define _ERROR_H

#define ERROR_MSG_LEN 256

enum ERROR_CODES {
    PRINT_ERROR = 1,
    BLAKE2_ERROR,
    RANDOM_ERROR,
    MNEMO_UNREC_ERROR,
    MNEMO_UNFIN_ERROR,
    MNEMO_TOO_BIG_ERROR,
    NUMERIC_PARSE_ERROR,
    PUBLIC_UNREC_CHAR,
};

// extern char* errmsg;
extern char errmsg[ERROR_MSG_LEN];

// print an error message corresponding to `errcode`
void print_error (int errcode);

// print an error message and terminate the process
void halt (int errcode);

#endif
