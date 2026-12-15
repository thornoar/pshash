#include "error.h"
#include <stdio.h>
#include <stdlib.h>

char* errmsg = NULL;

void print_error (int errcode) {
    char* msg = errmsg;
    switch (errcode) {
        case PRINT_ERROR:
            msg = "`printf` returned a non-zero code";
            break;
        case BLAKE2_ERROR:
            msg = "BLAKE2 hash function returned a non-zero code";
            break;
        case RANDOM_ERROR:
            msg = "random byte generation returned a non-zero code";
            break;
    }

    if (msg != NULL) {
        printf("ERROR: %s\n", msg);
    }
    exit(errcode);
}

void halt (int errcode) {
    print_error(errcode);
    exit(errcode);
}
