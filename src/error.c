#include "error.h"
#include "keys.h"
#include <stdio.h>
#include <stdlib.h>

char errmsg[ERROR_MSG_LEN] = {};

void print_error (int errcode) {
    char* msg = NULL;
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
        case PRIVATE_NULLPTR_ERROR:
            msg = "a NULL pointer was passed as a private keystring";
            break;
        case PUBLIC_NULLPTR_ERROR:
            msg = "a NULL pointer was passed as a public keystring";
            break;
        char msgbuf[512];
        msg = msgbuf;
        case MNEMO_UNREC_ERROR:
            sprintf(msgbuf,
                "could not parse the following private key:\n"
                "> %s\n"
                "| it is not a valid integer literal\n"
                "| unrecognized mnemonic syllable `%c%c`",
            errmsg+2, errmsg[0], errmsg[1]);
            break;
        case MNEMO_UNFIN_ERROR:
            sprintf(msgbuf,
                "could not parse the following private key:\n"
                "> %s\n"
                "| it is not a valid integer literal\n"
                "| expected a character after `%c` to complete a mnemonic incantation",
            errmsg+2, errmsg[0]);
            break;
        case MNEMO_TOO_BIG_ERROR:
            sprintf(msgbuf,
                "could not parse the following private key:\n"
                "> %s\n"
                "| it is not a valid integer literal\n"
                "| as a mnemonic incantation it is too large",
            errmsg+2);
            break;
        case PUBLIC_UNREC_CHAR:
            sprintf(msgbuf, "unrecognized character in public key: %c. available characters:\n> %s", errmsg[0], public_chars);
            break;
        sprintf(msgbuf, "unrecognized error code: %d", errcode);
    }

    printf("Error: %s\n", msg);
}

void halt (int errcode) {
    print_error(errcode);
    exit(errcode);
}
