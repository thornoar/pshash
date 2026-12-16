#include "error.h"
#include "keys.h"
#include <stdio.h>
#include <stdlib.h>

char errmsg[ERROR_MSG_LEN] = {};
char erraux[ERROR_AUX_LEN] = {};

void print_error (int errcode) {
    char* msg = NULL;
    switch (errcode) {
        case PRINT_FAILURE:
            msg = "`printf` returned a non-zero code";
            break;
        case BLAKE2_FAILURE:
            msg = "BLAKE2 hash function returned a non-zero code";
            break;
        case RANDOM_FAILURE:
            msg = "random byte generation returned a non-zero code";
            break;
        case PRIVATE_NULLPTR:
            msg = "a NULL pointer was passed as a private keystring";
            break;
        case PUBLIC_NULLPTR:
            msg = "a NULL pointer was passed as a public keystring";
            break;
        case MISSING_SHORT_OPT:
            msg = "a single dash must be followed by a character";
            break;
        char msgbuf[512];
        msg = msgbuf;
        case MNEMO_UNREC:
            sprintf(msgbuf,
                "could not parse the following private keystring:\n"
                "> %s\n"
                "| it is not a valid integer literal\n"
                "| unrecognized mnemonic syllable `%c%c`",
            errmsg, erraux[0], erraux[1]);
            break;
        case MNEMO_UNFIN:
            sprintf(msgbuf,
                "could not parse the following private keystring:\n"
                "> %s\n"
                "| it is not a valid integer literal\n"
                "| expected a character after `%c` to complete a mnemonic incantation",
            errmsg, erraux[0]);
            break;
        case MNEMO_TOO_BIG:
            sprintf(msgbuf,
                "could not parse the following private keystring:\n"
                "> %s\n"
                "| it is not a valid integer literal\n"
                "| as a mnemonic incantation it is too large",
            errmsg);
            break;
        case PUBLIC_UNREC_CHAR:
            sprintf(msgbuf,
                "could not parse the following public keystring:\n"
                "> %s\n"
                "| unrecognized character: %c. available characters:\n"
                "> %s",
            errmsg, erraux[0], public_chars);
            break;
        case UNREC_LONG_OPT:
            sprintf(msgbuf, "unrecognized long option: `--%s`", errmsg);
            break;
        case UNREC_SHORT_OPT:
            sprintf(msgbuf, "unrecognized short option: `-%c`", erraux[0]);
            break;
        case INVALID_SHORT_OPT:
            sprintf(msgbuf, "invalid short option: `-%s`\n| all short options are single characters", errmsg);
            break;
        case MISSING_SHORT_OPT_ARG:
            sprintf(msgbuf, "missing argument for the short option `-%c`", erraux[0])
        sprintf(msgbuf, "unrecognized error code: %d", errcode);
    }

    printf("Error: %s\n", msg);
}

void halt (int errcode) {
    print_error(errcode);
    exit(errcode);
}
