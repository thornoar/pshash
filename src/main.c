#include <integer/mini-gmp.h>
#include <stdio.h>
#include "integer/lib.h"


int main (int argc, char** argv) {
    mpz_t key;
    char key_str[BIGNUM_MAX_CHARS];
    printf("key: \n");
    scanf("%s", key_str);
    mpz_init_set_str(key, key_str, 10);

    print("key", key);
}
