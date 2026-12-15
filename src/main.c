#include "selection.h"
#include "keys.h"
#include "error.h"
#include <cipher.h>
#include <time.h>
#include <stdio.h>
#include <stdlib.h>

int main (int argc, char** argv) {
    srand((unsigned int)time(NULL));
    // srand(1);

    const configuration* config = long_config;
    mpz_new(range);
    mpz_new(key);
    mpz_new(msg);
    mpz_new(keyp);
    char pwd[MAX_SRC_SIZE];
    key_range(range, config);

    printf("%p", errmsg);

    errmsg = "hahaha";

    printf("%p", errmsg);

    for (int i = 0; i < 0; i++) {
        print("range", range);

        random_key(key, config);

        print("  key", key);

        random_key(msg, config);

        print("  msg", msg);

        encipher(keyp, range, msg, key);

        print(" key'", keyp);

        // mpz_t key;
        // char key_str[BIGNUM_MAX_CHARS];
        // // printf("key: \n");
        // scanf("%s", key_str);
        // mpz_init_set_str(key, key_str, 10);

        select_password(pwd, long_config, keyp);

        printf("  pwd = %s\n\n", pwd);
    }
}
