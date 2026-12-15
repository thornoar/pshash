#include "selection.h"
#include "keys.h"
#include <time.h>
#include <stdio.h>
#include <stdlib.h>


int main (int argc, char** argv) {
    srand((unsigned int)time(NULL));

    const configuration* config = long_config;
    mpz_new(range);
    key_range(range, config);
    print("range", range);

    // mpz_new(key);
    // random_key(key, config);

    mpz_t key;
    char key_str[BIGNUM_MAX_CHARS];
    // printf("key: \n");
    scanf("%s", key_str);
    mpz_init_set_str(key, key_str, 10);

    print("  key", key);

    char pwd[MAX_SRC_SIZE];
    select_password(pwd, long_config, key);

    printf("pwd: %s\n", pwd);
}
