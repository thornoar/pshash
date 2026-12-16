#include "selection.h"
#include "keys.h"
// #include "error.h"
#include <cipher.h>
#include <string.h>
#include <time.h>
#include <stdio.h>
#include <stdlib.h>

int main (int argc, char** argv) {
    srand((unsigned int)time(NULL));
    // srand(1);

    const configuration* config = long_config;
    mpz_new(range);
    mpz_new(key);
    mpz_new(keyn);
    mpz_new(msg);
    mpz_new(msgn);
    mpz_new(keyp);
    mpz_new(msgd);
    char pwd[MAX_SRC_SIZE];
    char m_mnem[MNEM_MAX_LEN];
    char k_mnem[MNEM_MAX_LEN];
    char m_str[PUBSTR_MAX_LEN];
    key_range(range, config);

    for (int i = 0; i < 100; i++) {
        printf("-----------------------------\n");
        print("range", range);

        printf("public keystring length: %zu\n", effective_pubstr_length(range));

        printf("\n");

        random_key(key, range);
        print("  key", key);
        show_key_mnemonic(k_mnem, key);
        printf("k_mne = %s\n", k_mnem);

        read_key_mnemonic(keyn, k_mnem, range);
        print(" keyn", keyn);

        printf("\n");

        random_key(msg, range);
        print("  msg", msg);
        show_public_key(m_str, msg);
        printf(" mstr = %s\n", m_str);
        printf("length: %zu\n", strlen(m_str));
        // show_key_mnemonic(m_mnem, msg);
        // printf("m_mne = %s\n", m_mnem);

        read_public_key(msgn, m_str, range);
        print(" msgn", msgn);

        printf("\n");

        encipher(keyp, range, msg, key, 0);

        print(" key'", keyp);

        encipher(msgd, range, keyp, key, 1);

        print(" msgd", msgd);

        printf("\n");

        select_password(pwd, long_config, keyp);

        printf("  pwd = %s\n\n", pwd);
    }
}
