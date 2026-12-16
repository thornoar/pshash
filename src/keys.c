#include "keys.h"
#include "error.h"
#include "randombytes/lib.h"
#include <stdlib.h>
#include <string.h>

char syllables[2 * 256 + 1] =
    "lyretilileteraderilacanasetamaveinnerodisimilocenitounmetymocoge"
	"pesapaponorygatuhecihosovifivabibecupihadabadosubohikegiluenexan"
	"muimgofewafapuhyalfoacvodubuascyadrukaargydynykifuwijunusyabhuau"
	"guwopyobxiatbyzekyesmyapjaemfyupaforiramjowezaefzixaopkoeliloczo"
	"ofeuosjexeaeagzyeaxoerisedvyeconiouretjixyigaiyovuxuyakuomulzuyu"
	"olouumogotoawyegeiepoxutyeoeawidowoooiusokquaheoqaiteeifqiaxicod"
	"ugakazebiaizozukaaaveheyibipuzwuypudyiayeziqucybiiivixohuhydyryt"
	"bkcfchclcmcsctfrgrhfjrksmgmsmtpdplpmprptrdsqsttbdbkwbrcbcdcrdrfm";

int read_key_mnemonic (mpz_t to, const char* mnemonic, const mpz_t range) {
    byte buf[BIGNUM_MAX_BYTES];
    const char* m_ptr = mnemonic;
    byte* b_ptr = buf;
    num_t size = 0;
    num_t lim = 2 * 256 - 1;
    for (;;) {
        if (*m_ptr == '\0') break;
        if (*(m_ptr + 1) == '\0') {
            errmsg[0] = *m_ptr;
            return MNEMO_UNFIN_ERROR;
        }
        if (size >= BIGNUM_MAX_BYTES) {
            memcpy(errmsg, mnemonic, 16);
            errmsg[16] = '\0';
            return MNEMO_TOO_BIG_ERROR;
        }

        byte found = 0;
        for (num_t i = 0; i < lim; i += 2) {
            if (*m_ptr == syllables[i] && *(m_ptr+1) == syllables[i+1]) {
                *b_ptr = (byte)(i >> 1);
                found = 1;
            }
        }
        if (found) {
            m_ptr += 2;
            b_ptr++;
            size++;
        } else {
            errmsg[0] = *m_ptr;
            errmsg[1] = *(m_ptr+1);
            return MNEMO_UNREC_ERROR;
        }
    }

    mpz_new(num);
    mpz_import(num, size, -1, 1, 0, 0, buf);
    mpz_mod(to, num, range);

    return 0;
}

void show_key_mnemonic (char* to, const mpz_t key) {
    byte buf[KEY_MAX_BYTES];
    size_t size;
    mpz_export(buf, &size, -1, 1, 0, 0, key);
    char* to_ptr = to;
    for (num_t i = 0; i < size; i++) {
        num_t ind = 2 * (num_t)buf[i];
        *(to_ptr++) = syllables[ind];
        *(to_ptr++) = syllables[ind+1];
        if (i % 3 == 2 && i < size-1) {
            *(to_ptr++) = ' ';
        }
    }
    *to_ptr = '\0';
}

// produce a random number in range [0, range-1]
static int random_in_range (mpz_t to, const mpz_t range) {
    if (mpz_sgn(range) <= 0) {
        mpz_set_ui(to, 0);
        return 0;
    }

    size_t bits = mpz_sizeinbase(range, 2);
    size_t nbytes = (bits + 7) / 8;
    if (nbytes > KEY_MAX_BYTES) {
        nbytes = KEY_MAX_BYTES;
    }

    unsigned char buf[KEY_MAX_BYTES];
    unsigned char top_mask = (unsigned char)((1U << ((bits - 1) % 8 + 1)) - 1);

    do {
        if (randombytes(buf, nbytes) != 0) { return RANDOM_ERROR; }
        buf[nbytes - 1] &= top_mask;
        mpz_import(to, nbytes, -1, 1, 0, 0, buf);
    } while (mpz_cmp(to, range) >= 0);

    return 0;
}

int random_key (mpz_t to, const configuration* config) {
    mpz_new(range);
    key_range(range, config);
    int res = random_in_range(to, range);
    mpz_clear(range);
    return res;
}
