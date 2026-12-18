#include <keys.h>
#include <error.h>
#include <randombytes/lib.h>
#include <integer/mini-gmp.h>
#include <stdlib.h>
#include <string.h>

const char syllables[2 * 256 + 1] =
    "lyretilileteraderilacanasetamaveinnerodisimilocenitounmetymocoge"
	"pesapaponorygatuhecihosovifivabibecupihadabadosubohikegiluenexan"
	"muimgofewafapuhyalfoacvodubuascyadrukaargydynykifuwijunusyabhuau"
	"guwopyobxiatbyzekyesmyapjaemfyupaforiramjowezaefzixaopkoeliloczo"
	"ofeuosjexeaeagzyeaxoerisedvyeconiouretjixyigaiyovuxuyakuomulzuyu"
	"olouumogotoawyegeiepoxutyeoeawidowoooiusokquaheoqaiteeifqiaxicod"
	"ugakazebiaizozukaaaveheyibipuzwuypudyiayeziqucybiiivixohuhydyryt"
	"bkcfchclcmcsctfrgrhfjrksmgmsmtpdplpmprptrdsqsttbdbkwbrcbcdcrdrfm";

const char public_chars[32+1] = "\%abcdefghijklmnopqrstuvwxyz.:/@#";
//               base 32 digits: "0123456789abcdefghijklmnopqrstuv";

const char public_to_base32[128] =
{
    0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0, // <- first 32 ASCII codes are not printable
    0,0,0,'v',0,'0',0,0,0,0,0,0,0,0,'r','t',0,0,0,0,0,0,0,0,0,0,'s',0,0,0,0,0,
    'u',0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
    0, // <- position 96, after which we have 'a', 'b', ...
    '1','2','3','4','5','6','7','8','9', // <- first 9 letters map to digits. last position -- 105
    'a','b','c','d','e','f','g','h','i','j','k','l','m','n','o','p','q', // <- next 16 letters map to 'a' through `p`. last position -- 122
    0,0,0,0,0,
};

const char base32_to_public[128] =
{
    0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0, // <- first 32 ASCII codes are not printable
    0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0, // <- position 47
    '%','a','b','c','d','e','f','g','h','i',0,0,0,0,0,0, // <- position 63
    0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
    0, // <- position 96
    'j','k','l','m','n','o','p','q','r','s','t','u','v','w','x','y','z','.',':','/','@','#',
    0,0,0,0,0,0,0,0,0,
};

static int read_secret_key_mnemonic (mpz_t to, const char* mnemonic, const mpz_t range) {
    byte buf[BIGNUM_MAX_BYTES];
    const char* m_ptr = mnemonic;
    byte* b_ptr = buf;
    num_t size = 0;
    num_t lim = 2 * 256 - 1;
    for (;;) {
        if (*m_ptr == '\0') break;
        if (*m_ptr == ' ') {
            m_ptr++;
            continue;
        }
        if (*(m_ptr + 1) == '\0') {
            erraux[0] = *m_ptr;
            return MNEMO_UNFIN;
        }
        if (size >= BIGNUM_MAX_BYTES) {
            return MNEMO_TOO_BIG;
        }

        byte found = 0;
        for (num_t i = 0; i < lim; i += 2) {
            if (*m_ptr == syllables[i] && *(m_ptr+1) == syllables[i+1]) {
                *(b_ptr++) = (byte)(i >> 1);
                size++;
                found = 1;
                break;
            }
        }

        if (found) {
            m_ptr += 2;
        } else {
            erraux[0] = *m_ptr;
            erraux[1] = *(m_ptr+1);
            return MNEMO_UNREC;
        }
    }

    mpz_import(to, size, -1, 1, 0, 0, buf);
    mpz_mod(to, to, range);

    return 0;
}

int read_secret_key (mpz_t to, const char* str, const mpz_t range) {
    int code_num = mpz_set_str(to, str, 10);
    if (code_num == 0) {
        mpz_mod(to, to, range);
        return 0;
    }

    int code_mnem = read_secret_key_mnemonic(to, str, range);
    if (code_mnem == 0) return 0;

    copy_errbuf(errmsg, str);

    return code_mnem;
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

int read_public_key (mpz_t to, const char* str, const mpz_t range) {
    if (*str == '\0') {
        mpz_set_ui(to, 0);
        return 0;
    }

    char buf[BIGNUM_MAX_CHARS+1];
    num_t idx = 0;

    for (;;) {
        if (str[idx] == '\0') {
            buf[idx] = '\0'; break;
        }
        if (idx >= BIGNUM_MAX_CHARS) {
            copy_errbuf(errmsg, str);
            return PUBLIC_TOO_BIG;
        }
        char digit = public_to_base32[(byte)str[idx]];
        if (digit == 0) {
            copy_errbuf(errmsg, str);
            erraux[0] = str[idx];
            return PUBLIC_UNREC_CHAR;
        }
        buf[idx++] = digit;
    }

    if (mpz_set_str(to, buf, 32) != 0) {
        copy_errbuf(errmsg, str);
        return PUBLIC_MALFORMED;
    }
    mpz_mod(to, to, range);

    return 0;

    // byte buf[BIGNUM_MAX_BYTES];
    // byte* buf_ptr = buf;
    // num_t size = 0;
    // const char* str_ptr = str;
    // byte acc = 0;
    // num_t bits = 0;
    //
    // for (;;) {
    //     if (*str_ptr == '\0') break;
    //     byte found = 0;
    //     for (byte i = 0; i < 32; i++) {
    //         if (*str_ptr == public_chars[i]) {
    //             found = 1;
    //             if (bits + 5 >= 8) {
    //                 if (size >= BIGNUM_MAX_BYTES) {
    //                     copy_errbuf(errmsg, str);
    //                     return PUBLIC_TOO_BIG;
    //                 }
    //                 *(buf_ptr++) = acc | (i << bits);
    //                 size++;
    //                 acc = i >> (8 - bits);
    //                 bits = (bits + 5) % 8;
    //             } else {
    //                 acc += (i << bits);
    //                 bits += 5;
    //             }
    //             break;
    //         }
    //     }
    //
    //     if (found) {
    //         str_ptr++;
    //     } else {
    //         copy_errbuf(errmsg, str);
    //         erraux[0] = *str_ptr;
    //         return PUBLIC_UNREC_CHAR;
    //     }
    // }
    //
    // if (bits > 0) {
    //     if (size >= BIGNUM_MAX_BYTES) {
    //         copy_errbuf(errmsg, str);
    //         return PUBLIC_TOO_BIG;
    //     }
    //     *(buf_ptr++) = acc;
    //     size++;
    // }
    //
    // mpz_import(to, size, -1, 1, 0, 0, buf);
    // mpz_mod(to, to, range);
    //
    // return 0;
}

void show_public_key (char* to, const mpz_t key) {
    mpz_get_str(to, 32, key);
    char* ptr = to;
    for (;;) {
        if (*ptr == '\0') break;
        *ptr = base32_to_public[(byte)*ptr];
        ptr++;
    }

    // byte buf[KEY_MAX_BYTES];
    // size_t size;
    // mpz_export(buf, &size, -1, 1, 0, 0, key);
    // char* to_ptr = to;
    // unsigned int acc = 0;
    // num_t bits = 0;
    // for (size_t i = 0; i < size; i++) {
    //     acc |= (unsigned int)buf[i] << bits;
    //     bits += 8;
    //     while (bits >= 5) {
    //         *(to_ptr++) = public_chars[acc & 0x1f];
    //         acc >>= 5;
    //         bits -= 5;
    //     }
    // }
    // if (bits > 0) {
    //     *(to_ptr++) = public_chars[acc & 0x1f];
    // }
    // *to_ptr = '\0';
}

size_t effective_pubstr_length (const mpz_t range) {
    size_t bits = mpz_sizeinbase(range, 2);
    return bits/5;
}

// produce a random key in range [0, range-1]
int random_key (mpz_t to, const mpz_t range) {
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
        if (randombytes(buf, nbytes) != 0) { return RANDOM_FAILURE; }
        buf[nbytes - 1] &= top_mask;
        mpz_import(to, nbytes, -1, 1, 0, 0, buf);
    } while (mpz_cmp(to, range) >= 0);

    return 0;
}
