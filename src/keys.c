#include "keys.h"
#include "error.h"
#include "randombytes/lib.h"
#include <stdlib.h>

char syllables[][2] = {
    "ly", "re", "ti", "li", "le", "te", "ra", "de", "ri", "la", "ca",
    "na", "se", "ta", "ma", "ve", "in", "ne", "ro", "di", "si", "mi",
    "lo", "ce", "ni", "to", "un", "me", "ty", "mo", "co", "ge", "pe",
    "sa", "pa", "po", "no", "ry", "ga", "tu", "he", "ci", "ho", "so",
    "vi", "fi", "va", "bi", "be", "cu", "pi", "ha", "da", "ba", "do",
    "su", "bo", "hi", "ke", "gi", "lu", "en", "ex", "an", "mu", "im",
    "go", "fe", "wa", "fa", "pu", "hy", "al", "fo", "ac", "vo", "du",
    "bu", "as", "cy", "ad", "ru", "ka", "ar", "gy", "dy", "ny", "ki",
    "fu", "wi", "ju", "nu", "sy", "ab", "hu", "au", "gu", "wo", "py",
    "ob", "xi", "at", "by", "ze", "ky", "es", "my", "ap", "ja", "em",
    "fy", "up", "af", "or", "ir", "am", "jo", "we", "za", "ef", "zi",
    "xa", "op", "ko", "el", "il", "oc", "zo", "of", "eu", "os", "je",
    "xe", "ae", "ag", "zy", "ea", "xo", "er", "is", "ed", "vy", "ec",
    "on", "io", "ur", "et", "ji", "xy", "ig", "ai", "yo", "vu", "xu",
    "ya", "ku", "om", "ul", "zu", "yu", "ol", "ou", "um", "og", "ot",
    "oa", "wy", "eg", "ei", "ep", "ox", "ut", "ye", "oe", "aw", "id",
    "ow", "oo", "oi", "us", "ok", "qu", "ah", "eo", "qa", "it", "ee",
    "if", "qi", "ax", "ic", "od", "ug", "ak", "az", "eb", "ia", "iz",
    "oz", "uk", "aa", "av", "eh", "ey", "ib", "ip", "uz", "wu", "yp",
    "ud", "yi", "ay", "ez", "iq", "uc", "yb", "ii", "iv", "ix", "oh",
    "uh", "yd", "yr", "yt", "bk", "cf", "ch", "cl", "cm", "cs", "ct",
    "fr", "gr", "hf", "jr", "ks", "mg", "ms", "mt", "pd", "pl", "pm",
    "pr", "pt", "rd", "sq", "st", "tb", "db", "kw", "br", "cb", "cd",
    "cr", "dr", "fm",
};

// produce a random number in range [0, range-1]
static int random_in_range (mpz_t to, const mpz_t range) {
    if (mpz_sgn(range) <= 0) {
        mpz_set_ui(to, 0);
        return 0;
    }

    size_t bits = mpz_sizeinbase(range, 2);
    size_t nbytes = (bits + 7) / 8;
    if (nbytes > BIGNUM_MAX_BYTES) {
        nbytes = BIGNUM_MAX_BYTES;
    }

    unsigned char buf[BIGNUM_MAX_BYTES];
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
