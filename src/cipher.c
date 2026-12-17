#include <cipher.h>
#include <error.h>
#include <BLAKE2/blake2.h>

int encrypt_number(mpz_t to, const mpz_t range, const mpz_t m, const mpz_t k, int decipher) {
    byte range_k_bytes[2 * KEY_MAX_BYTES] = {};
    size_t range_bytesize;
    size_t k_bytesize;
    size_t bytes_capacity = 2 * KEY_MAX_BYTES;

    mpz_export(NULL, &range_bytesize, -1, 1, 0, 0, range);
    mpz_export(NULL, &k_bytesize, -1, 1, 0, 0, k);
    if (range_bytesize > KEY_MAX_BYTES || k_bytesize > KEY_MAX_BYTES ||
        range_bytesize > bytes_capacity || k_bytesize > bytes_capacity - range_bytesize) {
        return RANGE_TOO_BIG;
    }
    mpz_export(range_k_bytes, &range_bytesize, -1, 1, 0, 0, range);
    mpz_export(range_k_bytes + range_bytesize, &k_bytesize, -1, 1, 0, 0, k);
    size_t range_k_bytesize = range_bytesize + k_bytesize;

    // Deriving round keys to be used in the Feistel network
    byte round_key_bytes[NUM_ROUNDS * KEY_BYTESIZE] = {};
    size_t cur_key_len = 0;
    for (int i = 0; i < NUM_ROUNDS; i++) {
        if (blake2b(
            round_key_bytes + cur_key_len, KEY_BYTESIZE, // place the next KEY_BYTESIZE bytes in the array
            round_key_bytes, cur_key_len, // hash input is the previous round keys
            range_k_bytes, range_k_bytesize // hash key is `range || k`
        ) < 0) { return BLAKE2_FAILURE; }
        cur_key_len += KEY_BYTESIZE;
    }

    mpz_new(a);
    mpz_sqrt(a, range); mpz_add_ui(a, a, 1);

    // Preparing for rounds
    mpz_new(l); mpz_new(r);
    byte half_bytes[KEY_MAX_BYTES];
    size_t half_bytesize;
    mpz_fdiv_qr(r, l, m, a);
    if (mpz_sizeinbase(a, 2) > (size_t)(KEY_MAX_BYTES * 8) ||
        mpz_sizeinbase(l, 2) > (size_t)(KEY_MAX_BYTES * 8)) {
        return RANGE_TOO_BIG;
    }

    byte round_prf_result[PRF_OUTLEN] = {};
    do {
        if (decipher) {
            byte* cur_key_ptr = round_key_bytes + (NUM_ROUNDS - 1) * KEY_BYTESIZE;
            for (int i = NUM_ROUNDS - 1; i >= 0; i--) {
                mpz_export(half_bytes, &half_bytesize, -1, 1, 0, 0, l);
                if (blake2b(round_prf_result, PRF_OUTLEN, half_bytes, half_bytesize, cur_key_ptr, KEY_BYTESIZE))
                { return BLAKE2_FAILURE; }
                mpz_import(to, PRF_OUTLEN, -1, 1, 0, 0, round_prf_result);
                mpz_sub(to, r, to);
                mpz_mod(to, to, a);
                mpz_set(r, l);
                mpz_swap(l, to);
                cur_key_ptr -= KEY_BYTESIZE;
            }
        } else {
            byte* cur_key_ptr = round_key_bytes;
            for (int i = 0; i < NUM_ROUNDS; i++) {
                mpz_export(half_bytes, &half_bytesize, -1, 1, 0, 0, r);
                if (blake2b(round_prf_result, PRF_OUTLEN, half_bytes, half_bytesize, cur_key_ptr, KEY_BYTESIZE))
                { return BLAKE2_FAILURE; }
                mpz_import(to, PRF_OUTLEN, -1, 1, 0, 0, round_prf_result);
                mpz_add(to, to, l);
                mpz_mod(to, to, a);
                mpz_swap(l, r);
                mpz_swap(r, to);
                cur_key_ptr += KEY_BYTESIZE;
            }
        }

        mpz_mul(to, r, a);
        mpz_add(to, to, l);
    } while (mpz_cmp(to, range) >= 0);

    mpz_clear(a); mpz_clear(l); mpz_clear(r);
    return 0;
}
