#include "cipher.h"
#include "BLAKE2/blake2.h"

void encipher(mpz_t to, const mpz_t range, const mpz_t m, const mpz_t k) {
    byte range_k_bytes[2 * BIGNUM_MAX_BYTES] = {};
    size_t range_bytesize;
    size_t k_bytesize;
    mpz_export(range_k_bytes, &range_bytesize, -1, 1, 0, 0, range);
    mpz_export(range_k_bytes + range_bytesize, &k_bytesize, -1, 1, 0, 0, k);
    size_t range_k_bytesize = range_bytesize + k_bytesize;

    // Deriving round keys to be used in the Feistel network
    byte round_key_bytes[NUM_ROUNDS * KEY_BYTESIZE] = {};
    size_t cur_key_len = 0;
    for (int i = 0; i < NUM_ROUNDS; i++) {
        blake2b(
            round_key_bytes + cur_key_len, KEY_BYTESIZE, // place the next KEY_BYTESIZE bytes in the array
            round_key_bytes, cur_key_len, // hash input is the previous round keys
            range_k_bytes, range_k_bytesize // hash key is `range || k`
        );
        cur_key_len += KEY_BYTESIZE;
    }

    // Splitting `range` into two close factors
    mpz_new(a); // mpz_new(b);
    mpz_sqrt(a, range); mpz_add_ui(a, a, 1);
    // mpz_closest_factors(a, b, range);

    // Preparing for rounds
    mpz_new(l); mpz_new(r);
    byte r_bytes[BIGNUM_MAX_BYTES];
    size_t r_bytesize;
    mpz_fdiv_qr(r, l, m, a);

    byte round_prf_result[PRF_OUTLEN] = {};

    do {
        byte* cur_key_ptr = round_key_bytes;

        for (int i = 0; i < NUM_ROUNDS; i++) {
            mpz_export(r_bytes, &r_bytesize, -1, 1, 0, 0, r);
            blake2b(round_prf_result, PRF_OUTLEN, r_bytes, r_bytesize, cur_key_ptr, KEY_BYTESIZE);
            mpz_import(to, PRF_OUTLEN, -1, 1, 0, 0, round_prf_result);
            mpz_add(to, to, l);
            mpz_mod(to, to, a);
            mpz_swap(l, r);
            mpz_swap(r, to);
            cur_key_ptr += KEY_BYTESIZE;
        }

        mpz_mul(to, r, a);
        mpz_add(to, to, l);
    } while (mpz_cmp(to, range) >= 0);


    mpz_clear(a); mpz_clear(l); mpz_clear(r);
}
