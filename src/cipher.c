#include <cipher.h>
#include <integer/mini-gmp.h>
#include <selection.h>
#include <error.h>
#include <BLAKE2/blake2.h>
#include <BLAKE2/blake2-impl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>
#include <randombytes/lib.h>

// Export an mpz into a fixed-width field:
//   dst[0 .. count-1]       = little-endian magnitude bytes
//   dst[count .. size-2]    = zero padding
//   dst[size-1]             = count (the exported length)
// Values are assumed to fit in at most KEY_MAX_BYTES, so the length fits in
// one byte and never overlaps the exported bytes.
static int export_padded(byte dst[BLOCK_BYTESIZE], const mpz_t op) {
    size_t bits = mpz_sizeinbase(op, 2);
    if (bits >= 8*BLOCK_BYTESIZE) return ENC_KEY_TOO_BIG;
    size_t count;
    mpz_export(dst, &count, -1, 1, 0, 0, op);
    memset(dst + count, 0, BLOCK_BYTESIZE - count);
    dst[BLOCK_BYTESIZE - 1] = (byte)count;
    return 0;
}

int encrypt_number(mpz_t to, const mpz_t range, const mpz_t m, const mpz_t k, bool decipher) {
    int res = 0;

    // The secret key is the BLAKE2 key. Both `k` and `range` are assumed to fit in
    // BLOCK_BYTESIZE - 1 bytes, so they fit in the BLAKE2b key restrictions
    byte key_bytes[BLOCK_BYTESIZE];
    if ((res = export_padded(key_bytes, k)) != 0) { return res; }

    // The range is bound into the round-key derivation as the initial message.
    // Subsequent messages are the concatenation of the range and the round keys
    // derived so far, so every round key depends on the cipher's domain.
    byte msg_bytes[BLOCK_BYTESIZE + NUM_ROUNDS * BLOCK_BYTESIZE];
    if ((res = export_padded(msg_bytes, range)) != 0) {
        secure_zero_memory(key_bytes, sizeof key_bytes);
        return res;
    }
    size_t msg_bytesize = BLOCK_BYTESIZE;

    // Declaring local state
    mpz_new(a);
    mpz_new(l); mpz_new(r);
    byte half_bytes[KEY_MAX_BYTES];
    byte round_prf_result[BLOCK_BYTESIZE] = {};

    // Deriving round keys to be used in the Feistel network
    for (int i = 0; i < NUM_ROUNDS; i++) {
        if (blake2b(
            msg_bytes + (i + 1) * BLOCK_BYTESIZE, BLOCK_BYTESIZE,
            msg_bytes, msg_bytesize,
            key_bytes, BLOCK_BYTESIZE
        ) < 0) { res = BLAKE2_FAILURE; goto cleanup; }

        msg_bytesize += BLOCK_BYTESIZE;
    }
    byte* round_key_bytes = msg_bytes + BLOCK_BYTESIZE;

    // Preparing for rounds
    mpz_sqrt(a, range); mpz_add_ui(a, a, 1);
    size_t half_bytesize;
    mpz_fdiv_qr(r, l, m, a);

    do {
        if (decipher) {
            byte* cur_key_ptr = round_key_bytes + (NUM_ROUNDS - 1) * BLOCK_BYTESIZE;
            for (int i = NUM_ROUNDS - 1; i >= 0; i--) {
                mpz_export(half_bytes, &half_bytesize, -1, 1, 0, 0, l);
                if (blake2b(round_prf_result, BLOCK_BYTESIZE, half_bytes, half_bytesize, cur_key_ptr, BLOCK_BYTESIZE))
                { res = BLAKE2_FAILURE; goto cleanup; }
                mpz_import(to, BLOCK_BYTESIZE, -1, 1, 0, 0, round_prf_result);
                mpz_sub(to, r, to);
                mpz_mod(to, to, a);
                mpz_set(r, l);
                mpz_swap(l, to);
                cur_key_ptr -= BLOCK_BYTESIZE;
            }
        } else {
            byte* cur_key_ptr = round_key_bytes;
            for (int i = 0; i < NUM_ROUNDS; i++) {
                mpz_export(half_bytes, &half_bytesize, -1, 1, 0, 0, r);
                if (blake2b(round_prf_result, BLOCK_BYTESIZE, half_bytes, half_bytesize, cur_key_ptr, BLOCK_BYTESIZE))
                { res = BLAKE2_FAILURE; goto cleanup; }
                mpz_import(to, BLOCK_BYTESIZE, -1, 1, 0, 0, round_prf_result);
                mpz_add(to, to, l);
                mpz_mod(to, to, a);
                mpz_swap(l, r);
                mpz_swap(r, to);
                cur_key_ptr += BLOCK_BYTESIZE;
            }
        }

        mpz_mul(to, r, a);
        mpz_add(to, to, l);
    } while (mpz_cmp(to, range) >= 0);

cleanup:
    mpz_erase_batch(a, l, r, NULL);
    secure_zero_memory(key_bytes, sizeof key_bytes);
    secure_zero_memory(msg_bytes, sizeof msg_bytes);
    secure_zero_memory(half_bytes, sizeof half_bytes);
    secure_zero_memory(round_prf_result, sizeof round_prf_result);
    return res;
}
