#include <cipher.h>
#include <selection.h>
#include <error.h>
#include <BLAKE2/blake2.h>
#include <stdio.h>
#include <string.h>

// Export an mpz into a fixed-width field:
//   dst[0 .. count-1]       = little-endian magnitude bytes
//   dst[count .. size-2]    = zero padding
//   dst[size-1]             = count (the exported length)
// Values are assumed to fit in at most KEY_MAX_BYTES, so the length fits in
// one byte and never overlaps the exported bytes.
static void export_padded(byte* dst, size_t dst_size, const mpz_t op) {
    size_t count;
    mpz_export(dst, &count, -1, 1, 0, 0, op);
    if (count >= dst_size) return;
    memset(dst + count, 0, dst_size - count);
    dst[dst_size - 1] = (byte)count;
}

int encrypt_number(mpz_t to, const mpz_t range, const mpz_t m, const mpz_t k, int decipher) {
    // The secret key is the BLAKE2 key. Both k and range are assumed to fit in
    // KEY_MAX_BYTES < 64, so they fit in the BLAKE2b key restrictions
    byte key_bytes[KEY_BYTESIZE];
    export_padded(key_bytes, KEY_BYTESIZE, k);

    // The range is bound into the round-key derivation as the initial message.
    // Subsequent messages are the concatenation of the range and the round keys
    // derived so far, so every round key depends on the cipher's domain.
    byte msg_bytes[KEY_BYTESIZE + NUM_ROUNDS * KEY_BYTESIZE];
    export_padded(msg_bytes, KEY_BYTESIZE, range);
    size_t msg_bytesize = KEY_BYTESIZE;

    // Deriving round keys to be used in the Feistel network
    for (int i = 0; i < NUM_ROUNDS; i++) {
        if (blake2b(
            msg_bytes + (i + 1) * KEY_BYTESIZE, KEY_BYTESIZE,
            msg_bytes, msg_bytesize,
            key_bytes, KEY_BYTESIZE
        ) < 0) { return BLAKE2_FAILURE; }

        msg_bytesize += KEY_BYTESIZE;
    }
    byte* round_key_bytes = msg_bytes + KEY_BYTESIZE;

    mpz_new(a);
    mpz_sqrt(a, range); mpz_add_ui(a, a, 1);

    // Preparing for rounds
    mpz_new(l); mpz_new(r);
    byte half_bytes[KEY_MAX_BYTES];
    size_t half_bytesize;
    mpz_fdiv_qr(r, l, m, a);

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
