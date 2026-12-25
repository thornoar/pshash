#include <cipher.h>
#include <errno.h>
#include <integer/mini-gmp.h>
#include <selection.h>
#include <error.h>
#include <BLAKE2/blake2.h>
#include <BLAKE2/blake2-impl.h>
#include <stdint.h>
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

#define KDF_DOMAIN_LEN 3

// Derive independent encryption and authentication subkeys from the padded
// secret key, binding them to the per-file nonce and to distinct domain tags.
static int derive_subkeys (
    byte enc_key[MAC_BYTESIZE],
    byte mac_key[MAC_BYTESIZE],
    const byte key_bytes[BLOCK_BYTESIZE],
    const byte nonce[BLOCK_BYTESIZE]
) {
    byte kdf_msg[BLOCK_BYTESIZE + KDF_DOMAIN_LEN];
    memcpy(kdf_msg, nonce, BLOCK_BYTESIZE);

    memcpy(kdf_msg + BLOCK_BYTESIZE, "enc", KDF_DOMAIN_LEN);
    int res = blake2b(enc_key, MAC_BYTESIZE, kdf_msg, sizeof kdf_msg,
                      key_bytes, BLOCK_BYTESIZE);
    if (res == 0) {
        memcpy(kdf_msg + BLOCK_BYTESIZE, "mac", KDF_DOMAIN_LEN);
        res = blake2b(mac_key, MAC_BYTESIZE, kdf_msg, sizeof kdf_msg,
                      key_bytes, BLOCK_BYTESIZE);
    }
    secure_zero_memory(kdf_msg, sizeof kdf_msg);
    return (res == 0) ? 0 : BLAKE2_FAILURE;
}

// Initialize the encrypt-then-MAC state over nonce || ciphertext.
static int init_mac (
    blake2b_state* mac,
    const byte mac_key[MAC_BYTESIZE],
    const byte nonce[BLOCK_BYTESIZE]
) {
    if (blake2b_init_key(mac, MAC_BYTESIZE, mac_key, MAC_BYTESIZE) != 0) {
        return BLAKE2_FAILURE;
    }
    if (blake2b_update(mac, nonce, BLOCK_BYTESIZE) != 0) {
        return BLAKE2_FAILURE;
    }
    return 0;
}

// Generate one BLOCK_BYTESIZE keystream block from nonce || big-endian counter.
static int keystream_block (
    byte ks[BLOCK_BYTESIZE],
    byte prf_input[BLOCK_BYTESIZE + sizeof(uint64_t)],
    uint64_t counter,
    const byte enc_key[MAC_BYTESIZE]
) {
    for (size_t i = 0; i < sizeof(uint64_t); i++) {
        prf_input[BLOCK_BYTESIZE + i] =
            (byte)(counter >> (8 * (sizeof(uint64_t) - 1 - i)));
    }
    if (blake2b(
        ks, BLOCK_BYTESIZE,
        prf_input, BLOCK_BYTESIZE + sizeof(uint64_t),
        enc_key, MAC_BYTESIZE
    ) != 0) { return BLAKE2_FAILURE; }
    return 0;
}

static bool tag_equal (const byte a[MAC_BYTESIZE], const byte b[MAC_BYTESIZE]) {
    byte diff = 0;
    for (size_t i = 0; i < MAC_BYTESIZE; i++) { diff |= a[i] ^ b[i]; }
    return diff == 0;
}

// Verify the tag of a file formatted as nonce || ciphertext || tag and leave
// `in_file` positioned at the first ciphertext byte. On success `*ct_len` is
// the number of ciphertext bytes to decrypt in the second pass.
static int authenticate_ciphertext (
    FILE* in_file,
    const char* path,
    const byte mac_key[MAC_BYTESIZE],
    const byte nonce[BLOCK_BYTESIZE],
    size_t* ct_len
) {
    int res = 0;
    blake2b_state mac;
    byte block[BLOCK_BYTESIZE] = {};
    byte tag[MAC_BYTESIZE] = {};
    byte expected_tag[MAC_BYTESIZE] = {};

    long file_size;
    if (fseek(in_file, 0, SEEK_END) != 0 || (file_size = ftell(in_file)) < 0) {
        copy_errbuf(errmsg, path);
        copy_errbuf(erraux, strerror(errno));
        res = ENC_READ_FAILURE;
        goto cleanup;
    }
    if (file_size < BLOCK_BYTESIZE + MAC_BYTESIZE) {
        copy_errbuf(errmsg, path);
        res = ENC_AUTH_FAILURE;
        goto cleanup;
    }
    *ct_len = (size_t)file_size - BLOCK_BYTESIZE - MAC_BYTESIZE;

    if (fseek(in_file, BLOCK_BYTESIZE, SEEK_SET) != 0) {
        copy_errbuf(errmsg, path);
        copy_errbuf(erraux, strerror(errno));
        res = ENC_READ_FAILURE;
        goto cleanup;
    }

    res = init_mac(&mac, mac_key, nonce);
    if (res != 0) { goto cleanup; }

    size_t remaining = *ct_len;
    while (remaining > 0) {
        size_t want = (remaining < BLOCK_BYTESIZE) ? remaining : BLOCK_BYTESIZE;
        if (fread(block, 1, want, in_file) != want) {
            copy_errbuf(errmsg, path);
            copy_errbuf(erraux, strerror(errno));
            res = ENC_READ_FAILURE;
            goto cleanup;
        }
        if (blake2b_update(&mac, block, want) != 0) {
            res = BLAKE2_FAILURE;
            goto cleanup;
        }
        remaining -= want;
    }

    if (fread(tag, 1, MAC_BYTESIZE, in_file) != MAC_BYTESIZE ||
        blake2b_final(&mac, expected_tag, MAC_BYTESIZE) != 0) {
        copy_errbuf(errmsg, path);
        res = ENC_AUTH_FAILURE;
        goto cleanup;
    }
    if (!tag_equal(tag, expected_tag)) {
        copy_errbuf(errmsg, path);
        res = ENC_TAG_MISMATCH;
        goto cleanup;
    }

    if (fseek(in_file, BLOCK_BYTESIZE, SEEK_SET) != 0) {
        copy_errbuf(errmsg, path);
        copy_errbuf(erraux, strerror(errno));
        res = ENC_READ_FAILURE;
    }

cleanup:
    secure_zero_memory(&mac, sizeof mac);
    secure_zero_memory(block, sizeof block);
    secure_zero_memory(tag, sizeof tag);
    secure_zero_memory(expected_tag, sizeof expected_tag);
    return res;
}

static bool same_file (FILE* f, const char* path) {
    struct stat a, b;
    return fstat(fileno(f), &a) == 0 && stat(path, &b) == 0 &&
           a.st_dev == b.st_dev && a.st_ino == b.st_ino;
}

// Copy `src` into a seekable temporary stream so the input can be read twice
// and is never clobbered by opening an aliased output path.
static int spool_stream (
    FILE** dst,
    FILE* src,
    const char* path,
    byte scratch[BLOCK_BYTESIZE]
) {
    FILE* tmp = tmpfile();
    if (tmp == NULL) {
        copy_errbuf(errmsg, path);
        copy_errbuf(erraux, strerror(errno));
        return ENC_FILE_OPEN_ERROR;
    }
    for (;;) {
        size_t n = fread(scratch, 1, BLOCK_BYTESIZE, src);
        if (n == 0) {
            if (ferror(src)) {
                copy_errbuf(errmsg, path);
                copy_errbuf(erraux, strerror(errno));
                fclose(tmp);
                return ENC_READ_FAILURE;
            }
            break;
        }
        if (fwrite(scratch, 1, n, tmp) != n) {
            copy_errbuf(errmsg, path);
            copy_errbuf(erraux, strerror(errno));
            fclose(tmp);
            return ENC_WRITE_FAILURE;
        }
    }
    if (fseek(tmp, 0, SEEK_SET) != 0) {
        copy_errbuf(errmsg, path);
        copy_errbuf(erraux, strerror(errno));
        fclose(tmp);
        return ENC_READ_FAILURE;
    }
    *dst = tmp;
    return 0;
}

// File format (both directions):
//   nonce (BLOCK_BYTESIZE) || ciphertext || tag (MAC_BYTESIZE)
// The tag is BLAKE2b-256(key = mac_key, msg = nonce || ciphertext).
// On decryption the tag is verified before the output file is created.
// For file outputs, data is written to a temporary file in the same directory
// and atomically renamed into place on success to avoid leaving corrupted files.
int encrypt_file(
    const char* out_path,
    const char* in_path,
    const mpz_t k,
    bool decipher
) {
    int res = 0;

    byte key_bytes[BLOCK_BYTESIZE] = {};
    if ((res = export_padded(key_bytes, k)) != 0) { return res; }

    FILE* in_file = NULL;
    FILE* out_file = NULL;
    char* tmp_path = NULL;
    byte nonce[BLOCK_BYTESIZE] = {};
    byte enc_key[MAC_BYTESIZE] = {};
    byte mac_key[MAC_BYTESIZE] = {};
    byte prf_input[BLOCK_BYTESIZE + sizeof(uint64_t)] = {};
    byte ks[BLOCK_BYTESIZE] = {};
    byte in_block[BLOCK_BYTESIZE] = {};
    byte out_block[BLOCK_BYTESIZE] = {};
    byte tag[MAC_BYTESIZE] = {};
    blake2b_state mac;
    uint64_t counter = 0;
    size_t ct_len = 0;

    // Spool "stdin" to a seekable temporary stream so decryption can make
    // two passes (authenticate, then decrypt) over the same input.
    if (!strcmp(in_path, "stdin")) {
        res = spool_stream(&in_file, stdin, in_path, in_block);
        if (res != 0) { goto cleanup; }
    } else {
        in_file = fopen(in_path, "rb");
        if (in_file == NULL) {
            copy_errbuf(errmsg, in_path);
            copy_errbuf(erraux, strerror(errno));
            res = ENC_FILE_OPEN_ERROR;
            goto cleanup;
        }
        // Opening an aliased output path with "wb" would truncate the input.
        if (strcmp(out_path, "stdout") != 0 && same_file(in_file, out_path)) {
            FILE* original = in_file;
            res = spool_stream(&in_file, original, in_path, in_block);
            fclose(original);
            if (res != 0) { goto cleanup; }
        }
    }

    if (decipher) {
        size_t read = fread(nonce, 1, BLOCK_BYTESIZE, in_file);
        if (read != BLOCK_BYTESIZE || ferror(in_file)) {
            copy_errbuf(errmsg, in_path);
            res = ENC_NONCE_READ_FAILURE;
            goto cleanup;
        }
    } else {
        if (randombytes(nonce, BLOCK_BYTESIZE) != 0) {
            res = RANDOM_FAILURE;
            goto cleanup;
        }
    }

    res = derive_subkeys(enc_key, mac_key, key_bytes, nonce);
    if (res != 0) { goto cleanup; }

    memcpy(prf_input, nonce, BLOCK_BYTESIZE);

    if (decipher) {
        // Pass 1: authenticate before creating out_file.
        res = authenticate_ciphertext(in_file, in_path, mac_key, nonce, &ct_len);
        if (res != 0) { goto cleanup; }
    }

    if (!strcmp(out_path, "stdout")) {
        out_file = stdout;
    } else {
        size_t out_len = strlen(out_path);
        tmp_path = malloc(out_len + 8);
        if (tmp_path == NULL) {
            copy_errbuf(errmsg, out_path);
            res = ENC_TMP_PATH_ALLOC_FAILURE;
            goto cleanup;
        }
        memcpy(tmp_path, out_path, out_len);
        memcpy(tmp_path + out_len, ".XXXXXX", 8);
        int tmp_fd = mkstemp(tmp_path);
        if (tmp_fd < 0) {
            copy_errbuf(errmsg, out_path);
            copy_errbuf(erraux, strerror(errno));
            free(tmp_path);
            tmp_path = NULL;
            res = ENC_TMP_FILE_CREATE_FAILURE;
            goto cleanup;
        }
        out_file = fdopen(tmp_fd, "wb");
        if (out_file == NULL) {
            copy_errbuf(errmsg, out_path);
            copy_errbuf(erraux, strerror(errno));
            close(tmp_fd);
            unlink(tmp_path);
            free(tmp_path);
            tmp_path = NULL;
            res = ENC_FILE_OPEN_ERROR;
            goto cleanup;
        }
    }

    if (!decipher) {
        if (fwrite(nonce, 1, BLOCK_BYTESIZE, out_file) != BLOCK_BYTESIZE) {
            copy_errbuf(errmsg, out_path);
            res = ENC_WRITE_FAILURE;
            goto cleanup;
        }
        res = init_mac(&mac, mac_key, nonce);
        if (res != 0) { goto cleanup; }
    }

    size_t remaining = ct_len;
    for (;;) {
        size_t want = BLOCK_BYTESIZE;
        if (decipher) {
            if (remaining == 0) { break; }
            if (remaining < want) { want = remaining; }
        }
        size_t n = fread(in_block, 1, want, in_file);
        if (n == 0) {
            if (ferror(in_file)) {
                copy_errbuf(errmsg, in_path);
                copy_errbuf(erraux, strerror(errno));
                res = ENC_READ_FAILURE;
                goto cleanup;
            }
            break;
        }
        if (ferror(in_file) || (decipher && n != want)) {
            copy_errbuf(errmsg, in_path);
            copy_errbuf(erraux, strerror(errno));
            res = ENC_READ_FAILURE;
            goto cleanup;
        }

        res = keystream_block(ks, prf_input, counter, enc_key);
        if (res != 0) { goto cleanup; }

        for (size_t i = 0; i < n; i++) {
            out_block[i] = in_block[i] ^ ks[i];
        }
        if (!decipher && blake2b_update(&mac, out_block, n) != 0) {
            res = BLAKE2_FAILURE;
            goto cleanup;
        }
        if (fwrite(out_block, 1, n, out_file) != n) {
            copy_errbuf(errmsg, out_path);
            res = ENC_WRITE_FAILURE;
            goto cleanup;
        }

        if (decipher) { remaining -= n; }
        counter++;
    }

    if (!decipher) {
        if (blake2b_final(&mac, tag, MAC_BYTESIZE) != 0) {
            res = BLAKE2_FAILURE;
            goto cleanup;
        }
        if (fwrite(tag, 1, MAC_BYTESIZE, out_file) != MAC_BYTESIZE) {
            copy_errbuf(errmsg, out_path);
            res = ENC_WRITE_FAILURE;
            goto cleanup;
        }
    }

    if (fclose(in_file) != 0) {
        copy_errbuf(errmsg, in_path);
        copy_errbuf(erraux, strerror(errno));
        in_file = NULL;
        res = ENC_CLOSE_FAILURE;
        goto cleanup;
    }
    in_file = NULL;
    if (out_file != stdout && fclose(out_file) != 0) {
        copy_errbuf(errmsg, out_path);
        copy_errbuf(erraux, strerror(errno));
        out_file = NULL;
        res = ENC_CLOSE_FAILURE;
        goto cleanup;
    }
    out_file = NULL;
    if (tmp_path != NULL) {
        if (rename(tmp_path, out_path) != 0) {
            copy_errbuf(errmsg, out_path);
            copy_errbuf(erraux, strerror(errno));
            unlink(tmp_path);
            free(tmp_path);
            tmp_path = NULL;
            res = ENC_TMP_FILE_RENAME_FAILURE;
            goto cleanup;
        }
        free(tmp_path);
        tmp_path = NULL;
    }

cleanup:
    secure_zero_memory(key_bytes, sizeof key_bytes);
    secure_zero_memory(nonce, sizeof nonce);
    secure_zero_memory(enc_key, sizeof enc_key);
    secure_zero_memory(mac_key, sizeof mac_key);
    secure_zero_memory(prf_input, sizeof prf_input);
    secure_zero_memory(ks, sizeof ks);
    secure_zero_memory(in_block, sizeof in_block);
    secure_zero_memory(out_block, sizeof out_block);
    secure_zero_memory(tag, sizeof tag);
    secure_zero_memory(&mac, sizeof mac);
    if (in_file != NULL) { fclose(in_file); }
    if (out_file != NULL && out_file != stdout) { fclose(out_file); }
    if (tmp_path != NULL) {
        unlink(tmp_path);
        free(tmp_path);
    }
    return res;
}
