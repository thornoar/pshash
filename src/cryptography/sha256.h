////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
//  WjCryptLib_Sha256
//
//  Implementation of SHA256 hash function.
//  Original author: Tom St Denis, tomstdenis@gmail.com, http://libtom.org
//  Modified by WaterJuice retaining Public Domain license.
//
//  This is free and unencumbered software released into the public domain -
//  June 2013 waterjuice.org
////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

#pragma once

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
//  IMPORTS
////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

#include <stdint.h>
#include <stdio.h>

typedef struct {
  uint64_t length;
  uint32_t state[8];
  uint32_t curlen;
  uint8_t buf[64];
} SHA256_CTX;

#define SHA256_HASH_SIZE 32

typedef struct {
  uint8_t bytes[SHA256_HASH_SIZE];
} SHA256_HASH;

// Initialises a SHA256 context. Use this to initialise/reset a context.
void sha256_init(SHA256_CTX* ctx);

// Adds data to the SHA256 context. This will process the data and update the
// internal state of the context. Keep on calling this function until all the
// data has been added. Then call sha256_final to calculate the hash.
void sha256_update(SHA256_CTX* ctx, uint8_t const* buffer, uint32_t buffer_size);

// Performs the final calculation of the hash and returns the digest (32 byte
// buffer containing 256bit hash). After calling this, Sha256Initialised must
// be used to reuse the context.
void sha256_final(SHA256_CTX* ctx, SHA256_HASH* digest);

// Combines sha256_init, sha256_update, and sha256_final into one
// function. Calculates the SHA256 hash of the buffer.
void sha256_compute(uint8_t const* buffer, uint32_t buffer_size, SHA256_HASH* digest);
