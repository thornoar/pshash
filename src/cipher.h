#ifndef _CIPHER_H
#define _CIPHER_H

#include "integer/bignum-util.h"

mpz_t* encipher(mpz_t* range, mpz_t* m, mpz_t* k);

#endif
