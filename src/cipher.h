#ifndef _CIPHER_H
#define _CIPHER_H

#include "integer/mini-gmp.h"

mpz_t* encipher(mpz_t* range, mpz_t* m, mpz_t* k);

#endif
