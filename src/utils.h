#ifndef _UTILS_H
#define _UTILS_H

#include <stdbool.h>

// #define bool unsigned char
// #define true 1
// #define false 0

// ASCII whitespace predicate and in-place trimming helper, shared by the
// command-line and configuration-file parsers.
unsigned char is_space (char c);
char* trim (char* str);

#endif
