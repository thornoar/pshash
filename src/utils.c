#include <string.h>
#include <utils.h>

unsigned char is_space (char c) {
    return c == ' ' || c == '\t' || c == '\r' || c == '\n';
}

// Skip leading/trailing ASCII whitespace in-place. Returns the trimmed string.
char* trim (char* str) {
    while (is_space(*str)) { str++; }
    char* end = str + strlen(str);
    while (end > str && is_space(end[-1])) {
        end--;
    }
    *end = '\0';
    return str;
}
