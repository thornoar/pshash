#include "parse_args.h"
#include <error.h>

int main (int argc, char** argv) {
    int ret_code = 0;

    // Parsing command-line arguments
    operation_mode mode;
    ret_code = parse_args(&mode, argc, argv);
    if (ret_code > 0) halt(ret_code);

    return ret_code;
}
