#include "parse_args.h"
#include "selection.h"
#include "error.h"
#include <string.h>

const configuration* config = long_config;

char* arg1 = NULL;
char* arg2 = NULL;

bool clip_opt = false;
bool show_opt = false;
bool plain_opt = false;
bool repeat_opt = false;
bool pure_opt = false;

int parse_args (operation_mode* mode, int argc, char** argv) {
    *mode = GEN_PASSWORD;

    for (num_t i = 1; i < argc; i++) {
        char* cur_arg = argv[i];
        if (*cur_arg == '-') {
            cur_arg++;
            if (*cur_arg == '-') {
                cur_arg++;
                char* arg_backup = cur_arg;
                if (!strcmp(cur_arg, "help")) { *mode = PRINT_HELP; continue; }
                if (!strcmp(cur_arg, "version")) { *mode = PRINT_VERSION; continue; }
                if (!strcmp(cur_arg, "inspect")) { *mode = PRINT_CONFIG; continue; }
                if (!strcmp(cur_arg, "loop")) { *mode = ENTER_LOOP; continue; }
                if (!strcmp(cur_arg, "gen-key")) { *mode = GEN_KEY; continue; }
                if (!strcmp(cur_arg, "gen-spell")) { *mode = GEN_SPELL; continue; }
                if (!strcmp(cur_arg, "gen-num")) { *mode = GEN_NUM; continue; }
                if (!strcmp(cur_arg, "gen-mod")) { *mode = GEN_MOD; continue; }
                bool new_opt_val = true;
                if (strlen(cur_arg) >= 3 && *cur_arg == 'n' && *(cur_arg+1) == 'o' && *(cur_arg+2) == '-') {
                    cur_arg += 3;
                    new_opt_val = false;
                }
                if (!strcmp(cur_arg, "clip")) { clip_opt = new_opt_val; continue; }
                if (!strcmp(cur_arg, "ask-repeat")) { repeat_opt = new_opt_val; continue; }
                if (!strcmp(cur_arg, "show")) { show_opt = new_opt_val; continue; }
                if (!strcmp(cur_arg, "plain")) { plain_opt = new_opt_val; continue; }
                if (!strcmp(cur_arg, "pure")) { pure_opt = new_opt_val; continue; }

                strcpy(errmsg, cur_arg);
                return UNREC_LONG_OPT;
            }
        }
    }

    return 0;
}
