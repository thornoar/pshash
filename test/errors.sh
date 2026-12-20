#!/usr/bin/env bash

cmd="$1"

cmd_path="$1"
if [[ "$cmd_path" != /* ]]; then
    cmd_path="$PWD/$cmd_path"
fi

tmpdir=$(mktemp -d)
trap 'rm -rf "$tmpdir"' EXIT

# Configuration-file fixtures used by the error cases below.
printf 'bad line\n' > "$tmpdir/malformed.conf"
{
    printf 'google:'
    for ((i = 0; i < 32; i++)); do printf ' x'; done
    printf '\n'
} > "$tmpdir/too_many_args.conf"
{
    printf 'google: '
    printf 'a%.0s' {1..2049}
    printf '\n'
} > "$tmpdir/long_arg.conf"
{
    printf 'google: '
    printf 'a%.0s' {1..65537}
    printf '\n'
} > "$tmpdir/long_line.conf"

function run {
    printf "\033[34m| Running \"\033[35m%s\033[34m\"...\033[0m\n" "$1"
    eval "$1" 2>&1 | head -n "$2"
    local status=${PIPESTATUS[0]}
    printf "\033[34m-> exit: \033[35m%d\033[0m\n\n" "$status"
}

# Output error: PRINT_FAILURE is returned as the exit code, with no message
run "stdbuf -o0 $cmd --help >&-" 3           # PRINT_FAILURE (1)

# Keystring errors
run "$cmd google hello" 30                   # MNEMO_UNREC (4)
run "$cmd google lyc" 30                     # MNEMO_UNFIN (5)
run "$cmd INVALID 45" 30                     # PUBLIC_UNREC_CHAR (7, original example)
pub_big=$(printf 'a%.0s' {1..1025})
run "$cmd $pub_big 45" 6                     # PUBLIC_TOO_BIG (8)

# Long option errors
run "$cmd --foo" 3                           # UNREC_LONG_OPT (10)

# Short option errors
run "$cmd -x foo" 3                          # UNREC_SHORT_OPT (11)
run "$cmd -" 3                               # MISSING_SHORT_OPT (12)
run "$cmd -z" 3                              # MISSING_SHORT_OPT_ARG (13)
run "$cmd -xy" 3                             # INVALID_SHORT_OPT (14)

# Config, spec, and patch errors
run "$cmd -k INVALID" 3                      # UNKNOWN_CONFIG_KEYWORD (15)
run "$cmd -n 1,1,1,1,1" 3                    # SPEC_TOO_MANY_NUMBERS (16)
run "$cmd -n 1,1,1" 3                        # SPEC_TOO_FEW_NUMBERS (17)
run "$cmd -n 1,a,1,1" 3                      # SPEC_PARSE_ERROR (18)
run "$cmd -n 1,,1,1" 3                       # SPEC_EMPTY_NUMBER (19)
run "$cmd -n -1,1,1,1" 3                     # SPEC_NEGATIVE_NUMBER (20)
run "$cmd -n 99,1,1,1" 3                     # SPEC_NUMBER_OVERFLOW (21)
run "$cmd -p abc" 3                          # PATCH_PARSE_ERROR (22)
run "$cmd -p -1" 3                           # PATCH_NEGATIVE_NUMBER (23)

# Positional argument errors
run "$cmd a b c d" 5                         # POS_ARG_COUNT_OVERFLOW (25)
run "$cmd a b c" 5                           # EXTRA_POS_ARG (26)
long_arg=$(printf 'a%.0s' {1..2049})
run "$cmd $long_arg" 5                       # ARG_TOO_LONG (28)

# Stdin read error (redirect stdin from a directory to provoke a read error)
run "$cmd < ." 3                             # READ_FAILURE (30)

# Configuration-file errors
run "$cmd -f '$tmpdir/too_many_args.conf' google secret" 5  # TOO_MANY_ARGS (27)
run "$cmd -f '$tmpdir/long_arg.conf' google secret" 5       # ARG_TOO_LONG (28), via config file
run "$cmd --inspect -f '$tmpdir/missing.conf'" 5            # CONFIG_FILE_OPEN_FAILURE (33)
run "$cmd --inspect -f '$tmpdir'" 3                         # CONFIG_FILE_READ_FAILURE (34)
run "$cmd --inspect -f '$tmpdir/malformed.conf'" 5          # CONFIG_FILE_FORMAT_ERROR (35)
run "$cmd -f '$tmpdir/malformed.conf' google secret" 5      # CONFIG_FILE_FORMAT_ERROR (35), via password generation
run "$cmd --inspect -f '$tmpdir/long_line.conf'" 6          # CONFIG_FILE_LINE_TOO_LONG (36)
run "(cd '$tmpdir' && HOME='$tmpdir' '$cmd_path' --inspect)" 3  # CONFIG_NOT_FOUND (37)

# Error codes that cannot currently be triggered through the CLI:
#   BLAKE2_FAILURE   (2)  - blake2b only fails on invalid parameters, which never occur here.
#   RANDOM_FAILURE   (3)  - random_key() is never called from main().
#   MNEMO_TOO_BIG    (6)  - needs more than 1024 syllables (>2048 chars), but MAX_ARG_LEN is 2048.
#   PUBLIC_MALFORMED (9)  - every mapped public character is a valid base-32 digit.
#   PATCH_OVERFLOW   (24) - errno is reset to 0 after strtol(), so the ERANGE check never fires.
#   TERMINAL_FAILURE (29) - only on tcgetattr/tcsetattr failure with TTY stdin.
