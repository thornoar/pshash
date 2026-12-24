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
printf 'as*df*: -k pin\n' > "$tmpdir/double_asterisk.conf"
printf ',asdfg: -k pin\n' > "$tmpdir/empty_key.conf"
printf '+all: -k pin\n' > "$tmpdir/plus_all.conf"

function run {
    printf "\033[34m| Running \"\033[35m%s\033[34m\"...\033[0m\n" "$1"
    eval "$1" 2>&1 | head -n "$2"
    local status=${PIPESTATUS[0]}
    printf "\033[34m-> exit: \033[35m%d\033[0m\n\n" "$status"
}

# Output error: PRINT_FAILURE is returned as the exit code, with no message
run "stdbuf -o0 $cmd --help >&-" 10          # PRINT_FAILURE (1)

# Keystring errors (--pure avoids picking up the user's config file)
run "$cmd --pure google hello" 30            # MNEMO_UNREC (4)
run "$cmd --pure google lyc" 30              # MNEMO_UNFIN (5)
run "$cmd --pure INVALID 45" 30              # PUBLIC_UNREC_CHAR (7, original example)
pub_big=$(printf 'a%.0s' {1..1025})
run "$cmd --pure $pub_big 45" 10             # PUBLIC_TOO_BIG (8)

# Long option errors
run "$cmd --pure --foo" 10                   # UNREC_LONG_OPT (10)

# Short option errors
run "$cmd --pure -x foo" 10                  # UNREC_SHORT_OPT (11)
run "$cmd --pure -" 10                       # MISSING_SHORT_OPT (12)
run "$cmd --pure -z" 10                      # MISSING_SHORT_OPT_ARG (13)
run "$cmd --pure -xy" 10                     # INVALID_SHORT_OPT (14)

# Config, spec, and patch errors
run "$cmd --pure -k INVALID" 10              # UNKNOWN_CONFIG_KEYWORD (15)
run "$cmd --pure -n 1,1,1,1,1" 10            # SPEC_TOO_MANY_NUMBERS (16)
run "$cmd --pure -n 1,1,1" 10                # SPEC_TOO_FEW_NUMBERS (17)
run "$cmd --pure -n 1,a,1,1" 10              # SPEC_PARSE_ERROR (18)
run "$cmd --pure -n 1,,1,1" 10               # SPEC_EMPTY_NUMBER (19)
run "$cmd --pure -n -1,1,1,1" 10             # SPEC_NEGATIVE_NUMBER (20)
run "$cmd --pure -n 99,1,1,1" 10             # SPEC_NUMBER_OVERFLOW (21)
run "$cmd --pure -p abc" 10                  # PATCH_PARSE_ERROR (22)
run "$cmd --pure -p -1" 10                   # PATCH_NEGATIVE_NUMBER (23)

# Positional argument errors
run "$cmd --pure a b c d" 10                 # POS_ARG_COUNT_OVERFLOW (25)
run "$cmd --pure a b c" 10                   # EXTRA_POS_ARG (26)
long_arg=$(printf 'a%.0s' {1..2049})
run "$cmd --pure $long_arg" 10               # ARG_TOO_LONG (28)

# Stdin read error (redirect stdin from a directory to provoke a read error)
run "$cmd --pure < ." 10                     # READ_FAILURE (30)

# Configuration-file errors
run "$cmd -f '$tmpdir/too_many_args.conf' google secret" 10     # TOO_MANY_ARGS (27)
run "$cmd -f '$tmpdir/long_arg.conf' google secret" 10          # ARG_TOO_LONG (28), via config file
run "$cmd --inspect -f '$tmpdir/missing.conf'" 10               # CONFIG_FILE_OPEN_FAILURE (33)
run "$cmd --inspect -f '$tmpdir'" 10                            # CONFIG_FILE_READ_FAILURE (34)
run "$cmd --inspect -f '$tmpdir/malformed.conf'" 10             # CONFIG_FILE_FORMAT_ERROR (35)
run "$cmd -f '$tmpdir/malformed.conf' google secret" 10         # CONFIG_FILE_FORMAT_ERROR (35), via password generation
run "$cmd -f '$tmpdir/double_asterisk.conf' asdfg secret" 10    # CONFIG_FILE_DOUBLE_ASTERISK (37)
run "$cmd --inspect -f '$tmpdir/double_asterisk.conf'" 10       # CONFIG_FILE_DOUBLE_ASTERISK (37), via --inspect
run "$cmd -f '$tmpdir/empty_key.conf' asdfg secret" 10          # CONFIG_FILE_FORMAT_ERROR (35), empty key
run "$cmd -f '$tmpdir/invalid_key_char.conf' asdfg secret" 10   # CONFIG_FILE_INVALID_PUBKEY_CHAR (39)
run "$cmd --inspect -f '$tmpdir/plus_all.conf'" 10              # CONFIG_FILE_INVALID_PUBKEY_CHAR (39), `+all` is invalid
run "(cd '$tmpdir' && HOME='$tmpdir' '$cmd_path' --inspect)" 10 # CONFIG_NOT_FOUND (38)

# File authentication errors
head -c 80 /dev/zero > "$tmpdir/short.bin"
run "$cmd --pure --decrypt '$tmpdir/short.bin' '$tmpdir/out.txt' 31434" 10  # ENC_AUTH_FAILURE (52)
printf 'authenticated data\n' > "$tmpdir/plain.bin"
"$cmd" --pure --encrypt "$tmpdir/plain.bin" "$tmpdir/valid.bin" 31434 2>/dev/null
run "$cmd --pure --decrypt '$tmpdir/valid.bin' '$tmpdir/out.txt' 31435" 10  # ENC_TAG_MISMATCH (53)

# Error codes that cannot currently be triggered through the CLI:
#   BLAKE2_FAILURE   (2)  - blake2b only fails on invalid parameters, which never occur here.
#   RANDOM_FAILURE   (3)  - random_key() is never called from main().
#   MNEMO_TOO_BIG    (6)  - needs more than 1024 syllables (>2048 chars), but MAX_ARG_LEN is 2048.
#   PUBLIC_MALFORMED (9)  - every mapped public character is a valid base-32 digit.
#   PATCH_OVERFLOW   (24) - errno is reset to 0 after strtol(), so the ERANGE check never fires.
#   TERMINAL_FAILURE (29) - only on tcgetattr/tcsetattr failure with TTY stdin.
