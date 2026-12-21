#!/usr/bin/env bash

cmd="$1"

test_number=1
width="50"

function compare {
    printf "Test \033[34m#%02d: \033[0m%-${width}.${width}s\033[34m -- \033[0m" "$test_number" "$1"
    output="$($1)"
    if [[ "$output" == "$2" ]]; then
        printf "\033[1;32mPASSED\033[0m\n"
        test_number=$((test_number+1))
    else
        printf "\033[1;31mFAILED\033[0m\n"
        printf "    Wanted: \033[33m%s\033[0m\n" "$2"
        printf "    Got:    \033[33m%s\033[0m\n" "$output"
        exit 1
    fi
}

# Hash generation tests
compare "$cmd asdfg 31434" 'ENYD1kgRv^Wr0!z9d7?eTOn=&'
compare "$cmd hahaha..death mufasagrul" 'pbM+rs92WzcU^NXD6Zqo&7#@Q'

# Config file tests
tmpdir="$(mktemp -d)"
trap 'rm -rf "$tmpdir"' EXIT

cat > "$tmpdir/pshash.conf" << 'CONF'
# sample configuration
# blank lines and comments should be ignored

google, asdfg, github : -k short
other : -k pin
custom : -n 3,3,3,3
CONF

# 1. Valid configuration files are correctly parsed and matching-key args applied
compare "$cmd -f $tmpdir/pshash.conf asdfg 31434" '5liQ7S8qX3fN%+*?'
compare "$cmd -f $tmpdir/pshash.conf google 999999999" '%&VIdoY087Z4m!p#'
compare "$cmd -f $tmpdir/pshash.conf custom hahahahagr" 'E37&tkf^9%CW'
# non-matching key falls back to default config
compare "$cmd -f $tmpdir/pshash.conf nomatch 31434" '1M*PdL?SmgGUsF-+I2&8tehr7'

# 2. Config file arguments are superseded by command-line arguments
cat > "$tmpdir/override.conf" << 'CONF'
asdfg: -k pin
CONF
compare "$cmd -f $tmpdir/override.conf -k short asdfg 31434678876" '3mwEbTgO$^-4X!20'
compare "$cmd -k mediumpin -f $tmpdir/override.conf asdfg 31434" '157603'

# 3. `*` wildcard works correctly
cat > "$tmpdir/all.conf" << 'CONF'
haha* : -k mediumpin
as*fg : -n 1,1,1,1
*death: -k anlong
*: -k anshort
CONF
compare "$cmd -f $tmpdir/all.conf asdfg 60000000000000" 'b6D$'
compare "$cmd -f $tmpdir/all.conf hahaha..death ulululululul" '960823'
compare "$cmd -f $tmpdir/all.conf death mufasagrul" 'z19DqmaEcFG0hn482UL7H'
compare "$cmd -f $tmpdir/all.conf zzzzz 99999" 'dcUNgKfS2510'

exit 0
