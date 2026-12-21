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

# Hash generation tests (--pure avoids picking up the user's config file)
compare "$cmd --pure asdfg 31434" 'ENYD1kgRv^Wr0!z9d7?eTOn=&'
compare "$cmd --pure hahaha..death mufasagrul" 'pbM+rs92WzcU^NXD6Zqo&7#@Q'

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

# wildcard can match an empty string
cat > "$tmpdir/empty-wildcard.conf" << 'CONF'
as*fg: -k pin
CONF
compare "$cmd -f $tmpdir/empty-wildcard.conf asfg 31434" '3821'

# prefix-only and suffix-only wildcards match the key itself
cat > "$tmpdir/edge-wildcard.conf" << 'CONF'
abc*: -k pin
*bcd: -k mediumpin
CONF
compare "$cmd -f $tmpdir/edge-wildcard.conf abc 31434" '7432'
compare "$cmd -f $tmpdir/edge-wildcard.conf bcd 31434" '123405'
# a pattern longer than the public key must not match
compare "$cmd -f $tmpdir/edge-wildcard.conf ab 31434" 'Mt4XALFlo?9f$#6kOpsWi@^R8'
compare "$cmd -f $tmpdir/edge-wildcard.conf bc 31434" 'aiFEy-?V3YHe@w^xUN!174zlQ'

# overlapping prefix/suffix: both sides must match without consuming the same chars
cat > "$tmpdir/overlap.conf" << 'CONF'
a*a: -k pin
CONF
compare "$cmd -f $tmpdir/overlap.conf aa 31434" '4207'
compare "$cmd -f $tmpdir/overlap.conf a 31434" '05M-^l*wbX%CJn9T+g2FaYqxI'

# wildcard in a multi-key list; earlier non-matching lines are skipped
cat > "$tmpdir/wildcard-list.conf" << 'CONF'
nomatch*: -k anlong
nomatch, as*fg, other: -k pin
CONF
compare "$cmd -f $tmpdir/wildcard-list.conf asdfg 31434" '6518'

# command-line arguments still supersede wildcard config arguments
printf '* : -k pin\n' > "$tmpdir/wildcard-override.conf"
compare "$cmd -f $tmpdir/wildcard-override.conf -k short asdfg 31434" '5liQ7S8qX3fN%+*?'

exit 0
