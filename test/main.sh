#!/usr/bin/env bash

cmd="$1"

test_number=1
width="50"

function compare {
    printf "Test \033[34m#%02d: \033[0m%-${width}.${width}s\033[34m -- \033[0m" "$test_number" "$1"
    output="$(eval "$1")"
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

# Explicit --gen-password mode
compare "$cmd --pure --gen-password asdfg 31434" 'ENYD1kgRv^Wr0!z9d7?eTOn=&'

# Patch (-p) shifts the secret key and is reversible via --get-public
compare "$cmd --pure -p 0 asdfg 31434" 'ENYD1kgRv^Wr0!z9d7?eTOn=&'
compare "$cmd --pure -p 1 asdfg 31434" '2Z8UI#e@4!=9RditbOC*TDxhv'
compare "$cmd --pure -p 2 asdfg 31434" 'lx2a3BrIQ-H0E@6kT^b=tO#fK'

# Built-in -k presets
compare "$cmd --pure -k max asdfg 31434" '4qKitAEUcP23ykIWRpT-sbVB0#O?*xg%w^r8uD6@J!MYm9+vze$5hLl&GXSjFNZ=na7QoHC1fd'
compare "$cmd --pure -k medium asdfg 31434" '6&39GMAe78cXlC?=@^br'
compare "$cmd --pure -k short asdfg 31434" '5liQ7S8qX3fN%+*?'
compare "$cmd --pure -k anlong asdfg 31434" 'fTjER8Y6C7rgmu5Zh3G90'
compare "$cmd --pure -k anshort asdfg 31434" 'M819tgeEc4RS'
compare "$cmd --pure -k longpin asdfg 31434" '92786304'
compare "$cmd --pure -k mediumpin asdfg 31434" '157603'
compare "$cmd --pure -k pin asdfg 31434" '6518'

# --get-public retrieves the (canonical) public key from a password + secret key
compare "$cmd --pure --get-public --plain 'ENYD1kgRv^Wr0!z9d7?eTOn=&' 31434" 'asdfg'
compare "$cmd --pure -p 1 --get-public --plain '2Z8UI#e@4!=9RditbOC*TDxhv' 31434" 'asdfg'
# get-public infers the source configuration from the password
compare "$cmd --pure --get-public --plain '6518' 31434" 'rg'

# --version / --help
compare "$cmd --version" 'The pshash hash-based password generator, version 1.0.0'

# --stats (plain prints the key space)
compare "$cmd --pure --stats --plain" '6296585738425733189152569035980800000000000'
compare "$cmd --pure --stats -k max --plain" '330788544151938641225953028221253782145683251820934971170611926835411235700971565459250872320000000000000000'
compare "$cmd --pure --stats -k medium --plain" '2101058175182323001730269184000000'
compare "$cmd --pure --stats -k short --plain" '486100953289695744000000000'
compare "$cmd --pure --stats -k anlong --plain" '2652851231290811870871552000000000'
compare "$cmd --pure --stats -k anshort --plain" '22482191571840000000'
compare "$cmd --pure --stats -k longpin --plain" '1814400'
compare "$cmd --pure --stats -k mediumpin --plain" '151200'
compare "$cmd --pure --stats -k pin --plain" '5040'
compare "$cmd --pure --stats -n 1,2,3,4 --plain" '1416647232000000'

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

# --pure ignores configuration files (even when -f is provided)
cat > "$tmpdir/pure.conf" << 'CONF'
asdfg : -k pin
CONF
compare "$cmd --pure -f $tmpdir/pure.conf asdfg 31434" 'ENYD1kgRv^Wr0!z9d7?eTOn=&'

# --inspect prints parsed config entries
expected_inspect="$(printf '\n google : -k short\n asdfg : -k short\n github : -k short\n other : -k pin\n custom : -n 3,3,3,3')"
compare "$cmd --inspect -f $tmpdir/pshash.conf" "$expected_inspect"

# --inspect --plain dumps the config file as-is
expected_inspect_plain="$(printf '# sample configuration\n# blank lines and comments should be ignored\n\ngoogle, asdfg, github : -k short\nother : -k pin\ncustom : -n 3,3,3,3')"
compare "$cmd --inspect --plain -f $tmpdir/pshash.conf" "$expected_inspect_plain"

# --select correctly selects strings from configurations
compare "$cmd --select --plain 4200831855402484555778730845506250524371055" '2^bT1#n4vG*3%RhkW!FzQJyNs'
compare "$cmd --select --plain 4743368569205990446684129132317755677661847" 'Q?Rb0p1qC#H@2i4IlZYy-^evB'
compare "$cmd --select --plain 6253838075018669708623828547944072037659661" 'YF$0Q9@?GnJBcU#u5pMfm*q8l'
compare "$cmd --select --plain 4199927516374078387479731441766507262203236" '8OoB!MvTi5K9+g^*xGFq$3anY'
compare "$cmd --select --plain 2273388630090616012646746872254904813789779" '7fg&VpIWKe$%LF8?t!Q3hkMb9'

exit 0
