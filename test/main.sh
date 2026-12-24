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

# --unselect is the inverse of --select (including boundary and reduced keys)
compare "$cmd --pure --unselect --plain '2^bT1#n4vG*3%RhkW!FzQJyNs'" '4200831855402484555778730845506250524371055'
compare "$cmd --pure --unselect --plain 'Q?Rb0p1qC#H@2i4IlZYy-^evB'" '4743368569205990446684129132317755677661847'
compare "$cmd --pure --unselect --plain 'YF\$0Q9@?GnJBcU#u5pMfm*q8l'" '6253838075018669708623828547944072037659661'
compare "$cmd --pure --unselect --plain '8OoB!MvTi5K9+g^*xGFq\$3anY'" '4199927516374078387479731441766507262203236'
compare "$cmd --pure --unselect --plain '7fg&VpIWKe\$%LF8?t!Q3hkMb9'" '2273388630090616012646746872254904813789779'
compare "$cmd --pure --select --plain 0" 'ckapzfitRQLIANBK=!*@?1952'
compare "$cmd --pure --unselect --plain 'ckapzfitRQLIANBK=!*@?1952'" '0'
compare "$cmd --pure --select --plain -k pin 123456" '4320'
compare "$cmd --pure --unselect --plain '4320'" '2496'
compare "$cmd --pure --select --plain -n 1,2,3,4 0" 'cRQ=!*1952'
compare "$cmd --pure --unselect --plain 'cRQ=!*1952'" '0'

# --parse-string and --gen-string are inverses (public string <-> numeric key)
compare "$cmd --pure --parse-string --plain asdfg" '4526683'
compare "$cmd --pure --parse-string --plain '%%%asdfg'" '4526683'
compare "$cmd --pure --parse-string --plain ''" '0'
compare "$cmd --pure --gen-string --plain 4526683" 'asdfg'
compare "$cmd --pure --gen-string --plain 123456" 'a.9r'
compare "$cmd --pure --parse-string --plain 'a.9r'" '123456'
compare "$cmd --pure --gen-string --plain 0" '%'
compare "$cmd --pure --parse-string --plain '%'" '0'
# keys >= the range wrap around modulo the range
compare "$cmd --pure --gen-string --plain 6296585738425733189152569035980800000000000" '%'
compare "$cmd --pure --parse-string --plain 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa'" '1754562348656631332125827406988855678624743'
# non-plain output of both modes exposes the same numeric value and string form
expected_parse="$("$cmd" --pure --parse-string asdfg)"
compare "$cmd --pure --gen-string 4526683" "$expected_parse"

# --enc-num and --dec-num are inverses (both numeric keys and mnemonic secrets)
compare "$cmd --pure --enc-num --plain 4526683 31434" '5615565445733738528762759822395202239147625'
compare "$cmd --pure --dec-num --plain 5615565445733738528762759822395202239147625 31434" '4526683'
compare "$cmd --pure --enc-num --plain 0 31434" '5643613960619723084787506834512014947938520'
compare "$cmd --pure --dec-num --plain 5643613960619723084787506834512014947938520 31434" '0'
compare "$cmd --pure --enc-num --plain 12345 987654321" '5768935878911764449934426110347297736441233'
compare "$cmd --pure --dec-num --plain 5768935878911764449934426110347297736441233 987654321" '12345'
compare "$cmd --pure -k pin --enc-num --plain 61 31434" '854'
compare "$cmd --pure -k pin --dec-num --plain 854 31434" '61'
# mnemonic secret 'ehop' equals the numeric secret 31434 in the default range
compare "$cmd --pure --enc-num --plain 4526683 ehop" '5615565445733738528762759822395202239147625'
compare "$cmd --pure --dec-num --plain 5615565445733738528762759822395202239147625 'eh op'" '4526683'
# the string representation in --enc-num's decorated output is the public-key form of its result
compare "$cmd --pure --parse-string --plain 'cul%okq.c8pc0jmw2p%z62c.ld9'" '5615565445733738528762759822395202239147625'

# --gen-password and --get-public are inverses (including patches and mnemonics)
compare "$cmd --pure --get-public --plain 'ENYD1kgRv^Wr0!z9d7?eTOn=&' 31434" 'asdfg'
compare "$cmd --pure --get-public --plain 'ENYD1kgRv^Wr0!z9d7?eTOn=&' ehop" 'asdfg'
compare "$cmd --pure -p 2 --get-public --plain 'lx2a3BrIQ-H0E@6kT^b=tO#fK' 31434" 'asdfg'
compare "$cmd --pure --get-public --plain '6518' 31434" 'rg'
compare "$cmd --pure -k pin --get-public --plain '0795' 31434" 'as'
compare "$cmd --pure --gen-password --plain '%%%asdfg' 31434" 'ENYD1kgRv^Wr0!z9d7?eTOn=&'

# Check that every exposed link in the execution pipeline composes to the direct
# modes, i.e. that the data-flow diagram commutes:
#   parse-string -> enc-num -> select  == gen-password
#   unselect -> dec-num -> gen-string  == get-public
# Usage: check_commutation "FLAGS" PUBLIC_KEY SECRET_KEY
function check_commutation {
    local flags="$1" pub="$2" secret="$3"
    local -a flag_arr=()
    if [[ -n "$flags" ]]; then
        read -r -a flag_arr <<< "$flags"
        flags=" $flags"
    fi

    local p_num k_enc pwd k_enc_back p_num_back pub_back
    p_num="$("$cmd" --pure --parse-string --plain "${flag_arr[@]}" "$pub")"
    k_enc="$("$cmd" --pure --enc-num --plain "${flag_arr[@]}" "$p_num" "$secret")"
    pwd="$("$cmd" --pure --select --plain "${flag_arr[@]}" "$k_enc")"
    k_enc_back="$("$cmd" --pure --unselect --plain "$pwd")"
    p_num_back="$("$cmd" --pure --dec-num --plain "${flag_arr[@]}" "$k_enc_back" "$secret")"
    pub_back="$("$cmd" --pure --gen-string --plain "${flag_arr[@]}" "$p_num_back")"

    # Composed chains equal the direct modes
    compare "$cmd --pure --gen-password$flags '$pub' '$secret'" "$pwd"
    compare "$cmd --pure --get-public --plain '$pwd' '$secret'" "$pub_back"
    # Each adjacent pair of operations is inverse to the other
    compare "$cmd --pure --select --plain$flags '$k_enc_back'" "$pwd"
    compare "$cmd --pure --unselect --plain '$pwd'" "$k_enc"
    compare "$cmd --pure --enc-num --plain$flags '$p_num_back' '$secret'" "$k_enc"
    compare "$cmd --pure --dec-num --plain$flags '$k_enc' '$secret'" "$p_num"
    compare "$cmd --pure --gen-string --plain$flags '$p_num'" "$pub_back"
    compare "$cmd --pure --parse-string --plain$flags '$pub_back'" "$p_num"
}

# The full forward and reverse chains as single nested commands
compare "$cmd --pure --select --plain \"\$($cmd --pure --enc-num --plain \"\$($cmd --pure --parse-string --plain asdfg)\" 31434)\"" 'ENYD1kgRv^Wr0!z9d7?eTOn=&'
compare "$cmd --pure --gen-string --plain \"\$($cmd --pure --dec-num --plain \"\$($cmd --pure --unselect --plain 'ENYD1kgRv^Wr0!z9d7?eTOn=&')\" 31434)\"" 'asdfg'

check_commutation '' asdfg 31434
check_commutation '-k pin' as 31434
check_commutation '-k max' asdfg 31434
check_commutation '-k medium' asdfg 31434
check_commutation '-n 2,3,1,4' asdfg 31434
check_commutation '-k anlong' asdfg 31434
check_commutation '' 'hahaha..death' 'ehop'
check_commutation '' asdfg '9876543210'

# --blake2 produces BLAKE2b 256-bit digests (RFC 7693 and independent vectors)
compare "$cmd --pure --blake2 --plain ''" '0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8'
compare "$cmd --pure --blake2 --plain abc" 'bddd813c634239723171ef3fee98579b94964e3bb1cb3e427262c8c068d52319'
compare "$cmd --pure --blake2 --plain 'The quick brown fox jumps over the lazy dog'" '01718cec35cd3d796dd00020e0bfecb473ad23457d063b75eff29c0ffa2e58a9'
compare "$cmd --pure --blake2 --plain asdfg" '4827dcbd08dfba318a806ab6812ceb5adf79979e021c0a2cff1c4da06c7b2b70'
compare "$cmd --pure --blake2 --plain 'pshash is a hash-based format-preserving encryption algorithm'" 'ee6d0cc426ac16e5cc7780663b3e56b095364daa4134215bc86c717085bddf7b'
compare "$cmd --pure --blake2 --plain abc | wc -c" '65'
compare "$cmd --pure --blake2 abc" "$("$cmd" --pure --blake2 --plain abc)"

# --gen-key output is a valid key in range and its mnemonic parses back via --gen-mod
compare "$cmd --pure -k pin --gen-mod --plain 31434" '1194'
compare "$cmd --pure -k pin --gen-mod --plain oxle" '1194'
compare "$cmd --pure -k mediumpin --gen-mod --plain 1234567" '24967'
key_out="$("$cmd" --pure -k pin --gen-key)"
key_num="$(sed -n 's/ result numeric value : //p' <<< "$key_out")"
key_mnem="$(sed -n 's/ mnemonic incantation : //p' <<< "$key_out")"
compare "$cmd --pure -k pin --gen-mod --plain '$key_mnem'" "$key_num"
compare "(( key_num >= 0 && key_num < 5040 )) && echo ok" 'ok'
# the mnemonic incantation printed by --unselect parses back to the same key
unsel_out="$("$cmd" --pure --unselect '2^bT1#n4vG*3%RhkW!FzQJyNs')"
unsel_mnem="$(sed -n 's/ mnemonic incantation : //p' <<< "$unsel_out")"
compare "$cmd --pure --gen-mod --plain '$unsel_mnem'" '4200831855402484555778730845506250524371055'

# Helpers for file-authentication tests
function flip_bit {
    local old new escaped
    old=$(od -An -tu1 -j "$2" -N1 "$1" | tr -d ' ')
    new=$((old ^ 1))
    printf -v escaped '\\%03o' "$new"
    printf '%b' "$escaped" | dd of="$1" bs=1 seek="$2" conv=notrunc status=none
}
function auth_fails {
    local output status
    output="$("$cmd" --pure --decrypt "$1" "$2" "$3" 2>&1)"
    status=$?
    if [[ "$status" == 52 && "$output" == *"Authentication failed"* && ! -e "$2" ]]; then
        echo ok
    else
        echo "FAIL(status=$status)"
    fi
}

# --encrypt and --decrypt are inverses (with numeric and mnemonic secrets)
printf '%s\n' \
    'The pshash hash-based password generator.' \
    'File encryption uses BLAKE2b in counter mode with a random 64-byte nonce.' \
    '0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ' \
    > "$tmpdir/plain.txt"
compare "$cmd --pure --encrypt '$tmpdir/plain.txt' '$tmpdir/cipher.bin' 31434 && $cmd --pure --decrypt '$tmpdir/cipher.bin' '$tmpdir/dec.txt' 31434 && cmp -s '$tmpdir/plain.txt' '$tmpdir/dec.txt' && echo ok" 'ok'
compare "$cmd --pure --decrypt '$tmpdir/cipher.bin' '$tmpdir/dec_mnem.txt' ehop && cmp -s '$tmpdir/plain.txt' '$tmpdir/dec_mnem.txt' && echo ok" 'ok'
compare "expr \"\$(wc -c < '$tmpdir/cipher.bin')\" - \"\$(wc -c < '$tmpdir/plain.txt')\"" '96'
# Empty files round-trip with just nonce + tag
: > "$tmpdir/empty.txt"
compare "$cmd --pure --encrypt '$tmpdir/empty.txt' '$tmpdir/empty.bin' 31434 && $cmd --pure --decrypt '$tmpdir/empty.bin' '$tmpdir/empty_dec.txt' 31434 && cmp -s '$tmpdir/empty.txt' '$tmpdir/empty_dec.txt' && echo ok" 'ok'
compare "wc -c < '$tmpdir/empty.bin'" '96'
# stdin/stdout round-trip
compare "cat '$tmpdir/plain.txt' | $cmd --pure --encrypt stdin '$tmpdir/cipher_stdin.bin' 31434 && $cmd --pure --decrypt '$tmpdir/cipher_stdin.bin' stdout 31434 | cmp -s - '$tmpdir/plain.txt' && echo ok" 'ok'
compare "cat '$tmpdir/cipher.bin' | $cmd --pure --decrypt stdin '$tmpdir/dec_stdin.txt' 31434 && cmp -s '$tmpdir/plain.txt' '$tmpdir/dec_stdin.txt' && echo ok" 'ok'
# In-place encryption and decryption
cp "$tmpdir/plain.txt" "$tmpdir/inplace.txt"
compare "$cmd --pure --encrypt '$tmpdir/inplace.txt' '$tmpdir/inplace.txt' 31434 && $cmd --pure --decrypt '$tmpdir/inplace.txt' '$tmpdir/inplace.txt' 31434 && cmp -s '$tmpdir/plain.txt' '$tmpdir/inplace.txt' && echo ok" 'ok'
# Wrong key and tampering must fail authentication without producing output
compare "auth_fails '$tmpdir/cipher.bin' '$tmpdir/dec_wrong.txt' 31435" 'ok'
cp "$tmpdir/cipher.bin" "$tmpdir/tamper_ct1.bin"
flip_bit "$tmpdir/tamper_ct1.bin" 64
compare "auth_fails '$tmpdir/tamper_ct1.bin' '$tmpdir/dec_t1.txt' 31434" 'ok'
cp "$tmpdir/cipher.bin" "$tmpdir/tamper_ct2.bin"
flip_bit "$tmpdir/tamper_ct2.bin" 96
compare "auth_fails '$tmpdir/tamper_ct2.bin' '$tmpdir/dec_t2.txt' 31434" 'ok'
cp "$tmpdir/cipher.bin" "$tmpdir/tamper_nonce.bin"
flip_bit "$tmpdir/tamper_nonce.bin" 0
compare "auth_fails '$tmpdir/tamper_nonce.bin' '$tmpdir/dec_tn.txt' 31434" 'ok'
cp "$tmpdir/cipher.bin" "$tmpdir/tamper_tag.bin"
flip_bit "$tmpdir/tamper_tag.bin" "$(( $(wc -c < "$tmpdir/cipher.bin") - 1 ))"
compare "auth_fails '$tmpdir/tamper_tag.bin' '$tmpdir/dec_tt.txt' 31434" 'ok'
# Truncated tag
head -c -1 "$tmpdir/cipher.bin" > "$tmpdir/trunc_tag.bin"
compare "auth_fails '$tmpdir/trunc_tag.bin' '$tmpdir/dec_trunc_tag.txt' 31434" 'ok'
# Truncated ciphertext with the 32-byte tag kept intact
cipher_size=$(wc -c < "$tmpdir/cipher.bin")
head -c "$((cipher_size - 33))" "$tmpdir/cipher.bin" > "$tmpdir/trunc_ct.bin"
tail -c 32 "$tmpdir/cipher.bin" >> "$tmpdir/trunc_ct.bin"
compare "auth_fails '$tmpdir/trunc_ct.bin' '$tmpdir/dec_trunc_ct.txt' 31434" 'ok'
# Swapped nonce from another valid ciphertext
"$cmd" --pure --encrypt "$tmpdir/empty.txt" "$tmpdir/other.bin" 31434
head -c 64 "$tmpdir/other.bin" > "$tmpdir/swapped_nonce.bin"
tail -c +65 "$tmpdir/cipher.bin" >> "$tmpdir/swapped_nonce.bin"
compare "auth_fails '$tmpdir/swapped_nonce.bin' '$tmpdir/dec_swapped.txt' 31434" 'ok'
# Too short to hold a nonce and tag
head -c 95 "$tmpdir/cipher.bin" > "$tmpdir/too_short.bin"
compare "auth_fails '$tmpdir/too_short.bin' '$tmpdir/dec_short.txt' 31434" 'ok'
# Existing output file is left untouched on authentication failure
printf 'untouched\n' > "$tmpdir/existing.txt"
compare "$cmd --pure --decrypt '$tmpdir/tamper_ct1.bin' '$tmpdir/existing.txt' 31434 2>/dev/null; cat '$tmpdir/existing.txt'" 'untouched'

# Positional arguments may also be read from stdin; switches support --no- prefixes
compare "printf '31434\n' | $cmd --pure --plain asdfg" 'ENYD1kgRv^Wr0!z9d7?eTOn=&'
compare "printf 'asdfg\n31434\n' | $cmd --pure --plain" 'ENYD1kgRv^Wr0!z9d7?eTOn=&'
compare "$cmd --no-plain --version" 'The pshash hash-based password generator, version 1.0.0'
compare "$cmd --help --plain | head -n 1" 'usage: pshash [ --help | --version | --inspect | --loop | --stats ]'

exit 0
