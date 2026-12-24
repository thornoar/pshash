#!/usr/bin/env bash

cmd="$1"

# Distinct random secret keys generated with `pshash --pure --gen-key --plain`.
# Fixed values keep golden expected outputs deterministic across runs.
key1=2024233928781167810937560775628273599857207
key2=2049347451243340570565307043509383335948984
key3=3875408682693893054773533258740217964878429
key4=6188953107363924352505462479789711734206442
key5=2230669017698752713481986241531137877363768
key6=1750097929834342137137507782276322982035237
key7=5969217865894855781040252618812242508477625
key8=6018522879976898942843390564225568120472459
key9=3074851422752529106849911070702079945270840
key10=744233007528124978261715611636174014434961
key11=4204989858068107020001235790809142177477824
key12=159859120037686784161897467389714136986604
key13=176426825560724394102617973656391334760026
key14=2797488835232427680063412292088926512011079
key15=605032421776348894977216327460963544717324
key16=2245433580770557488093858731641407069485690
key17=5612451883699262338252953191912618566553499
key18=6242191073864000902757257133866942874023796
key19=4776912092248240024259751812802959433460128
key20=882391932039834454763307680188369030555889
key21=4569768921355764981829910821461302711010582
key22=1945226962261232691613126359234837449179991
key23=2795182483530444583146393118266037777993501
key24=1591453705663809071608097714520079919417178
key25=1433249259549945642976799302663318207656481
key26=6221014902507497913154162744712151038467052
key27=4230758254781327255086570221406138917777803
key28=4832653105772275545061047322303363313913272
key29=5994169830697231966897901441444238323307794
pin_key=3582
key27_mnem='ispmow acumun mykexu zucrta cfriak siurbe'
pin_mnem='drta'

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
compare "$cmd --pure asdfg $key1" 'Zmt+MLV41nHfq9i=P7$&hS@Rr'
compare "$cmd --pure hahaha..death mufasagrul" 'pbM+rs92WzcU^NXD6Zqo&7#@Q'

# Explicit --gen-password mode
compare "$cmd --pure --gen-password asdfg $key1" 'Zmt+MLV41nHfq9i=P7$&hS@Rr'

# Patch (-p) shifts the secret key
compare "$cmd --pure -p 0 asdfg $key1" 'Zmt+MLV41nHfq9i=P7$&hS@Rr'
compare "$cmd --pure -p 1 asdfg $key1" 'dhGXFsn6a^f?D*$3UCK!8cMm0'
compare "$cmd --pure -p 2 asdfg $key1" 'hY^yFm!Q80lH%AuOUrq-54=Lk'

# Built-in -k presets
compare "$cmd --pure -k max asdfg $key3" '7Mc-emQIp+%ogwkL0zqJtd$@Hf&ZV=aR1s2ODTPG!58KX?vjNirFCbuhn9WS#Ex*3B^l6AYy4U'
compare "$cmd --pure -k medium asdfg $key4" '=qLd3%EYzTc$9@68M5!a'
compare "$cmd --pure -k short asdfg $key5" '6Huc1G?4jU#0*A^e'
compare "$cmd --pure -k anlong asdfg $key6" 'QIOk53026xZ9YcflazNP7'
compare "$cmd --pure -k anshort asdfg $key7" 'Ifn8At1CiR45'
compare "$cmd --pure -k longpin asdfg $key8" '54380917'
compare "$cmd --pure -k mediumpin asdfg $key9" '702183'
compare "$cmd --pure -k pin asdfg $key10" '6792'

# --get-public retrieves the (canonical) public key from a password + secret key
compare "$cmd --pure --get-public --plain 'Zmt+MLV41nHfq9i=P7\$&hS@Rr' $key1" 'asdfg'
compare "$cmd --pure -p 1 --get-public --plain 'dhGXFsn6a^f?D*\$3UCK!8cMm0' $key1" 'asdfg'
# get-public infers the source configuration from the password
compare "$cmd --pure --get-public --plain '6518' $key11" '3l'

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
compare "$cmd -f $tmpdir/pshash.conf asdfg $key14" '&$W83^Thjy1X=t0V'
compare "$cmd -f $tmpdir/pshash.conf google 999999999" '%&VIdoY087Z4m!p#'
compare "$cmd -f $tmpdir/pshash.conf custom hahahahagr" 'E37&tkf^9%CW'
# non-matching key falls back to default config
compare "$cmd -f $tmpdir/pshash.conf nomatch $key15" 'D29@J6lcQjdf*^a%e8ErAKW=T'

# 2. Config file arguments are superseded by command-line arguments
cat > "$tmpdir/override.conf" << 'CONF'
asdfg: -k pin
CONF
compare "$cmd -f $tmpdir/override.conf -k short asdfg $key16" 'l1^78mNho%#=DPC2'
compare "$cmd -k mediumpin -f $tmpdir/override.conf asdfg $key17" '637542'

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
compare "$cmd -f $tmpdir/empty-wildcard.conf asfg $key18" '3746'

# prefix-only and suffix-only wildcards match the key itself
cat > "$tmpdir/edge-wildcard.conf" << 'CONF'
abc*: -k pin
*bcd: -k mediumpin
CONF
compare "$cmd -f $tmpdir/edge-wildcard.conf abc $key19" '0241'
compare "$cmd -f $tmpdir/edge-wildcard.conf bcd $key20" '374590'
# a pattern longer than the public key must not match
compare "$cmd -f $tmpdir/edge-wildcard.conf ab $key21" 'bd20-=uVJteWYHy3N%gG9?U&r'
compare "$cmd -f $tmpdir/edge-wildcard.conf bc $key22" 'xB0^fT?Xbk@8zg3Q!7Wa%LqIH'

# overlapping prefix/suffix: both sides must match without consuming the same chars
cat > "$tmpdir/overlap.conf" << 'CONF'
a*a: -k pin
CONF
compare "$cmd -f $tmpdir/overlap.conf aa $key23" '6390'
compare "$cmd -f $tmpdir/overlap.conf a $key24" 'zp2%r+Es$uO7TmVWG5#KgI1-d'

# wildcard in a multi-key list; earlier non-matching lines are skipped
cat > "$tmpdir/wildcard-list.conf" << 'CONF'
nomatch*: -k anlong
nomatch, as*fg, other: -k pin
CONF
compare "$cmd -f $tmpdir/wildcard-list.conf asdfg $key25" '6482'

# command-line arguments still supersede wildcard config arguments
printf '* : -k pin\n' > "$tmpdir/wildcard-override.conf"
compare "$cmd -f $tmpdir/wildcard-override.conf -k short asdfg $key26" 'u$3@z?+Q2Tgy1I4V'

# --pure ignores configuration files (even when -f is provided)
cat > "$tmpdir/pure.conf" << 'CONF'
asdfg : -k pin
CONF
compare "$cmd --pure -f $tmpdir/pure.conf asdfg $key1" 'Zmt+MLV41nHfq9i=P7$&hS@Rr'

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
compare "$cmd --pure --enc-num --plain 4526683 $key27" '4574005602202979693193816977406307443574786'
compare "$cmd --pure --dec-num --plain 4574005602202979693193816977406307443574786 $key27" '4526683'
compare "$cmd --pure --enc-num --plain 0 $key28" '50868458730398108194285853591188095816778'
compare "$cmd --pure --dec-num --plain 50868458730398108194285853591188095816778 $key28" '0'
compare "$cmd --pure --enc-num --plain 12345 987654321" '5768935878911764449934426110347297736441233'
compare "$cmd --pure --dec-num --plain 5768935878911764449934426110347297736441233 987654321" '12345'
compare "$cmd --pure -k pin --enc-num --plain 61 $key29" '64'
compare "$cmd --pure -k pin --dec-num --plain 64 $key29" '61'
# mnemonic secret '$key27_mnem' equals the numeric secret $key27 in the default range
compare "$cmd --pure --enc-num --plain 4526683 '$key27_mnem'" '4574005602202979693193816977406307443574786'
compare "$cmd --pure --dec-num --plain 4574005602202979693193816977406307443574786 '$key27_mnem'" '4526683'
# the string representation in --enc-num's decorated output is the public-key form of its result
compare "$cmd --pure --parse-string --plain 'b38.b90o52nwzd9f@2js7ffgkrj'" '4574005602202979693193816977406307443574786'

# --gen-password and --get-public are inverses (including patches and mnemonics)
compare "$cmd --pure --get-public --plain 'ENYD1kgRv^Wr0!z9d7?eTOn=&' $key1" 'cb#ob7pr2hqsrbcyr9ute.01w4%'
compare "$cmd --pure --get-public --plain '4ORyo=Vp90sJvST-1Z#@ktI!w' '$key27_mnem'" 'asdfg'
compare "$cmd --pure -p 2 --get-public --plain 'hY^yFm!Q80lH%AuOUrq-54=Lk' $key1" 'asdfg'
compare "$cmd --pure --get-public --plain '6518' $key12" 'a.5'
compare "$cmd --pure -k pin --get-public --plain '0795' $key13" 'ak0'
compare "$cmd --pure --gen-password --plain '%%%asdfg' $key1" 'Zmt+MLV41nHfq9i=P7$&hS@Rr'

# Check that every exposed link in the execution pipeline composes to the direct
# modes, i.e. that the data-flow diagram commutes:
#   parse-string -> enc-num -> select  == gen-password
#   unselect -> dec-num -> gen-string  == get-public
# Usage: check_commutation "FLAGS" PUBLIC_KEY [SECRET_KEY]
# Without SECRET_KEY a fresh random key is generated via --gen-key --plain.
function check_commutation {
    local flags="$1" pub="$2" secret="${3:-}"
    local -a flag_arr=()
    if [[ -n "$flags" ]]; then
        read -r -a flag_arr <<< "$flags"
        flags=" $flags"
    fi

    local p_num k_enc pwd k_enc_back p_num_back pub_back key
    for ((attempt = 0; ; attempt++)); do
        if [[ -z "$secret" ]]; then
            key="$("$cmd" --pure --gen-key --plain)"
        else
            key="$secret"
        fi
        p_num="$("$cmd" --pure --parse-string --plain "${flag_arr[@]}" "$pub")"
        k_enc="$("$cmd" --pure --enc-num --plain "${flag_arr[@]}" "$p_num" "$key")"
        pwd="$("$cmd" --pure --select --plain "${flag_arr[@]}" "$k_enc")"
        # Passwords starting with '-' would be parsed as options by pshash.
        if [[ "$pwd" != -* || -n "$secret" ]]; then break; fi
        if (( attempt >= 20 )); then
            printf 'Failed to generate a password without a leading hyphen\n' >&2
            exit 1
        fi
    done
    k_enc_back="$("$cmd" --pure --unselect --plain "$pwd")"
    p_num_back="$("$cmd" --pure --dec-num --plain "${flag_arr[@]}" "$k_enc_back" "$key")"
    pub_back="$("$cmd" --pure --gen-string --plain "${flag_arr[@]}" "$p_num_back")"

    # Composed chains equal the direct modes
    compare "$cmd --pure --gen-password$flags '$pub' '$key'" "$pwd"
    compare "$cmd --pure --get-public --plain '$pwd' '$key'" "$pub_back"
    # Each adjacent pair of operations is inverse to the other
    compare "$cmd --pure --select --plain$flags '$k_enc_back'" "$pwd"
    compare "$cmd --pure --unselect --plain '$pwd'" "$k_enc"
    compare "$cmd --pure --enc-num --plain$flags '$p_num_back' '$key'" "$k_enc"
    compare "$cmd --pure --dec-num --plain$flags '$k_enc' '$key'" "$p_num"
    compare "$cmd --pure --gen-string --plain$flags '$p_num'" "$pub_back"
    compare "$cmd --pure --parse-string --plain$flags '$pub_back'" "$p_num"
}

# The full forward and reverse chains as single nested commands
compare "$cmd --pure --select --plain \"\$($cmd --pure --enc-num --plain \"\$($cmd --pure --parse-string --plain asdfg)\" $key2)\"" 'm=6O0D%o?i+GRj-Bk7MxnUE5t'
compare "$cmd --pure --gen-string --plain \"\$($cmd --pure --dec-num --plain \"\$($cmd --pure --unselect --plain 'm=6O0D%o?i+GRj-Bk7MxnUE5t')\" $key2)\"" 'asdfg'

check_commutation '' asdfg
check_commutation '-k pin' as
check_commutation '-k max' asdfg
check_commutation '-k medium' asdfg
check_commutation '-n 2,3,1,4' asdfg
check_commutation '-k anlong' asdfg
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
compare "$cmd --pure -k pin --gen-mod --plain $pin_key" '3582'
compare "$cmd --pure -k pin --gen-mod --plain '$pin_mnem'" '3582'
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

# --encrypt and --decrypt are inverses (with numeric and mnemonic secrets)
printf '%s\n' \
    'The pshash hash-based password generator.' \
    'File encryption uses BLAKE2b in counter mode with a random 64-byte nonce.' \
    '0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ' \
    > "$tmpdir/plain.txt"
file_key_out="$("$cmd" --pure --gen-key)"
file_key="$(sed -n 's/ result numeric value : //p' <<< "$file_key_out")"
file_key_mnem="$(sed -n 's/ mnemonic incantation : //p' <<< "$file_key_out")"
compare "$cmd --pure --encrypt '$tmpdir/plain.txt' '$tmpdir/cipher.bin' $file_key && $cmd --pure --decrypt '$tmpdir/cipher.bin' '$tmpdir/dec.txt' $file_key && cmp -s '$tmpdir/plain.txt' '$tmpdir/dec.txt' && echo ok" 'ok'
compare "$cmd --pure --decrypt '$tmpdir/cipher.bin' '$tmpdir/dec_mnem.txt' '$file_key_mnem' && cmp -s '$tmpdir/plain.txt' '$tmpdir/dec_mnem.txt' && echo ok" 'ok'
compare "expr \"\$(wc -c < '$tmpdir/cipher.bin')\" - \"\$(wc -c < '$tmpdir/plain.txt')\"" '96'
# Empty files round-trip with just nonce + tag
: > "$tmpdir/empty.txt"
empty_key="$("$cmd" --pure --gen-key --plain)"
compare "$cmd --pure --encrypt '$tmpdir/empty.txt' '$tmpdir/empty.bin' $empty_key && $cmd --pure --decrypt '$tmpdir/empty.bin' '$tmpdir/empty_dec.txt' $empty_key && cmp -s '$tmpdir/empty.txt' '$tmpdir/empty_dec.txt' && echo ok" 'ok'
compare "wc -c < '$tmpdir/empty.bin'" '96'
# stdin/stdout round-trip
stdin_key="$("$cmd" --pure --gen-key --plain)"
compare "cat '$tmpdir/plain.txt' | $cmd --pure --encrypt stdin '$tmpdir/cipher_stdin.bin' $stdin_key && $cmd --pure --decrypt '$tmpdir/cipher_stdin.bin' stdout $stdin_key | cmp -s - '$tmpdir/plain.txt' && echo ok" 'ok'
compare "cat '$tmpdir/cipher.bin' | $cmd --pure --decrypt stdin '$tmpdir/dec_stdin.txt' $file_key && cmp -s '$tmpdir/plain.txt' '$tmpdir/dec_stdin.txt' && echo ok" 'ok'
# In-place encryption and decryption
cp "$tmpdir/plain.txt" "$tmpdir/inplace.txt"
inplace_key="$("$cmd" --pure --gen-key --plain)"
compare "$cmd --pure --encrypt '$tmpdir/inplace.txt' '$tmpdir/inplace.txt' $inplace_key && $cmd --pure --decrypt '$tmpdir/inplace.txt' '$tmpdir/inplace.txt' $inplace_key && cmp -s '$tmpdir/plain.txt' '$tmpdir/inplace.txt' && echo ok" 'ok'

# Positional arguments may also be read from stdin; switches support --no- prefixes
compare "printf '$key1\n' | $cmd --pure --plain asdfg" 'Zmt+MLV41nHfq9i=P7$&hS@Rr'
compare "printf 'asdfg\n$key1\n' | $cmd --pure --plain" 'Zmt+MLV41nHfq9i=P7$&hS@Rr'
compare "$cmd --no-plain --version" 'The pshash hash-based password generator, version 1.0.0'

exit 0
