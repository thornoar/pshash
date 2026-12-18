#!/usr/bin/env bash

cmd="$1"

test_number=1
width="45"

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
# compare "$cmd asd 34434" 'T38o=a%4f*HGuQOcMxs+WlJ2-'
# compare "$cmd hahaha..death mufasagrul" '?&B*ojeV3T0-XWh59awfQAcR='

exit 0
