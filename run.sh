#!/usr/bin/env bash

if [[ "$1" = "nix" ]]; then
    nix build . --quiet || exit 1
    ./result/bin/pshash "${@:2}"
elif [[ "$1" = "make" ]]; then
    make -s || exit 1
    ./target/bin/pshash "${@:2}"
fi
