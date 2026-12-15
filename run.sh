#!/usr/bin/env bash

if [[ "$1" = "nix" ]]; then
    nix build .
    ./result/bin/pshash "${@:2}"
elif [[ "$1" = "make" ]]; then
    make
    ./target/bin/pshash "${@:2}"
fi
