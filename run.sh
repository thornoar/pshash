#!/usr/bin/env bash

make -s || exit 1
./target/bin/pshash "${@:1}"
