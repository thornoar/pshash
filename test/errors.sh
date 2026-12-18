#!/usr/bin/env bash

cmd="$1"

function run {
    printf "\033[34m| Running \"\033[35m%s\033[34m\"...\033[0m\n" "$1"
    $1 2>&1 | head -n "$2"
    printf "\n"
}

run "$cmd INVALID 45" 30
