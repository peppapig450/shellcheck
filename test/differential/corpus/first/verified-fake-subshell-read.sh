#!/bin/bash
target=kept
f() {
    ( ref=discarded )
    local -n ref
    ref=target
    printf "%s\n" "$ref"
}
f
printf "%s\n" "$target"
