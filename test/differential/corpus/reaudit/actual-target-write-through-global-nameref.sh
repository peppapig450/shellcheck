#!/bin/bash
target=old
declare -n out=target
f() { declare -g out=written; }
f
printf '%s\n' "$target"
