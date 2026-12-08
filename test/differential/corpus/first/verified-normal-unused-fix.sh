#!/bin/bash
target=before
f() { local -n out="$1"; out=written; }
f target
printf "%s\n" "$target"
