#!/bin/bash
dest=before
declare -n ref=dest
ref=written
f() { local -I ref=dead; }
f
printf '%s\n' "$dest"
