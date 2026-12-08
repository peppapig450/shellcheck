#!/bin/bash
shopt -s localvar_inherit
dest=before
declare -n ref=dest
ref=written
f() { local ref=dead; }
f
printf '%s\n' "$dest"
