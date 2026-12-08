#!/bin/bash
items=before
f() { local -a items; declare -g items=after; }
f
printf "%s\n" "$items"
