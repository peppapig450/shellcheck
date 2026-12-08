#!/bin/bash
a=(one two)
b=scalar
f() { local -n ref="$1"; ref+=(three); }
g() { local -n ref="$1"; printf "%s\n" "$ref"; }
f a
g b
printf "%s\n" "${a[@]}" "$b"
