#!/bin/bash
f() { local -n ref="$1"; ref+=(one two); }
g() { local -n ref="$1"; printf "%s\n" "$ref"; }
f one
g two
