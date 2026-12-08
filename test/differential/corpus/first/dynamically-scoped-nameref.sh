#!/bin/bash
f() { local -n ref=arr; ref=(one two); g; }
g() { printf "%s\n" "$ref"; }
f
