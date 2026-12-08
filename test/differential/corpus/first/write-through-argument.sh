#!/bin/bash
f() { local -n out="$1"; out=1; }
f value
printf "%s\n" "$value"
