#!/bin/bash
f() { builtin local -n out="$1"; out=written; }
f target
printf "%s\n" "$target"
