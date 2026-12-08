#!/bin/bash
target=before
f() { local -n out=target; out=written; }
f
out=dead
printf "%s\n" "$target"
