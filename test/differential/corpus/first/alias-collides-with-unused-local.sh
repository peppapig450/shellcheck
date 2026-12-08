#!/bin/bash
f() { local -n out=target; out=written; }
g() { local out=dead; }
f
g
printf "%s\n" "$target"
