#!/bin/bash
f() { local -n out=target; out=written; }
f
printf "%s\n" "$target"
out=dead
