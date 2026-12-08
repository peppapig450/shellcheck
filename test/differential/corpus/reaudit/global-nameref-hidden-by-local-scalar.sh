#!/bin/bash
target=old
declare -n items=target
f() { local items=scalar; declare -g items=new; }
f
printf '<%s>\n' "$target"
