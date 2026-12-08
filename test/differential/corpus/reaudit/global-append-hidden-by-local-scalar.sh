#!/bin/bash
items=(one two)
f() { local items=scalar; declare -g items+=three; }
f
printf '<%s>\n' "${items[@]}"
