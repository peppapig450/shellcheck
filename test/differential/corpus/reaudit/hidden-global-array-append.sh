#!/bin/bash
items=(one two)
f() { local items=scalar; declare -g items+=three; }
f
for item in "${items[@]}"; do printf "<%s>\n" "$item"; done
