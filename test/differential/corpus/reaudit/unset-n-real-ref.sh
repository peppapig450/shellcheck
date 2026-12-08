#!/bin/bash
items=(one two)
declare -n ref=items
unset -n ref
ref=scalar
printf '%s\n' "$ref" "${items[@]}"
