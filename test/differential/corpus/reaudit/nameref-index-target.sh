#!/bin/bash
items=(one two)
declare -n ref='items[0]'
ref=changed
printf '%s\n' "${items[@]}"
