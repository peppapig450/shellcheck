#!/bin/bash
target=old
items=(one two)
declare -n items=target
items=changed
printf "<%s>\n" "$target"
