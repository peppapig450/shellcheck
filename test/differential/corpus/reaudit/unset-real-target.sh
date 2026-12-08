#!/bin/bash
items=(one two)
declare -n ref=items
unset ref
items=scalar
printf '%s\n' "$items"
