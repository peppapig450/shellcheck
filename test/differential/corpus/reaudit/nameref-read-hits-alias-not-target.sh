#!/bin/bash
declare -n ref=target
ref=(one two)
printf '%s\n' "$target"
