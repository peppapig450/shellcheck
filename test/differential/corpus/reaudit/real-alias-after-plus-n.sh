#!/bin/bash
target=old
declare -n ref=target
declare +n ref
ref=dead
printf '%s\n' "$target"
