#!/bin/bash
target=(one two)
scalar=word
declare -n ref=target
ref=(one two)
declare -n ref=scalar
printf '%s\n' "$ref"
