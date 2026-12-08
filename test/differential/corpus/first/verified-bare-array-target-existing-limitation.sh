#!/bin/bash
items=(one two)
declare -n ref=items
printf "%s\n" "$ref"
