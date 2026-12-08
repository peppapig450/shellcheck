#!/bin/bash
declare -n ref=arr
ref=(one two)
declare -n ref=arr
printf "%s\n" "$ref"
