#!/bin/bash
arr=(one two)
declare -n ref=arr
printf "%s\n" "$ref"
