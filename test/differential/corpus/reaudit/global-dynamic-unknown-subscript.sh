#!/bin/bash
declare -a arr
read -r key
printf -v "arr[$key]" %s value
printf '%s\n' "$arr"
