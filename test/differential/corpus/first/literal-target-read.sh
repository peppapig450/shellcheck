#!/bin/bash
target=value
declare -n ref=target
printf "%s\n" "$ref"
