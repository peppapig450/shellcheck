#!/bin/bash
items=(old second)
declare -p items=scalar
printf '<%s>\n' "${items[@]}"
