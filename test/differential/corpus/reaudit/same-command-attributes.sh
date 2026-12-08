#!/bin/bash
value="one two"
declare -i value=2 other="$value"
printf "%s\n" $other
