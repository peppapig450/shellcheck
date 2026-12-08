#!/bin/bash
x=plain
declare x='two words' y="$x"
printf '<%s>\n' $y
