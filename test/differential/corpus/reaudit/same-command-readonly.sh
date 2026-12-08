#!/bin/bash
x="two words"
readonly x=plain y="$x"
printf "<%s>\n" $y
