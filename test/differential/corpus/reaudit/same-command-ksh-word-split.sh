#!/bin/ksh
x='two words'
typeset x=plain y="$x"
printf '<%s>\n' $y
