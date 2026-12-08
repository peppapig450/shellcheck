#!/bin/ksh
items=(one two)
function f { typeset items=changed; printf "%s\n" "$items"; }
f
printf "%s\n" "$items"
