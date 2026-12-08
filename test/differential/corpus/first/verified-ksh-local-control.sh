#!/bin/ksh
function f { typeset -a items=(one two); }
f
printf "%s\n" "$items"
