#!/bin/ksh
f() { typeset -a items=(one two); }
f
printf "%s\n" "$items"
