#!/bin/ksh
function f { typeset -a items=(one two); g; }
g() { printf '%s\n' "$items"; }
f
