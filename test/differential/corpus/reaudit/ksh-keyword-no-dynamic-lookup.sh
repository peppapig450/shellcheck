#!/bin/ksh
function f { typeset -a items=(one two); g; }
function g { printf '%s\n' "$items"; }
f
