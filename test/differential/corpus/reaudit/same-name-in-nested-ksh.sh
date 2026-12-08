#!/bin/ksh
function outer { typeset -a items=(one two); f; }
f() { typeset items=changed; printf '%s\n' "$items"; }
outer
