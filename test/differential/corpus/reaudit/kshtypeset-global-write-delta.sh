#!/bin/ksh
items=scalar
function f { typeset items; g; printf "<%s>\n" "$items"; }
g() { items=(one two); }
f
