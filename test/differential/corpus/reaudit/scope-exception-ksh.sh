#!/bin/ksh
items=scalar
function f { typeset items; (( items[1]=2 )); g; }
function g { printf "<%s>\n" "$items"; }
f
