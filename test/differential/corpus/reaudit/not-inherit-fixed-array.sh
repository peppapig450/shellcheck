#!/bin/bash
items=(one two)
f() { local items; printf "<%s>\n" "$items"; }
f
shopt -s localvar_inherit
