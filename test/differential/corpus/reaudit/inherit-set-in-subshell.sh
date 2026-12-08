#!/bin/bash
(shopt -s localvar_inherit)
items=(one two)
f() { local items; printf '<%s>\n' "$items"; }
f
