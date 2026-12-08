#!/bin/bash
shopt -s localvar_inherit
items=(one two)
f() { local items=changed; printf "%s\n" "$items"; }
f
