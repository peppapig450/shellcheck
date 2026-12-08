#!/bin/bash
shopt -s lastpipe
items=(one two)
f() { : | local items=scalar; printf "%s\n" "$items"; }
f
