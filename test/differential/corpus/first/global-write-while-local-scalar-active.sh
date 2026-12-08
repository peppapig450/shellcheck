#!/bin/bash
f() { local items=scalar; declare -ga items=(one two); printf "%s\n" "$items"; }
f
