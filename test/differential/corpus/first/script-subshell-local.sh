#!/bin/bash
items=(one two)
f() { printf "%s\n" "$(local items=scalar)" "$items"; }
f
