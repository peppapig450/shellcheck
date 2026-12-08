#!/bin/bash
items=(one two)
f() { : < <(local items=scalar); printf "%s\n" "$items"; }
f
