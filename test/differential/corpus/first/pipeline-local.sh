#!/bin/bash
items=(one two)
f() { local items=scalar | cat; printf "%s\n" "$items"; }
f
