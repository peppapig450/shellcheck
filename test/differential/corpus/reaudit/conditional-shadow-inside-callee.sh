#!/bin/bash
items=(one two)
f() { if "$1"; then local items=scalar; fi; g; }
g() { printf '%s\n' "$items"; }
f false
