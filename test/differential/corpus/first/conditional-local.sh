#!/bin/bash
items=(one two)
f() { if "$1"; then local items=scalar; fi; printf "%s\n" "$items"; }
f false
