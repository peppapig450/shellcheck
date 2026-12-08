#!/bin/bash
items=(one two)
f() { declare items=scalar; printf '%s\n' "$items"; }
f
printf '%s\n' "$items"
