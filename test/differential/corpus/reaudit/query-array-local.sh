#!/bin/bash
f() { local -p items; printf '%s\n' "$items"; }
items=(one two)
f
