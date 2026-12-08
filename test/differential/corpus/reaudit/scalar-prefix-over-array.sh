#!/bin/bash
items=(one two)
f() { printf '<%s>\n' "$items"; }
items=scalar f
