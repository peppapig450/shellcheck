#!/bin/bash
items=scalar
f() { printf '<%s>\n' "$items"; }
items=(one two) f
