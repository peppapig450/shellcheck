#!/bin/bash
f() { local items=scalar; g() { declare -ga items=(one two); }; g; }
f
printf "%s\n" "$items"
