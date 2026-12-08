#!/bin/bash
f() { local items=scalar; declare -ga items=(one two); }
f
printf "%s\n" "$items"
