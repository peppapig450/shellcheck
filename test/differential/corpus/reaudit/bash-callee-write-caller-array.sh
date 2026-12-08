#!/bin/bash
f() { local items=scalar; g; printf "<%s>\n" "$items"; }
g() { items=(one two); }
f
