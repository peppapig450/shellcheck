#!/bin/bash
f() { local items=(one two); g; }
g() { printf "%s\n" "$items"; }
f
