#!/bin/bash
f() { local -n -- -a items=(one two); printf '%s\n' "$items"; }
f
