#!/bin/bash
f() { local -a items; items=(one two); printf "%s\n" "$items"; }
f
