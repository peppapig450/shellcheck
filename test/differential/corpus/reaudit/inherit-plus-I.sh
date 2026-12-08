#!/bin/bash
items=(one two)
f() { local -I +I items=changed; printf '%s\n' "$items"; }
f
