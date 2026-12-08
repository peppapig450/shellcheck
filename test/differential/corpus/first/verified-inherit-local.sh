#!/bin/bash
items=(one two)
f() { local -I items=changed; printf "%s\n" "$items"; }
f
