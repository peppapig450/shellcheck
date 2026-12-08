#!/bin/bash
items=(one two)
f() { local items=scalar & wait; printf "%s\n" "$items"; }
f
